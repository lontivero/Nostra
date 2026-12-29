namespace Nostra.Ndk

open System
open System.Collections.Generic
open System.Collections.Immutable
open Cel
open Cel.Diagnostics
open Cel.Runtime
open Cel.Types
open Cel.Values
open Nostra

/// Spam rules written in CEL, the Common Expression Language (github.com/google/cel-spec), made
/// into a spam filter (`SpamFilter.SpamFilter`). A text holds rules, in order, each saying what to
/// do with an event and when:
///
///     hide "dated in the future":
///         event.created_at > now + duration("15m")
///
/// A rule starts at the start of a line with its decision (`accept`, `hide` or `drop`), then a
/// reason in quotes, which Ndk keeps with what the rule hid (optional), then a colon, then its
/// condition: a CEL expression that is true or false, over the rest of the line and the indented
/// lines after it, which may hold comments (`//`), as anywhere in the text. The first rule whose
/// condition holds decides; an event none decides is accepted. A condition that fails (an index
/// out of range...) hides the event, saying so, as a filter that throws does.
module SpamRules =

    /// A value conditions can read, by its name
    type Variable = {
        /// Its name in a condition, as "event.kind"
        Name: string
        Type: CelType
        Description: string
        /// Its value for an event: a value CEL takes (a bool, an int64, a string, a `CelTimestamp`,
        /// a list of them...). Read when a condition first asks for it, once per event.
        Read: SpamFilter.FilterContext -> Event -> obj
    }

    /// What a rule does with an event its condition holds for
    type Decision =
        | Accepts
        | Hides
        | Drops

    /// A rule, compiled
    [<NoEquality; NoComparison>]
    type Rule = {
        Decision: Decision
        /// What Ndk keeps with an event the rule hid or dropped: the reason written, else the rule's line
        Reason: string
        /// The line of the text the rule starts on, from 1
        Line: int
        /// Its condition as written, comments included
        Condition: string
        Program: Evaluator
    }

    /// What is wrong at a place of a text of rules
    type Problem = {
        /// From 1
        Line: int
        /// From 1; 0 for the whole line
        Column: int
        Message: string
    }

    module Problem =
        let text (problem: Problem) =
            if problem.Column > 0 then $"Line {problem.Line}, column {problem.Column}: {problem.Message}"
            else $"Line {problem.Line}: {problem.Message}"

    // size() as a method too ("text".size(), a list's, a map's), as the CEL spec has it: the
    // library has size(x) only
    type private SizeMethods() =
        static member val Instance = SizeMethods()
        interface ICelExtension with
            member _.ConfigureEnv builder =
                let a = CelTypes.TypeParam "A"
                let b = CelTypes.TypeParam "B"
                let overload id (receiver: CelType) (parameters: string list) =
                    OverloadDecl(id, ImmutableArray.Create<CelType> receiver, CelTypes.Int, ImmutableArray.CreateRange<string> parameters, true)
                builder.Function(
                    "size",
                    [| overload "nostra_string_size" CelTypes.String []
                       overload "nostra_bytes_size" CelTypes.Bytes []
                       overload "nostra_list_size" (CelTypes.List a) [ "A" ]
                       overload "nostra_map_size" (CelTypes.Map(a, b)) [ "A"; "B" ] |])
                |> ignore
            member _.ConfigureRuntime bind =
                let size (count: CelValue -> int) = OverloadFn(fun args -> CelValue.Of(int64 (count args[0])))
                // CEL counts a text's code points
                bind.Invoke("nostra_string_size", size (fun value -> (value :?> StringValue).Value.EnumerateRunes() |> Seq.length))
                bind.Invoke("nostra_bytes_size", size (fun value -> (value :?> BytesValue).Value.Length))
                bind.Invoke("nostra_list_size", size (fun value -> (value :?> ListValue).Elements.Length))
                bind.Invoke("nostra_map_size", size (fun value -> (value :?> MapValue).Entries.Count))
            member _.Macros = Seq.empty

    /// The variables conditions can read, and the functions they can call: CEL's, and its
    /// extensions for strings ("text".lowerAscii()...), sets (sets.intersects(a, b)...) and math
    [<NoEquality; NoComparison>]
    type Language = private {
        Variables: Variable list
        ByName: IReadOnlyDictionary<string, Variable>
        Environment: CelEnv
        Functions: FunctionRegistry
    }

    let language (variables: Variable list) : Language =
        let extensions : ICelExtension list = [
            Cel.Extensions.StringsExtension.Instance
            Cel.Extensions.SetsExtension.Instance
            Cel.Extensions.MathExtension.Instance
            SizeMethods.Instance
        ]
        let builder = CelEnv.NewBuilder()
        for extension in extensions do builder.Use extension |> ignore
        for variable in variables do builder.Variable(variable.Name, variable.Type) |> ignore
        let environment = builder.Build()
        let functions = FunctionRegistry.CreateStandard()
        for extension in environment.Extensions do
            extension.ConfigureRuntime(fun id implementation -> functions.Bind(id, implementation))
        { Variables = variables
          ByName = variables |> List.map (fun variable -> KeyValuePair(variable.Name, variable)) |> Dictionary
          Environment = environment
          Functions = functions }

    /// The variables a language's conditions can read
    let variablesOf (language: Language) = language.Variables

    /// The rules of a text, and the language they are written in
    [<NoEquality; NoComparison>]
    type RuleSet = {
        Language: Language
        Rules: Rule list
    }

    // A condition compiled, or what is wrong where in it
    let private compile (language: Language) (source: string) : Result<Evaluator, (SourceLocation * string) list> =
        let errorsOf (diagnostics: ImmutableArray<Diagnostic>) =
            diagnostics
            |> Seq.filter (fun diagnostic -> diagnostic.Severity = DiagnosticSeverity.Error)
            |> Seq.map (fun diagnostic -> diagnostic.Location, diagnostic.Message)
            |> List.ofSeq
        let parsed = Cel.Parsing.Parser.Parse(source, "rules", language.Environment.Macros)
        match errorsOf parsed.Diagnostics with
        | [] ->
            let checkedResult = Checker.Check(parsed.Expression, parsed.SourceInfo, language.Environment, parsed.Diagnostics)
            match errorsOf checkedResult.Diagnostics with
            | [] ->
                let result = checkedResult.Ast.ResultType
                if result.Equals CelTypes.Bool || result.Equals CelTypes.Dyn then
                    Ok (Evaluator(checkedResult.Ast, language.Functions, PocoAdapter(language.Environment.PocoNaming), language.Environment.TypeProvider))
                else
                    Error [ SourceLocation.Unknown, $"the condition gives a value of type {result}, not true or false" ]
            | errors -> Error errors
        | errors -> Error errors

    let private decisions = [ "accept", Accepts; "hide", Hides; "drop", Drops ]

    // The decision a line starts a rule with: its word, then no letter, digit or "_"
    let private ruleStart (line: string) =
        decisions
        |> List.tryFind (fun (word, _) ->
            line.StartsWith(word, StringComparison.Ordinal)
            && (line.Length = word.Length || not (Char.IsLetterOrDigit line[word.Length] || line[word.Length] = '_')))

    type private Header = {
        Decision: Decision
        Reason: string option
        Line: int
        /// Where the condition starts on the line, after the colon
        ConditionStart: int
    }

    // A rule's first line: its decision, a reason in quotes or none, a colon
    let private readHeader (number: int) (line: string) (word: string, decision: Decision) : Result<Header, Problem> =
        let problem (index: int) message = Error { Line = number; Column = index + 1; Message = message }
        let rec skipSpaces index = if index < line.Length && Char.IsWhiteSpace line[index] then skipSpaces (index + 1) else index
        // The reason from its opening quote, with \" \' and \\ read as the character
        let readReason (start: int) =
            let quote = line[start]
            let reason = Text.StringBuilder()
            let rec read index =
                if index >= line.Length then None
                elif line[index] = '\\' && index + 1 < line.Length then
                    reason.Append(line[index + 1]) |> ignore
                    read (index + 2)
                elif line[index] = quote then Some (reason.ToString(), index + 1)
                else
                    reason.Append(line[index]) |> ignore
                    read (index + 1)
            read (start + 1)
        let afterWord = skipSpaces word.Length
        let reason =
            if afterWord < line.Length && (line[afterWord] = '"' || line[afterWord] = '\'') then
                match readReason afterWord with
                | Some (reason, next) -> Ok (Some reason, skipSpaces next)
                | None -> problem afterWord "the reason's quotes are not closed"
            else Ok (None, afterWord)
        match reason with
        | Error problem -> Error problem
        | Ok (reason, index) when index < line.Length && line[index] = ':' ->
            Ok { Decision = decision; Reason = reason; Line = number; ConditionStart = index + 1 }
        | Ok (_, index) ->
            problem index $"a colon must follow \"{word}\" and its reason, then the condition: {word} \"reason\": condition"

    // Whether a line holds no code: blank, or a comment
    let private isEmpty (line: string) =
        let trimmed = line.TrimStart()
        trimmed = "" || trimmed.StartsWith "//"

    // How many letters to change, add or take out to make one text the other
    let private distance (a: string) (b: string) =
        let previous = Array.init (b.Length + 1) id
        let current = Array.zeroCreate (b.Length + 1)
        for i in 1 .. a.Length do
            current[0] <- i
            for j in 1 .. b.Length do
                let cost = if a[i - 1] = b[j - 1] then 0 else 1
                current[j] <- min (min (current[j - 1] + 1) (previous[j] + 1)) (previous[j - 1] + cost)
            Array.blit current 0 previous 0 current.Length
        previous[b.Length]

    // CEL says "undeclared reference to 'event'" of "event.knd", as variables' names have dots:
    // the problem names what was written, and the variable it is closest to
    let private explain (language: Language) (lines: string list) (location: SourceLocation) (message: string) =
        if message.StartsWith "undeclared reference to" && location.IsKnown && location.Line <= lines.Length then
            let line = List.item (location.Line - 1) lines
            let start = min (location.Column - 1) line.Length
            // The names joined by dots there: "event.knd", or "event.mentoins.size" before "()"
            let chain =
                line.Substring start
                |> Seq.takeWhile (fun c -> Char.IsLetterOrDigit c || c = '_' || c = '.')
                |> Seq.toArray
                |> String
            let names = chain.Split('.', StringSplitOptions.RemoveEmptyEntries)
            // "event", "event.mentoins", "event.mentoins.size"
            let written = [ for count in 1 .. names.Length -> String.Join('.', names[.. count - 1]) ]
            let closest =
                written
                |> List.collect (fun written ->
                    language.Variables |> List.map (fun variable -> written, variable.Name, distance written variable.Name))
                |> List.filter (fun (_, _, apart) -> apart <= 3)
                |> List.sortBy (fun (_, _, apart) -> apart)
                |> List.tryHead
            // Without a close one, the names up to the first no variable's name has
            let known (prefix: string) =
                language.Variables |> List.exists (fun variable -> variable.Name = prefix || variable.Name.StartsWith(prefix + "."))
            match closest, written |> List.tryFind (known >> not) with
            | Some (written, name, _), _ -> $"there is no {written}: {name}?"
            | None, Some written -> $"there is no {written} (Settings > Spam's reference lists what conditions read)"
            | None, None -> message
        else message

    // A rule from its header and its lines, the first one with spaces in place of the header, so
    // that CEL's columns are the text's
    let private ruleOf (language: Language) (header: Header) (lines: string list) : Result<Rule, Problem list> =
        if lines |> List.forall isEmpty then
            Error [ { Line = header.Line; Column = 0; Message = "the rule has no condition" } ]
        else
            let source = String.Join("\n", lines)
            match compile language source with
            | Ok program ->
                Ok { Decision = header.Decision
                     Reason = header.Reason |> Option.defaultValue $"the rule at line {header.Line}"
                     Line = header.Line
                     Condition = source.Substring(header.ConditionStart).Trim()
                     Program = program }
            | Error errors ->
                errors
                |> List.map (fun (location, message) ->
                    let message = explain language lines location message
                    if location.IsKnown then { Line = header.Line + location.Line - 1; Column = location.Column; Message = message }
                    else { Line = header.Line; Column = 0; Message = message })
                |> Error

    /// The rules a text writes, or what is wrong in it
    let parse (language: Language) (text: string) : Result<RuleSet, Problem list> =
        let lines = text.Replace("\r\n", "\n").Split '\n'
        let rules = ResizeArray<Rule>()
        let problems = ResizeArray<Problem>()
        // The rule being read: its header and its lines so far, the latest first
        let mutable current : (Header * string list) option = None
        // After a header that does not read, its lines are left out
        let mutable skipping = false
        let finish () =
            match current with
            | Some (header, linesOf) ->
                // The comments after its condition are the next rule's
                match ruleOf language header (linesOf |> List.skipWhile isEmpty |> List.rev) with
                | Ok rule -> rules.Add rule
                | Error found -> problems.AddRange found
            | None -> ()
            current <- None
        lines
        |> Array.iteri (fun index line ->
            let number = index + 1
            match ruleStart line with
            | Some start ->
                finish ()
                match readHeader number line start with
                | Ok header ->
                    current <- Some (header, [ String(' ', header.ConditionStart) + line.Substring header.ConditionStart ])
                    skipping <- false
                | Error problem ->
                    problems.Add problem
                    skipping <- true
            | None when isEmpty line || Char.IsWhiteSpace line[0] ->
                match current with
                | Some (header, linesOf) -> current <- Some (header, line :: linesOf)
                | None when isEmpty line || skipping -> ()
                | None ->
                    problems.Add { Line = number; Column = 0; Message = "this line is in no rule: a rule starts with accept, hide or drop, at the start of a line" }
            | None ->
                problems.Add {
                    Line = number
                    Column = 1
                    Message = "a rule starts with accept, hide or drop; the lines of its condition are indented" })
        finish ()
        if problems.Count = 0 then Ok { Language = language; Rules = List.ofSeq rules }
        else Error (problems |> Seq.sortBy (fun problem -> problem.Line, problem.Column) |> List.ofSeq)

    // An event's values, read as conditions ask for them, once
    type private Values(language: Language, context: SpamFilter.FilterContext, event: Event) =
        let read = Dictionary<string, obj>()
        interface IActivation with
            member _.TryResolve(name: string, value: byref<obj>) =
                match read.TryGetValue name with
                | true, known ->
                    value <- known
                    true
                | _ ->
                    match language.ByName.TryGetValue name with
                    | true, variable ->
                        let known = variable.Read context event
                        read[name] <- known
                        value <- known
                        true
                    | _ -> false

    // Whether a rule's condition holds, or why it could not tell
    let private holds (values: IActivation) (rule: Rule) : Result<bool, string> =
        try
            match rule.Program.Evaluate values with
            | :? BoolValue as result -> Ok result.Value
            | :? ErrorValue as error -> Error error.Message
            | other -> Error $"its condition gave {other}, not true or false"
        with error -> Error error.Message

    /// The spam filter of rules: the decision of the first whose condition holds, Accept when
    /// none holds, Hide when a condition fails
    let filter (rules: RuleSet) : SpamFilter.SpamFilter =
        fun context event ->
            let values = Values(rules.Language, context, event)
            let rec judge (remaining: Rule list) =
                match remaining with
                | [] -> SpamFilter.Accept
                | rule :: rest ->
                    match holds values rule with
                    | Ok false -> judge rest
                    | Ok true ->
                        match rule.Decision with
                        | Accepts -> SpamFilter.Accept
                        | Hides -> SpamFilter.Hide rule.Reason
                        | Drops -> SpamFilter.Drop rule.Reason
                    | Error message -> SpamFilter.Hide $"the rule at line {rule.Line} failed: {message}"
            judge rules.Rules

    /// The values Ndk gives conditions, of the event, its author and where it came from. `clock`
    /// tells the time it is (`now`).
    let variables (clock: unit -> DateTime) : Variable list =
        let variable name celType description read =
            { Name = name; Type = celType; Description = description; Read = read }
        let timestamp (time: DateTime) = box (CelTimestamp((time - DateTime.UnixEpoch).Ticks * 100L))
        let strings = CelTypes.List CelTypes.String
        let isKey (text: string) = text.Length = 64 && text |> Seq.forall Uri.IsHexDigit
        // A profile is judged by what it says, not by the one it would replace
        let profileOf (context: SpamFilter.FilterContext) (event: Event) =
            if event.Kind = Kind.Metadata then
                Thoth.Json.Net.Decode.fromString Profile.Decode.profile event.Content |> Result.toOption
            else
                context.ProfileOf event.PubKey
        [ variable "event.id" CelTypes.String "Its id, in hex" (fun _ event -> box (EventId.toHex event.Id))
          variable "event.pubkey" CelTypes.String "Its author's public key, in hex" (fun _ event -> box (AuthorId.toHex event.PubKey))
          variable "event.kind" CelTypes.Int "Its kind: 0 a profile, 1 a note, 6 a repost, 7 a reaction, 1111 a comment, 30023 an article..."
              (fun _ event -> box (int64 event.Kind))
          variable "event.created_at" CelTypes.Timestamp "The date its author gave it" (fun _ event -> timestamp event.CreatedAt)
          variable "event.content" CelTypes.String "Its content" (fun _ event -> box event.Content)
          variable "event.tags" (CelTypes.List strings) "Its tags, each a list of strings: [\"p\", key, relay]..."
              (fun _ event -> box [| for Tag (key, values) in event.Tags -> Array.ofList (key :: values) |])
          variable "event.mentions" strings "The public keys its \"p\" tags name, each once, in hex"
              (fun _ event ->
                  event.Tags
                  |> List.choose (function Tag ("p", key :: _) when isKey key -> Some (key.ToLowerInvariant()) | _ -> None)
                  |> List.distinct
                  |> Array.ofList
                  |> box)
          variable "event.hashtags" strings "Its hashtags (\"t\" tags), each once, in lowercase"
              (fun _ event ->
                  event.Tags
                  |> List.choose (function Tag ("t", value :: _) -> Some (value.ToLowerInvariant()) | _ -> None)
                  |> List.distinct
                  |> Array.ofList
                  |> box)
          variable "event.pow" CelTypes.Int "Its proof of work (NIP-13), in bits: 0 without a \"nonce\" tag"
              (fun _ event -> box (Event.proofOfWork event |> Option.defaultValue 0 |> int64))
          variable "author.followed" CelTypes.Bool "Whether an account is its author or follows them"
              (fun context event ->
                  let author = AuthorId.toBytes event.PubKey
                  let isAuthor (someone: AuthorId) = AuthorId.toBytes someone = author
                  context.Accounts
                  |> List.exists (fun account -> isAuthor account || context.FollowsOf account |> List.exists isAuthor)
                  |> box)
          variable "author.followers" CelTypes.Int
              "How many of the authors the accounts follow follow its author (the web of trust), by the follow lists Ndk holds"
              (fun context event -> box (int64 (context.FollowersAmongFollows event.PubKey)))
          variable "author.name" CelTypes.String
              "Its author's name (their profile's \"name\"), \"\" when Ndk holds no profile of theirs; a profile's own"
              (fun context event -> box (profileOf context event |> Option.map _.Name |> Option.defaultValue ""))
          variable "author.picture" CelTypes.String
              "The address of its author's profile picture, \"\" when they have none or Ndk holds no profile of theirs; a profile's own"
              (fun context event -> box (profileOf context event |> Option.map _.Picture |> Option.defaultValue ""))
          variable "relay" CelTypes.String "The relay that sent it, as \"wss://relay.example.com\""
              (fun context _ -> box (RelayInformation.normalizeUrl context.Relay.OriginalString))
          variable "subscription.id" CelTypes.String "The id of the subscription it came on" (fun context _ -> box context.SubscriptionId)
          variable "now" CelTypes.Timestamp "The time it is judged" (fun _ _ -> timestamp (clock ())) ]
