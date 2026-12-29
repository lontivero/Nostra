namespace Nostra.Desktop

open System
open System.IO
open Nostra.Ndk

/// The spam rules: spam-rules.cel, rules in CEL (Ndk's `SpamRules`) that judge what relays send.
/// The app ships with its default rules beside its binaries (`shippedPath`); the first run writes
/// them next to the accounts file (`pathNextTo`), and the app reads that copy, which the user
/// edits in Settings > Spam or elsewhere. A copy with problems, or that cannot be read, is not
/// applied: the shipped rules are.
module SpamRulesFile =

    let private fileName = "spam-rules.cel"

    /// The rules of the app whose accounts are saved in `accountsFile`
    let pathNextTo (accountsFile: string) =
        Path.Combine(Path.GetDirectoryName accountsFile |> Option.ofObj |> Option.defaultValue "", fileName)

    /// The rules that ship with the app, beside its binaries and its config.json (`AppConfig.shippedPath`)
    let shippedPath =
        Path.Combine(Path.GetDirectoryName AppConfig.shippedPath |> Option.ofObj |> Option.defaultValue AppContext.BaseDirectory, fileName)

    /// Which rules judge what relays send
    type Applied =
        /// The file's, this many
        | FileRules of count: int
        /// The shipped ones, this many: the file has problems or could not be read
        | ShippedRules of count: int
        /// None, and every event is accepted: the shipped rules could not be read either
        | NoRules

    /// The file as read or written, and the rules that apply
    [<NoEquality; NoComparison>]
    type Loaded = {
        /// The file's text: empty when it could not be read
        Text: string
        /// What is wrong in its rules
        Problems: SpamRules.Problem list
        /// Why it could not be read
        Failure: string option
        Applied: Applied
        /// The rules that apply: None for `NoRules`
        Rules: SpamRules.RuleSet option
    }

    /// The shipped rules' text, or why it could not be read
    let shippedText (shipped: string) : Result<string, string> =
        try Ok (File.ReadAllText shipped)
        with error -> Error $"{shipped} could not be read: {error.Message}"

    /// The rules of the file's text: its own when they have no problems, else the shipped ones.
    /// `failure` says why the file could not be read (its text is then empty).
    let ofText (language: SpamRules.Language) (shipped: string) (text: string) (failure: string option) : Loaded =
        let shippedInstead problems =
            let rules =
                shippedText shipped
                |> Result.toOption
                |> Option.bind (SpamRules.parse language >> Result.toOption)
            { Text = text
              Problems = problems
              Failure = failure
              Applied = rules |> Option.map (fun rules -> ShippedRules rules.Rules.Length) |> Option.defaultValue NoRules
              Rules = rules }
        match failure with
        | Some _ -> shippedInstead []
        | None ->
            match SpamRules.parse language text with
            | Ok rules -> { Text = text; Problems = []; Failure = None; Applied = FileRules rules.Rules.Length; Rules = Some rules }
            | Error problems -> shippedInstead problems

    /// The rules in `path`, written from the shipped ones the first time (and when the user
    /// removed the file)
    let load (language: SpamRules.Language) (shipped: string) (path: string) : Loaded =
        let created =
            if File.Exists path then Ok ()
            else
                shippedText shipped
                |> Result.bind (fun text ->
                    try
                        Path.GetDirectoryName path |> Option.ofObj |> Option.iter (Directory.CreateDirectory >> ignore)
                        // Its text, not the file: a copy would keep the mode of a read-only install
                        File.WriteAllText(path, text)
                        Ok ()
                    with error ->
                        Error $"{path} could not be written: {error.Message}")
        let read =
            created
            |> Result.bind (fun () ->
                try Ok (File.ReadAllText path)
                with error -> Error $"{path} could not be read: {error.Message}")
        match read with
        | Ok text -> ofText language shipped text None
        | Error failure -> ofText language shipped "" (Some failure)

    /// Writes the rules in `path`, through a file beside it: a failure leaves it as it was
    let save (path: string) (text: string) : Result<unit, string> =
        try
            Path.GetDirectoryName path |> Option.ofObj |> Option.iter (Directory.CreateDirectory >> ignore)
            let temporary = path + ".tmp"
            File.WriteAllText(temporary, text)
            File.Move(temporary, path, true)
            Ok ()
        with error ->
            Error error.Message
