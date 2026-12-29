module SpamRulesTests

open System
open System.IO
open Nostra
open Nostra.Ndk
open Xunit
open FsUnit.Xunit

let now = DateTime(2026, 12, 24, 12, 0, 0, DateTimeKind.Utc)

/// What the desktop app adds to Ndk's variables (`NdkClient.appRuleVariables`): its default rules
/// read them, and the tests do not reference the app
let appVariables : SpamRules.Variable list = [
    { Name = "subscription.search"
      Type = Cel.Types.CelTypes.Bool
      Description = ""
      Read = fun context _ -> box (context.SubscriptionId.StartsWith "search-") }
    { Name = "subscription.relay_feed"
      Type = Cel.Types.CelTypes.Bool
      Description = ""
      Read = fun context _ -> box (context.SubscriptionId.StartsWith "notes-relay-") } ]

let language = SpamRules.language (SpamRules.variables (fun () -> now) @ appVariables)

let problemsOf (text: string) =
    match SpamRules.parse language text with
    | Ok _ -> []
    | Error problems -> problems |> List.map SpamRules.Problem.text

let filterOf (text: string) =
    match SpamRules.parse language text with
    | Ok rules -> SpamRules.filter rules
    | Error problems -> failwithf "The rules have problems: %A" problems

let context (subscription: SubscriptionId) : SpamFilter.FilterContext =
    { Relay = Uri "wss://relay.example.com/"
      SubscriptionId = subscription
      Accounts = []
      FollowsOf = fun _ -> []
      FollowersAmongFollows = fun _ -> 0
      ProfileOf = fun _ -> None }

let noteBy (secret: SecretKey) (createdAt: DateTime) (tags: Tag list) (content: string) =
    { Event.createNote content with CreatedAt = createdAt; Tags = tags } |> Event.sign secret

let note (tags: Tag list) (content: string) = noteBy (SecretKey.createNewRandom ()) now tags content

let newKey () = SecretKey.createNewRandom () |> SecretKey.getPubKey |> AuthorId.toHex

let defaultRules () = File.ReadAllText(Path.Combine("TestData", "spam-rules.cel"))

[<Fact>]
let ``The app's default rules have no problems`` () =
    match SpamRules.parse language (defaultRules ()) with
    | Ok rules -> rules.Rules |> List.map (fun rule -> rule.Decision, rule.Line) |> List.length |> should equal 7
    | Error problems -> failwithf "%A" (problems |> List.map SpamRules.Problem.text)

[<Fact>]
let ``The app's default rules hide spam, and strangers' links`` () =
    let filter = filterOf (defaultRules ())
    let accountSecret = SecretKey.createNewRandom ()
    let account = SecretKey.getPubKey accountSecret
    let friendSecret = SecretKey.createNewRandom ()
    let friend = SecretKey.getPubKey friendSecret
    let followedBy (followers: int) (subscription: SubscriptionId) =
        { context subscription with
            Accounts = [ account ]
            FollowsOf = fun someone -> if AuthorId.toBytes someone = AuthorId.toBytes account then [ friend ] else []
            FollowersAmongFollows = fun _ -> followers }
    let mentioning count = [ for _ in 1 .. count -> Tag ("p", [ newKey () ]) ]
    let hashtags count = [ for i in 1 .. count -> Tag ("t", [ $"tag{i}" ]) ]
    let ofKind kind content = { Event.createNote content with Kind = kind; CreatedAt = now } |> Event.sign (SecretKey.createNewRandom ())
    let future = noteBy (SecretKey.createNewRandom ()) (now.AddHours 1.0) [] "pinned"

    // The account's follows, whatever they post
    filter (followedBy 0 "feed") (noteBy friendSecret (now.AddDays 1.0) (mentioning 40) "hi") |> should equal SpamFilter.Accept
    // The web of trust: a stranger's link is hidden, unless one follow of the account's follows them
    let link = "see https://example.com"
    filter (followedBy 0 "thread") (note [] link) |> should equal (SpamFilter.Hide "outside the web of trust")
    filter (followedBy 0 "thread") (ofKind Kind.Comment link) |> should equal (SpamFilter.Hide "outside the web of trust")
    filter (followedBy 1 "thread") (note [] link) |> should equal SpamFilter.Accept
    // A stranger's note without a link
    filter (followedBy 0 "thread") (note [] "hi") |> should equal SpamFilter.Accept
    filter (followedBy 0 "thread") (ofKind Kind.Comment "hi") |> should equal SpamFilter.Accept
    // Other kinds than notes and comments
    filter (followedBy 0 "thread") (ofKind Kind.Reaction "+") |> should equal SpamFilter.Accept
    // Spam, even from the web of trust
    filter (followedBy 5 "thread") future |> should equal (SpamFilter.Hide "dated in the future")
    filter (followedBy 5 "thread") (noteBy (SecretKey.createNewRandom ()) (now.AddMinutes 14.0) [] "soon") |> should equal SpamFilter.Accept
    filter (followedBy 5 "thread") (note (mentioning 31) "hi") |> should equal (SpamFilter.Hide "mentions over 30 authors")
    filter (followedBy 5 "thread") (note (mentioning 30) "hi") |> should equal SpamFilter.Accept
    filter (followedBy 5 "thread") (note (hashtags 21) "hi") |> should equal (SpamFilter.Hide "over 20 hashtags")
    // What a search finds is from anyone, but not spam
    filter (followedBy 0 "search-1") (note [] "see https://example.com") |> should equal SpamFilter.Accept
    filter (followedBy 0 "search-1") future |> should equal (SpamFilter.Hide "dated in the future")
    // A relay's feed shows the relay as it is
    filter (followedBy 0 "notes-relay-1") future |> should equal SpamFilter.Accept

[<Fact>]
let ``The first rule whose condition holds decides, and none accepts`` () =
    let filter =
        filterOf """
// Comments are left out
drop "says x":
    event.content.contains("x")   // a comment after the condition

accept: event.content == "yz"
hide "says y":
    event.content
        .contains("y")
"""
    let judge content = filter (context "feed") (note [] content)

    judge "xy" |> should equal (SpamFilter.Drop "says x")
    judge "yz" |> should equal SpamFilter.Accept
    judge "y" |> should equal (SpamFilter.Hide "says y")
    judge "z" |> should equal SpamFilter.Accept

[<Fact>]
let ``A rule without a reason gives its line`` () =
    let filter = filterOf "\n\nhide: true\n"

    filter (context "feed") (note [] "hi") |> should equal (SpamFilter.Hide "the rule at line 3")

[<Fact>]
let ``A condition that fails hides the event, saying which`` () =
    let filter = filterOf """hide "never": event.tags[5][0] == "p" """

    match filter (context "feed") (note [] "hi") with
    | SpamFilter.Hide reason -> reason |> should startWith "the rule at line 1 failed: "
    | verdict -> failwithf "%A" verdict

[<Fact>]
let ``Lines end as on any system`` () =
    let filter = filterOf "hide \"y\":\r\n    event.content\r\n    == \"y\"\r\n"

    filter (context "feed") (note [] "y") |> should equal (SpamFilter.Hide "y")

[<Fact>]
let ``What a text gets wrong is told at its line and column`` () =
    // What CEL says, at the text's line and column: a name with a dot is told whole
    problemsOf "// rules\naccept: author.followed\n\nhide \"x\":\n    event.knd == 1\n"
    |> should equal [ "Line 5, column 5: there is no event.knd: event.kind?" ]
    problemsOf "hide \"x\": event.kind == == 1"
    |> List.head
    |> should equal "Line 1, column 25: unexpected token: '=='"
    // The rules' own form
    problemsOf "hide \"reason\" event.kind == 1"
    |> should equal [ "Line 1, column 15: a colon must follow \"hide\" and its reason, then the condition: hide \"reason\": condition" ]
    problemsOf "hide \"oops: event.kind == 1" |> should equal [ "Line 1, column 6: the reason's quotes are not closed" ]
    problemsOf "  event.kind == 1" |> should equal [ "Line 1: this line is in no rule: a rule starts with accept, hide or drop, at the start of a line" ]
    problemsOf "accept: true\nHide: true"
    |> should equal [ "Line 2, column 1: a rule starts with accept, hide or drop; the lines of its condition are indented" ]
    problemsOf "accept:\n    // nothing\n\nhide: true" |> should equal [ "Line 1: the rule has no condition" ]
    problemsOf "accept: event.kind + 1" |> should equal [ "Line 1: the condition gives a value of type int, not true or false" ]
    problemsOf "accept: unknown" |> should equal [ "Line 1, column 9: there is no unknown (Settings > Spam's reference lists what conditions read)" ]
    // Every problem, in order
    problemsOf "accept: event.mentoins.size() > 3 || evnt.kind == 1"
    |> should equal [ "Line 1, column 9: there is no event.mentoins: event.mentions?"; "Line 1, column 38: there is no evnt.kind: event.kind?" ]
    problemsOf "hide: evnt.kind == 1\nfoo\nhide: true" |> List.length |> should equal 2

[<Fact>]
let ``An empty text accepts everything`` () =
    let filter = filterOf "// No rules\n"

    filter (context "feed") (note [] "hi") |> should equal SpamFilter.Accept

[<Fact>]
let ``Conditions read the event, its author and where it came from`` () =
    let author = SecretKey.createNewRandom ()
    let mentioned = newKey ()
    let event =
        noteBy author (now.AddMinutes -5.0)
            [ Tag ("p", [ mentioned ]); Tag ("p", [ mentioned.ToUpperInvariant() ]); Tag ("p", [ "not a key" ])
              Tag ("t", [ "Nostr" ]); Tag ("t", [ "nostr" ]); Tag ("t", [ "art" ]); Tag ("client", [ "x" ]) ]
            "héllo"
    let holds condition = filterOf $"hide \"yes\": {condition}" (context "search-2") event = SpamFilter.Hide "yes"

    holds $"event.id == \"{EventId.toHex event.Id}\"" |> should equal true
    holds $"event.pubkey == \"{AuthorId.toHex event.PubKey}\"" |> should equal true
    holds "event.kind == 1" |> should equal true
    holds "now - event.created_at == duration(\"5m\")" |> should equal true
    holds "event.content.size() == 5 && size(event.content) == 5" |> should equal true
    holds "event.tags.size() == 7 && event.tags[6] == [\"client\", \"x\"]" |> should equal true
    holds "event.tags.exists(t, t[0] == \"client\")" |> should equal true
    holds $"event.mentions == [\"{mentioned}\"]" |> should equal true
    holds "event.hashtags == [\"nostr\", \"art\"]" |> should equal true
    holds "sets.intersects(event.hashtags, [\"art\", \"spam\"])" |> should equal true
    holds "event.content.lowerAscii().startsWith(\"h\")" |> should equal true
    holds "event.pow == 0" |> should equal true
    holds "!author.followed && author.followers == 0" |> should equal true
    holds "relay == \"wss://relay.example.com\"" |> should equal true
    holds "subscription.id == \"search-2\" && subscription.search && !subscription.relay_feed" |> should equal true

[<Fact>]
let ``Conditions read the author's name and picture, of a profile its own`` () =
    let author = SecretKey.createNewRandom ()
    let profile : Profile = { Name = "alice"; About = ""; Picture = "https://example.com/alice.png"; Additional = [] }
    let holding =
        { context "feed" with
            ProfileOf = fun someone ->
                if AuthorId.toBytes someone = AuthorId.toBytes (SecretKey.getPubKey author) then Some profile else None }
    let holds event condition = filterOf $"hide \"yes\": {condition}" holding event = SpamFilter.Hide "yes"
    let profileSaying content =
        { Event.createNote content with Kind = Kind.Metadata; CreatedAt = now } |> Event.sign author

    holds (noteBy author now [] "hi") "author.name == \"alice\" && author.picture == \"https://example.com/alice.png\""
    |> should equal true
    // An author whose profile Ndk does not hold
    holds (note [] "hi") "author.name == \"\" && author.picture == \"\"" |> should equal true
    // A profile is judged by what it says
    holds (profileSaying """{"name":"bob","picture":"https://example.com/bob.png"}""") "author.name == \"bob\" && author.picture.endsWith(\"bob.png\")"
    |> should equal true
    holds (profileSaying "not json") "author.name == \"\"" |> should equal true

[<Fact>]
let ``A value is read when a condition first asks for it, once per event`` () =
    let reads = ref 0
    let counted : SpamRules.Variable =
        { Name = "author.counted"
          Type = Cel.Types.CelTypes.Int
          Description = ""
          Read = fun _ _ -> reads.Value <- reads.Value + 1; box 3L }
    let language = SpamRules.language (SpamRules.variables (fun () -> now) @ [ counted ])
    let rules text = match SpamRules.parse language text with Ok rules -> SpamRules.filter rules | Error problems -> failwithf "%A" problems

    rules "hide: event.kind == 7 && author.counted > 1" (context "feed") (note [] "hi") |> should equal SpamFilter.Accept
    reads.Value |> should equal 0
    rules "hide: author.counted > 5\nhide: author.counted == 3" (context "feed") (note [] "hi") |> should equal (SpamFilter.Hide "the rule at line 2")
    reads.Value |> should equal 1
