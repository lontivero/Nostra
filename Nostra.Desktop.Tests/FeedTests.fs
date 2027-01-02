module FeedTests

open Xunit
open FsUnit.Xunit
open Nostra
open Nostra.Desktop
open Fixtures

let private alice, bob, carol = person (), person (), person ()

/// Alice's feed, which lists Bob's notes and her own
let private feed () =
    Feed.init ()
    |> Feed.withFeeds [ Follows alice.Key ]
    |> run Feed.update [ Feed.FeedAuthors (alice.Key, [ bob.Key ]) ]

let private listed (model: Feed.Model) =
    (Feed.feedList (Follows alice.Key) model |> Option.get).Events |> List.map _.Content

let private held (model: Feed.Model) =
    (Feed.feedList (Follows alice.Key) model |> Option.get).HeldEvents |> List.map _.Content

let private isCached (note: FeedEvent) (model: Feed.Model) = model.EventCache.ContainsKey (EventId.toBytes note.Id)

type ``A feed's notes``() =

    [<Fact>]
    let ``A note of an author the feed follows is listed, newest first`` () =
        let model = feed () |> run Feed.update [ Feed.EventReceived (note bob 10.0 "older"); Feed.EventReceived (note alice 5.0 "newer") ]
        listed model |> should equal [ "newer"; "older" ]

    [<Fact>]
    let ``A note of an author it does not follow is only cached`` () =
        let stranger = note carol 5.0 "not followed"
        let model = feed () |> run Feed.update [ Feed.EventReceived stranger ]
        listed model |> should be Empty
        isCached stranger model |> should equal true

    [<Fact>]
    let ``A reply is cached, not listed`` () =
        let parent = noteEvent bob 10.0 "a note"
        let answer = reply bob 5.0 parent "a reply"
        let model = feed () |> run Feed.update [ Feed.EventReceived (shown parent); Feed.EventReceived answer ]
        listed model |> should equal [ "a note" ]
        isCached answer model |> should equal true

    [<Fact>]
    let ``A note received twice is listed once`` () =
        let twice = note bob 5.0 "twice"
        let model = feed () |> run Feed.update [ Feed.EventReceived twice; Feed.EventReceived twice ]
        listed model |> should equal [ "twice" ]

    [<Fact>]
    let ``A note that arrives while the feed is scrolled down waits for Show, which scrolls to the top`` () =
        let scrolled = feed () |> run Feed.update [ Feed.EventReceived (note bob 10.0 "shown"); Feed.AtTopChanged (Follows alice.Key, false); Feed.EventReceived (note bob 1.0 "new") ]
        listed scrolled |> should equal [ "shown" ]
        held scrolled |> should equal [ "new" ]
        let shown = scrolled |> run Feed.update [ Feed.ShowNewNotes (Follows alice.Key) ]
        listed shown |> should equal [ "new"; "shown" ]
        held shown |> should be Empty
        (Feed.feedList (Follows alice.Key) shown |> Option.get).ScrollToTopRequests |> should equal 1

    [<Fact>]
    let ``Unfollowing an author takes their notes out of the feed`` () =
        let model = feed () |> run Feed.update [ Feed.EventReceived (note bob 5.0 "bob's"); Feed.FeedAuthors (alice.Key, []) ]
        listed model |> should be Empty
