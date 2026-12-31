module FeedLoadTests

open System
open Xunit
open FsUnit.Xunit
open Nostra.Desktop
open Fixtures

let private alice, bob, carol = person (), person (), person ()

let private start, latest = DateTime(2026, 12, 29, 12, 0, 0), DateTime(2026, 12, 31, 11, 0, 0)

/// Alice's feed, of her and whom she follows, after the relays answered for some of them
let private load (follows: Person list) (answered: Person list) : App.FeedLoad =
    { FeedOf = alice.Key; Follows = follows |> List.map _.Key; Answered = answered |> List.map _.Key; Notes = None; Metadata = None }

let private id (person: Person) = hex person.Key

/// Whom the feed asks for the notes of, as hex, with since when
let private asked (load: App.FeedLoad) =
    App.FeedLoad.notesSince start latest load |> List.map (fun (authors, since) -> authors |> List.map hex, since)

type ``The notes a feed asks for``() =

    [<Fact>]
    let ``An author just followed is asked for from the start, the others since the feed's newest note`` () =
        load [ bob; carol ] [ alice; bob ]
        |> asked
        |> should equal [ [ id alice; id bob ], latest; [ id carol ], start ]

    [<Fact>]
    let ``Before the relays answered, every author is asked for from the start`` () =
        load [ bob ] [] |> asked |> should equal [ [ id alice; id bob ], start ]

    [<Fact>]
    let ``Once they answered for all, every author is asked for since the newest note`` () =
        load [ bob ] [ alice; bob ] |> asked |> should equal [ [ id alice; id bob ], latest ]

    [<Fact>]
    let ``An author in the feed twice, as the account follows itself, is asked for once`` () =
        load [ alice; bob ] [] |> asked |> should equal [ [ id alice; id bob ], start ]
