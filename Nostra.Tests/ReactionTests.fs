module ReactionTests

open Xunit
open FsUnit.Xunit
open Nostra

let private note () =
    Event.createNote "hello" |> Event.sign (SecretKey.createNewRandom ())

type ``Reactions (NIP-25) and deletion requests (NIP-09)``() =

    [<Fact>]
    let ``A reaction names the event, its author and its kind`` () =
        let liked = note ()
        let reaction = Event.createReaction liked "wss://relay.example.com" "+"
        reaction.Kind |> should equal Kind.Reaction
        reaction.Content |> should equal "+"
        reaction.Tags |> should equal [
            Tag ("e", [ EventId.toHex liked.Id; "wss://relay.example.com"; AuthorId.toHex liked.PubKey ])
            Tag ("p", [ AuthorId.toHex liked.PubKey ])
            Tag ("k", [ "1" ]) ]

    // Clients read the last "e" tag as the event reacted to
    [<Fact>]
    let ``The event reacted to is the last one it names`` () =
        let liked = note ()
        let reaction = Event.createReaction liked "" "🔥" |> Event.sign (SecretKey.createNewRandom ())
        Tag.findEvents reaction.Tags |> List.last |> EventId.toHex |> should equal (EventId.toHex liked.Id)
        Event.verify reaction |> should equal true

    [<Fact>]
    let ``A deletion request names each event and each kind once`` () =
        let first, second, third = note (), note (), note ()
        let request = Event.createDeletionRequest [ first.Id, Kind.Reaction; second.Id, Kind.Reaction; third.Id, Kind.Text ] ""
        request.Kind |> should equal Kind.Delete
        request.Content |> should equal ""
        request.Tags |> should equal [
            Tag ("e", [ EventId.toHex first.Id ])
            Tag ("e", [ EventId.toHex second.Id ])
            Tag ("e", [ EventId.toHex third.Id ])
            Tag ("k", [ "7" ])
            Tag ("k", [ "1" ]) ]

    // A pubkey after the event id parses as an event id too
    [<Fact>]
    let ``The events of "e" tags are their first values only`` () =
        let first, second = note (), note ()
        let tags = [
            Tag ("e", [ EventId.toHex first.Id; "wss://relay.example.com"; "reply"; AuthorId.toHex first.PubKey ])
            Tag ("p", [ AuthorId.toHex second.PubKey ])
            Tag ("e", [ EventId.toHex second.Id; ""; AuthorId.toHex second.PubKey ])
            Tag ("e", [ EventId.toHex first.Id ]) ]
        Tag.findEvents tags |> List.map EventId.toHex |> should equal [ EventId.toHex first.Id; EventId.toHex second.Id ]
