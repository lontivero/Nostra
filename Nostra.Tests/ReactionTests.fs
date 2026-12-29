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

type ``Reading reactions (NIP-25)``() =

    [<Fact>]
    let ``The event reacted to and its author are the last "e" and "p" tags`` () =
        let liked, other = note (), note ()
        let reaction =
            Event.create Kind.Reaction
                [ Tag ("e", [ EventId.toHex other.Id ])
                  Tag ("p", [ AuthorId.toHex other.PubKey ])
                  Tag ("e", [ EventId.toHex liked.Id ])
                  Tag ("p", [ AuthorId.toHex liked.PubKey ]) ]
                "+"
            |> Event.sign (SecretKey.createNewRandom ())
        Reaction.reactedEvent reaction |> Option.map EventId.toHex |> should equal (Some (EventId.toHex liked.Id))
        Reaction.reactedAuthor reaction |> Option.map AuthorId.toHex |> should equal (Some (AuthorId.toHex liked.PubKey))
        Reaction.reactedAddress reaction |> should equal (None: string option)

    [<Fact>]
    let ``A reaction to an article names its address`` () =
        let article = Event.create Kind.Article [ Tag ("d", [ "my-article" ]) ] "# Title" |> Event.sign (SecretKey.createNewRandom ())
        let reaction = Event.createReaction article "" "+" |> Event.sign (SecretKey.createNewRandom ())
        Reaction.reactedAddress reaction |> should equal (Event.addressOf article)

    [<Fact>]
    let ``A custom emoji reaction gives its picture in an "emoji" tag`` () =
        let liked = note ()
        let picture = "https://example.com/soapbox.png"
        let reaction = Reaction.create liked "" ":soapbox:" (Some picture)
        reaction.Content |> should equal ":soapbox:"
        reaction.Tags |> List.last |> should equal (Tag ("emoji", [ "soapbox"; picture ]))
        reaction |> Event.sign (SecretKey.createNewRandom ()) |> Reaction.emojiPicture |> should equal (Some picture)

    [<Fact>]
    let ``Only a shortcode gets a picture`` () =
        let liked = note ()
        for content in [ "🔥"; ":not a shortcode:"; "+" ] do
            (Reaction.create liked "" content (Some "https://example.com/soapbox.png")).Tags
            |> should equal (Event.createReaction liked "" content).Tags
