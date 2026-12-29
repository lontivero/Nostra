module RepostTests

open Xunit
open FsUnit.Xunit
open Nostra

let private author = SecretKey.createNewRandom ()
let private reposter = SecretKey.createNewRandom ()

let private note (text: string) = Event.createNote text |> Event.sign author

let private hexOf (author: SecretKey) = AuthorId.toHex (SecretKey.getPubKey author)

type ``Reposts (NIP-18)``() =

    [<Fact>]
    let ``A repost shares the note it names and holds`` () =
        let shared = note "worth sharing"
        let repost = Event.createRepost shared "wss://relay.example.com" |> Event.sign reposter
        Repost.isKind repost.Kind |> should equal true
        Repost.sharedEvent repost |> Option.map EventId.toHex |> should equal (Some (EventId.toHex shared.Id))
        Repost.heldEvent repost |> Option.map (fun held -> EventId.toHex held.Id) |> should equal (Some (EventId.toHex shared.Id))
        Repost.sharedAuthor repost |> Option.map AuthorId.toHex |> should equal (Some (hexOf author))
        Repost.sharedKind repost |> should equal (Some Kind.Text)
        Repost.sharedAddress repost |> should equal (None: string option)

    [<Fact>]
    let ``A note held whose signature fails, or that is not the one named, is not taken`` () =
        let shared = note "worth sharing"
        let forged = { shared with Content = "something else" }
        let other = note "another"
        let holding (held: Event) =
            Event.create Kind.Repost [ Tag ("e", [ EventId.toHex shared.Id ]) ] (Event.serialize held) |> Event.sign reposter
        Repost.heldEvent (holding forged) |> should equal (None: Event option)
        Repost.heldEvent (holding other) |> should equal (None: Event option)
        // The "e" tag names what is shared, whatever the content holds
        Repost.sharedEvent (holding other) |> Option.map EventId.toHex |> should equal (Some (EventId.toHex shared.Id))

    [<Fact>]
    let ``Without a note held, the "e" tag and the last "p" tag say what is shared and whose`` () =
        let shared = note "worth sharing"
        let someone = hexOf (SecretKey.createNewRandom ())
        let repost =
            Event.create Kind.Repost [ Tag ("e", [ EventId.toHex shared.Id ]); Tag ("p", [ someone ]); Tag ("p", [ (hexOf author).ToUpperInvariant() ]) ] ""
            |> Event.sign reposter
        Repost.sharedEvent repost |> Option.map EventId.toHex |> should equal (Some (EventId.toHex shared.Id))
        Repost.heldEvent repost |> should equal (None: Event option)
        Repost.sharedAuthor repost |> Option.map AuthorId.toHex |> should equal (Some (hexOf author))

    [<Fact>]
    let ``Without an "e" tag, the note held is the one shared`` () =
        let shared = note "worth sharing"
        let repost = Event.create Kind.Repost [] (Event.serialize shared) |> Event.sign reposter
        Repost.sharedEvent repost |> Option.map EventId.toHex |> should equal (Some (EventId.toHex shared.Id))

    [<Fact>]
    let ``A generic repost says the kind and the address of what it shares`` () =
        let article = Event.create Kind.Article [ Tag ("d", [ "my-article" ]) ] "# Title" |> Event.sign author
        let repost =
            Event.create Kind.GenericRepost
                [ Tag ("e", [ EventId.toHex article.Id ])
                  Tag ("p", [ hexOf author ])
                  Tag ("k", [ "30023" ])
                  // Written with the key in uppercase: read as Event.address writes it
                  Tag ("a", [ $"30023:{(hexOf author).ToUpperInvariant()}:my-article" ]) ]
                (Event.serialize article)
            |> Event.sign reposter
        Repost.isKind repost.Kind |> should equal true
        Repost.sharedKind repost |> should equal (Some Kind.Article)
        Repost.sharedAddress repost |> should equal (Event.addressOf article)
        Repost.heldEvent repost |> Option.map (fun held -> EventId.toHex held.Id) |> should equal (Some (EventId.toHex article.Id))

    [<Fact>]
    let ``A repost of kind 6 that names an article by its address alone shares that address`` () =
        let article = Event.create Kind.Article [ Tag ("d", [ "my-article" ]) ] "# Title" |> Event.sign author
        let repost =
            Event.create Kind.Repost [ Tag ("a", [ $"30023:{hexOf author}:my-article" ]); Tag ("p", [ hexOf author ]) ] ""
            |> Event.sign reposter
        Repost.sharedEvent repost |> should equal (None: EventId option)
        Repost.sharedAddress repost |> should equal (Event.addressOf article)

    [<Fact>]
    let ``A note is no repost`` () =
        let text = note "just a note"
        Repost.isKind text.Kind |> should equal false
        Repost.sharedKind { text with Tags = [ Tag ("k", [ "30023" ]) ] } |> should equal (None: Kind option)
