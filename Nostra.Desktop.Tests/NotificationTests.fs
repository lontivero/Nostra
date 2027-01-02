module NotificationTests

open Xunit
open FsUnit.Xunit
open Nostra
open Nostra.Desktop
open Fixtures

let private alice, bob, carol = person (), person (), person ()

let private article (author: Person) =
    Event.create Kind.Article [ Tag ("d", [ "my-article" ]); Tag ("title", [ "An article" ]) ] "# An article" |> signed author 30.0

/// A note of Bob's as the compose box publishes it: with the tags of what its text quotes
let private quoting (text: string) =
    Event.createNote text |> Markdown.withReferenceTags |> signed bob 1.0

let private naddrOf (event: Event) =
    "nostr:" + Shareable.encodeNaddr (event.Kind, event.PubKey, "my-article", [])

/// What Alice is told of an event: its action's name, the id and the address it is about
let private toldAlice (event: Event) =
    NostrService.notificationOf [] alice.Key event
    |> Option.map (fun notification ->
        let action =
            match notification.Action with
            | Quoted _ -> "quoted"
            | Mentioned _ -> "mentioned"
            | Reposted -> "reposted"
            | other -> string other
        action, notification.About |> Option.map EventId.toHex, notification.AboutAddress)

/// What Alice should be told, typed as `toldAlice` gives it
let private told (action: string) (about: string option) (address: string option) = Some (action, about, address)

[<Fact>]
let ``A generic repost of the account's article notifies it, naming the article's version and address`` () =
    let article = article alice
    let repost = Repost.create article "wss://relay.example.com" |> signed bob 1.0
    NostrService.mayNotify repost |> should equal true
    List.contains Kind.GenericRepost NostrService.notificationKinds |> should equal true
    toldAlice repost |> should equal (told "reposted" (Some (EventId.toHex article.Id)) (Event.addressOf article))
    // Not its own, nor someone else's article
    NostrService.notificationOf [] alice.Key (Repost.create article "" |> signed alice 1.0) |> should equal None
    toldAlice (Repost.create (Markdown.withReferenceTags (Event.createNote "hi") |> signed carol 2.0) "" |> signed bob 1.0) |> should equal None

[<Fact>]
let ``A note that quotes the account's article by its naddr is a quote of it, named by its address`` () =
    let article = article alice
    toldAlice (quoting ("worth reading\n\n" + naddrOf article)) |> should equal (told "quoted" None (Event.addressOf article))

[<Fact>]
let ``A note that quotes someone else's article by its naddr, and names the account, is a mention`` () =
    let carols = article carol
    let text = $"for nostr:{Shareable.encodeNpub alice.Key}\n\n{naddrOf carols}"
    toldAlice (quoting text) |> should equal (told "mentioned" None None)

[<Fact>]
let ``A note that quotes the account's note by its nevent is still a quote of it, by its id`` () =
    let note = noteEvent alice 5.0 "a note"
    let text = "nostr:" + Shareable.encodeNevent (note.Id, [], Some alice.Key, Some Kind.Text)
    toldAlice (quoting text) |> should equal (told "quoted" (Some (EventId.toHex note.Id)) None)
