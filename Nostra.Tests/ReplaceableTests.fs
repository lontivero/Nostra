module ReplaceableTests

open System
open Xunit
open FsUnit.Xunit
open Nostra
open Nostra.Client.Request

let private secret = SecretKey.createNewRandom ()
let private author = SecretKey.getPubKey secret

let private signedAt (createdAt: DateTime) (kind: Kind) (tags: Tag list) (content: string) =
    { Event.create kind tags content with CreatedAt = createdAt } |> Event.sign secret

let private noon = DateTime(2026, 12, 29, 12, 0, 0, DateTimeKind.Utc)

type ``Replaceable and addressable events (NIP-01)``() =

    [<Fact>]
    let ``Kinds are replaceable, addressable or ephemeral by their number`` () =
        [ Kind.Metadata; Kind.Contacts; Kind.MuteList; Kind.RelayList; enum<Kind> 19_999 ] |> List.forall Kind.isReplaceable |> should equal true
        [ Kind.Text; Kind.Repost; enum<Kind> 20_000; Kind.Article ] |> List.exists Kind.isReplaceable |> should equal false
        [ Kind.Article; enum<Kind> 30_000; enum<Kind> 39_999 ] |> List.forall Kind.isAddressable |> should equal true
        [ Kind.RelayList; enum<Kind> 29_999; enum<Kind> 40_000 ] |> List.exists Kind.isAddressable |> should equal false
        [ Kind.ClientAuthentication; enum<Kind> 20_000 ] |> List.forall Kind.isEphemeral |> should equal true

    [<Fact>]
    let ``The later version replaces the earlier, and of one second, the lower id`` () =
        let earlier = signedAt noon Kind.Contacts [] ""
        let later = signedAt (noon.AddSeconds 1.0) Kind.Contacts [] ""
        Event.replaces later earlier |> should equal true
        Event.replaces earlier later |> should equal false
        let first = signedAt noon Kind.Contacts [] "a"
        let second = signedAt noon Kind.Contacts [] "b"
        let lower, higher = if EventId.toHex first.Id < EventId.toHex second.Id then first, second else second, first
        Event.replaces lower higher |> should equal true
        Event.replaces higher lower |> should equal false
        Event.replaces lower lower |> should equal false

    [<Fact>]
    let ``A new version is dated in whole seconds, after the one it replaces`` () =
        let now = noon.AddMilliseconds 700.0
        Event.replacementTime now None |> should equal noon
        Event.replacementTime now (Some (noon.AddMinutes -1.0)) |> should equal noon
        Event.replacementTime now (Some noon) |> should equal (noon.AddSeconds 1.0)
        // Dated ahead by another client's clock
        Event.replacementTime now (Some (noon.AddSeconds 5.0)) |> should equal (noon.AddSeconds 6.0)

    [<Fact>]
    let ``An address names every version of an event, by its "d" tag when addressable`` () =
        let article = signedAt noon Kind.Article [ Tag ("d", [ "my-article" ]) ] "# Title"
        Event.hasAddress Kind.Article author "my-article" article |> should equal true
        Event.hasAddress Kind.Article author "another" article |> should equal false
        Event.hasAddress Kind.Article (SecretKey.getPubKey (SecretKey.createNewRandom ())) "my-article" article |> should equal false
        let follows = signedAt noon Kind.Contacts [] ""
        Event.hasAddress Kind.Contacts author "" follows |> should equal true
        Event.hasAddress Kind.RelayList author "" follows |> should equal false

    [<Fact>]
    let ``An address's filter asks for its kind and author, and its "d" tag when addressable`` () =
        let article = Filter.all |> Filter.address Kind.Article author "my-article"
        article.Kinds |> should equal [ Kind.Article ]
        article.Authors |> List.map AuthorId.toHex |> should equal [ AuthorId.toHex author ]
        article.Tags |> should equal [ Tag ("d", [ "my-article" ]) ]
        (Filter.all |> Filter.address Kind.Contacts author "").Tags |> should equal ([]: Tag list)

type ``The code other apps know an event by (NIP-19)``() =

    let relays = [ "wss://relay.example.com" ]

    [<Fact>]
    let ``A profile is its npub, a replaceable or addressable event its naddr`` () =
        let id = (signedAt noon Kind.Text [] "").Id
        Shareable.codeFor id Kind.Metadata (Some author) (fun () -> "") relays |> should equal (Shareable.encodeNpub author)
        Shareable.codeFor id Kind.Contacts (Some author) (fun () -> failwith "not asked") relays
        |> Shareable.decodeNaddr |> Option.map (fun (kind, _, identifier, named) -> kind, identifier, named)
        |> should equal (Some (Kind.Contacts, "", relays))
        let article = signedAt noon Kind.Article [ Tag ("d", [ "my-article" ]) ] "# Title"
        Shareable.codeOf article relays
        |> Shareable.decodeNaddr |> Option.map (fun (kind, named, identifier, _) -> kind, AuthorId.toHex named, identifier)
        |> should equal (Some (Kind.Article, AuthorId.toHex author, "my-article"))

    [<Fact>]
    let ``Another event is its nevent, with its author when given`` () =
        let note = signedAt noon Kind.Text [] "hello"
        Shareable.codeOf note relays
        |> Shareable.decodeNevent |> Option.map (fun (id, named, by, kind) -> EventId.toHex id, named, by |> Option.map AuthorId.toHex, kind)
        |> should equal (Some (EventId.toHex note.Id, relays, Some (AuthorId.toHex author), Some Kind.Text))
        // A profile or a list without its author can only be named by its id
        Shareable.codeFor note.Id Kind.Contacts None (fun () -> "") []
        |> Shareable.decodeNevent |> Option.map (fun (_, _, by, kind) -> by |> Option.map AuthorId.toHex, kind)
        |> should equal (Some ((None: string option), Some Kind.Contacts))
