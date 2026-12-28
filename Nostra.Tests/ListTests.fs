module ListTests

open System
open Nostra
open Thoth.Json.Net
open Xunit
open FsUnit.Xunit

let private tags: Tag list = [
    Tag ("p", [ "07caba282f76441955b695551c3c5c742e5b9202a3784780f8086fdcdc1da3a9" ])
    Tag ("word", [ "gm" ])
    Tag ("t", [ "nsfw" ]) ]

let private readable (result: Result<Tag list, string>) =
    match result with
    | Ok tags -> tags
    | Error error -> failwith error

type ``Private items of a list (NIP-51)``() =

    [<Fact>]
    let ``Encrypted for the author, they read back as the same tags`` () =
        let secret = SecretKey.createNewRandom ()
        let content = PrivateItems.encrypt secret tags
        content |> should not' (equal "")
        PrivateItems.decrypt secret content |> readable |> should equal tags

    [<Fact>]
    let ``They are encrypted with NIP-44, by the author's key and their own public key`` () =
        let secret = SecretKey.createNewRandom ()
        let content = PrivateItems.encrypt secret tags
        let json = EncryptedPayload.decryptFrom secret (SecretKey.getPubKey secret) content
        Decode.fromString Tag.Decode.tagList json |> readable |> should equal tags

    [<Fact>]
    let ``No private items is an empty content, and an empty content holds none`` () =
        let secret = SecretKey.createNewRandom ()
        PrivateItems.encrypt secret [] |> should equal ""
        PrivateItems.decrypt secret "" |> readable |> should be Empty

    [<Fact>]
    let ``Items older clients encrypted with NIP-04 are read too`` () =
        let secret = SecretKey.createNewRandom ()
        let author = SecretKey.getPubKey secret
        let json = Tag.Encode.tagList tags |> Encode.toString 0
        let iv, cipherText = Encryption.encrypt (Event.sharedKey author secret) json
        let content = $"{Convert.ToBase64String cipherText}?iv={Convert.ToBase64String iv}"
        PrivateItems.decrypt secret content |> readable |> should equal tags

    [<Fact>]
    let ``Someone else's key does not read them`` () =
        let content = PrivateItems.encrypt (SecretKey.createNewRandom ()) tags
        PrivateItems.decrypt (SecretKey.createNewRandom ()) content |> Result.isError |> should equal true

    [<Fact>]
    let ``A content that is not encrypted is not read`` () =
        let secret = SecretKey.createNewRandom ()
        PrivateItems.decrypt secret "[[\"p\",\"abc\"]]" |> Result.isError |> should equal true
        PrivateItems.decrypt secret "not encrypted?iv=at all" |> Result.isError |> should equal true

type ``Mute lists and bookmarks (NIP-51)``() =

    [<Fact>]
    let ``A mute list's items are its authors, hashtags, words and threads, lowercase`` () =
        let key = "07CABA282F76441955B695551C3C5C742E5B9202A3784780F8086FDCDC1DA3A9"
        let thread = "a92a316b75e44cfdc19986c634049158d4206fcc0b7b9c7ccbcdabe28beebcd0"
        MuteList.itemsOf [
            Tag ("p", [ key ])
            Tag ("t", [ "#Bitcoin" ])
            Tag ("word", [ " GM " ])
            Tag ("e", [ thread ])
            // Not items: a key that is not one, an empty word, another kind of tag, a copy
            Tag ("p", [ "abc" ])
            Tag ("word", [ " " ])
            Tag ("relay", [ "wss://relay.example.com" ])
            Tag ("t", [ "bitcoin" ]) ]
        |> should equal [
            MuteList.Author (key.ToLowerInvariant())
            MuteList.Hashtag "bitcoin"
            MuteList.Word "gm"
            MuteList.Thread thread ]

    [<Fact>]
    let ``An item's tag names it`` () =
        let item = MuteList.Hashtag "nostr"
        MuteList.tagOf item |> should equal (Tag ("t", [ "nostr" ]))
        MuteList.names item (Tag ("t", [ "Nostr" ])) |> should equal true
        MuteList.names item (Tag ("word", [ "nostr" ])) |> should equal false

    [<Fact>]
    let ``Bookmarks are the notes their "e" tags name and the articles their "a" tags name, in their order`` () =
        let first = EventId.parse "a92a316b75e44cfdc19986c634049158d4206fcc0b7b9c7ccbcdabe28beebcd0" |> Result.toOption |> Option.get
        let second = EventId.parse "567b41fc9060c758c4216fe5f8d3df7c57daad7ae757fa4606f0c39d4dd220ef" |> Result.toOption |> Option.get
        let key = "26dc95542e18b8b7aec2f14610f55c335abebec76f3db9e58c254661d0593a0c"
        let saved = [
            BookmarkList.tagOf (BookmarkList.note first)
            Tag ("a", [ $"30023:{key}:article"; "wss://relay.example.com" ])
            // Not an article: a list of people
            Tag ("a", [ $"30000:{key}:friends" ])
            BookmarkList.tagOf (BookmarkList.note second)
            BookmarkList.tagOf (BookmarkList.note first) ]
        BookmarkList.itemsOf saved |> should equal [
            BookmarkList.Item.Note (EventId.toHex first)
            BookmarkList.Item.Article $"30023:{key}:article"
            BookmarkList.Item.Note (EventId.toHex second) ]
        BookmarkList.notesOf saved |> List.map EventId.toHex |> should equal [ EventId.toHex first; EventId.toHex second ]
        BookmarkList.names (BookmarkList.note second) (Tag ("e", [ (EventId.toHex second).ToUpperInvariant() ])) |> should equal true
        BookmarkList.names (BookmarkList.Item.Article $"30023:{key}:article") (Tag ("a", [ $"30023:{key.ToUpperInvariant()}:article" ])) |> should equal true

    [<Fact>]
    let ``An article is saved by its address, in all its versions`` () =
        let author = SecretKey.getPubKey (SecretKey.createNewRandom ())
        let item = BookmarkList.article author "on-relays"
        BookmarkList.tagOf item |> should equal (Tag ("a", [ $"30023:{AuthorId.toHex author}:on-relays" ]))
        Event.parseAddress $"30023:{AuthorId.toHex author}:on-relays"
        |> Option.map (fun (kind, key, identifier) -> kind, AuthorId.toHex key, identifier)
        |> should equal (Some (Kind.Article, AuthorId.toHex author, "on-relays"))
        Event.parseAddress "30023:not-a-key:x" |> should equal None
