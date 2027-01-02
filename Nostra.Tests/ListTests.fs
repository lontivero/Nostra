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

type ``Interest sets (NIP-51, kind 30015)``() =

    let signed (secret: SecretKey) (tags: Tag list) = Event.create Kind.InterestSet tags "" |> Event.sign secret

    [<Fact>]
    let ``A set made here reads back with its "d", its title and its hashtags`` () =
        let secret = SecretKey.createNewRandom ()
        let set = signed secret (InterestSet.create "bitcoin" "Bitcoin" [ "bitcoin"; "lightning" ]) |> InterestSet.ofEvent
        set |> should equal (Some ({ Identifier = "bitcoin"; Title = "Bitcoin"; Hashtags = [ "bitcoin"; "lightning" ] }: InterestSet.InterestSet))

    [<Fact>]
    let ``Its hashtags are read lowercase, without their "#", each once`` () =
        let secret = SecretKey.createNewRandom ()
        let tags = [ Tag ("d", [ "n" ]); Tag ("t", [ "#NixOS" ]); Tag ("t", [ "nixos" ]); Tag ("t", [ " " ]); Tag ("t", [ "Nostr" ]) ]
        (signed secret tags |> InterestSet.ofEvent).Value.Hashtags |> should equal [ "nixos"; "nostr" ]

    [<Fact>]
    let ``Without a title it is named by its "name", or else by its "d"`` () =
        let secret = SecretKey.createNewRandom ()
        (signed secret [ Tag ("d", [ "n" ]); Tag ("name", [ "Old" ]) ] |> InterestSet.ofEvent).Value.Title |> should equal "Old"
        (signed secret [ Tag ("d", [ "n" ]) ] |> InterestSet.ofEvent).Value.Title |> should equal "n"

    [<Fact>]
    let ``An event of another kind, or without a "d", is no set`` () =
        let secret = SecretKey.createNewRandom ()
        Event.create Kind.Bookmarks [ Tag ("d", [ "n" ]) ] "" |> Event.sign secret |> InterestSet.ofEvent |> should equal None
        signed secret [ Tag ("t", [ "nostr" ]) ] |> InterestSet.ofEvent |> should equal None

    [<Fact>]
    let ``New hashtags replace its own, and its other tags stay as published`` () =
        let tags = [ Tag ("d", [ "n" ]); Tag ("t", [ "nostr" ]); Tag ("image", [ "https://example.com/a.png" ]) ]
        InterestSet.withHashtags [ "nixos"; "nostr" ] tags
        |> should equal [ Tag ("d", [ "n" ]); Tag ("image", [ "https://example.com/a.png" ]); Tag ("t", [ "nixos" ]); Tag ("t", [ "nostr" ]) ]

    [<Fact>]
    let ``A text's hashtags are its words, with or without "#", each once`` () =
        InterestSet.hashtagsIn "#NixOS, nostr  #bitcoin #nostr" |> should equal [ "nixos"; "nostr"; "bitcoin" ]
        InterestSet.hashtag "two words" |> should equal None

    [<Fact>]
    let ``A new set's "d" comes from its title, and is none of those taken`` () =
        InterestSet.identifierFor "Bitcoin & Lightning" [] |> should equal "bitcoin-lightning"
        InterestSet.identifierFor "Bitcoin" [ "bitcoin"; "bitcoin-2" ] |> should equal "bitcoin-3"
        InterestSet.identifierFor "!!!" [] |> should equal "tags"

    [<Fact>]
    let ``A deletion by address deletes its author's sets, not another's`` () =
        let secret = SecretKey.createNewRandom ()
        let author = SecretKey.getPubKey secret
        let other = SecretKey.getPubKey (SecretKey.createNewRandom ())
        let version = signed secret (InterestSet.create "bitcoin" "Bitcoin" [ "bitcoin" ])
        let request =
            Event.createAddressDeletionRequest [ InterestSet.address author "bitcoin"; InterestSet.address other "nostr" ] [ version.Id ] ""
            |> Event.sign secret
        request.Kind |> should equal Kind.Delete
        request.Tags |> should contain (Tag ("a", [ InterestSet.address author "bitcoin" ]))
        request.Tags |> List.filter (function Tag ("k", _) -> true | _ -> false) |> should equal [ Tag ("k", [ "30015" ]) ]
        InterestSet.deletedBy request |> should equal [ "bitcoin" ]
        Tag.findEvents request.Tags |> List.map EventId.toHex |> should equal [ EventId.toHex version.Id ]
