module Bech32Tests

open System.Text
open System.Security.Cryptography
open Nostra
open Xunit
open Xunit.Abstractions
open FsUnit.Xunit

type ``Nip19 Bech32-Shareable entities``(output:ITestOutputHelper) =

    let encodeDecode entity =
        entity
        |> Shareable.encode
        |> Shareable.decode
        |> Option.get

    [<Fact>]
    let ``Encode/Decode nsec`` () =
        let secKey = SecretKey.createNewRandom()
        NSec secKey
        |> encodeDecode
        |> function
        | NSec decodedSecKey ->
            should equal decodedSecKey secKey
        | _ -> failwith "The entity is not a nsec"

    [<Fact>]
    let ``Secret key in hex`` () =
        // The example of NIP-19
        let secret = Shareable.decodeNsec "nsec1vl029mgpspedva04g90vltkh6fvh240zqtv9k0t9af8935ke9laqsnlfe5" |> Option.get
        let hex = SecretKey.toHex secret
        hex |> should equal "67dea2ed018072d675f5415ecfaed7d2597555e202d85b3d65ea4e58d2d92ffa"
        SecretKey.fromHex hex |> Option.map Shareable.encodeNsec
        |> should equal (Some "nsec1vl029mgpspedva04g90vltkh6fvh240zqtv9k0t9af8935ke9laqsnlfe5")

    [<Fact>]
    let ``Encode/Decode npub`` () =
        let secKey = SecretKey.createNewRandom()
        let author = SecretKey.getPubKey secKey
        NPub author
        |> encodeDecode
        |> function
        | NPub decodedPubKey ->
            should equal (AuthorId.toBytes decodedPubKey) (AuthorId.toBytes author)
        | _ -> failwith "The entity is not a npub"

    [<Fact>]
    let ``Encode/Decode note`` () =
        let eventId = "hello" |> Encoding.UTF8.GetBytes |> SHA256.HashData |> EventId
        Note eventId
        |> encodeDecode
        |> function
        | Note decodedEventId ->
            should equal decodedEventId eventId
        | _ -> failwith "The entity is not a note"

    [<Fact>]
    let ``Encode/Decode nprofile`` () =
        let nprofile =
            let author = AuthorId.parse "3bf0c63fcb93463407af97a5e5ee64fa883d107ef9e558472c4eb9aaaefa459d" |> Result.requiresOk
            NProfile(author, [
                    "wss://r.x.com"
                    "wss://djbas.sadkb.com"
                ])

        let encodedNprofile = Shareable.encode nprofile
        should equal "nprofile1qqsrhuxx8l9ex335q7he0f09aej04zpazpl0ne2cgukyawd24mayt8gpp4mhxue69uhhytnc9e3k7mgpz4mhxue69uhkg6nzv9ejuumpv34kytnrdaksjlyr9p" encodedNprofile

        let reconcodedNprofile =
            encodedNprofile
            |> Shareable.decode
            |> Option.get |> Shareable.encode
        should equal "nprofile1qqsrhuxx8l9ex335q7he0f09aej04zpazpl0ne2cgukyawd24mayt8gpp4mhxue69uhhytnc9e3k7mgpz4mhxue69uhkg6nzv9ejuumpv34kytnrdaksjlyr9p" reconcodedNprofile

    [<Fact>]
    let ``Encode/Decode nevent`` () =
       // should equal "nevent1qqsq3gvnfyk8lvn6k8v47fvyv8j2ph78754ue40qyf6xev5yrrh5jpgppamhxue69uhkummnw3ezumt0d5pzp75cf0tahv5z7plpdeaws7ex52nmnwgtwfr2g3m37r844evqrr6jqvzqqqqqqycnq9s3" encodedNevent
        NEvent(
            EventId (Utils.fromHex "08a193492c7fb27ab1d95f258461e4a0dfc7f52bccd5e022746cb28418ef4905"),
            ["wss://nostr.mom"],
            Some (AuthorId.parse "fa984bd7dbb282f07e16e7ae87b26a2a7b9b90b7246a44771f0cf5ae58018f52" |> Result.requiresOk),
            Some Kind.Text
            )
        |> encodeDecode
        |> function
            | NEvent(EventId eventId, ["wss://nostr.mom"], Some ecxOnlyPubKeyOption, Some Kind.Text) ->
                should equal (Utils.fromHex "08a193492c7fb27ab1d95f258461e4a0dfc7f52bccd5e022746cb28418ef4905") eventId
            | _ -> failwith "error"

    [<Fact>]
    let ``Encode/Decode naddr`` () =
        let author = AuthorId.parse "3bf0c63fcb93463407af97a5e5ee64fa883d107ef9e558472c4eb9aaaefa459d" |> Result.requiresOk
        let naddr = Shareable.encodeNaddr (enum<Kind> 30023, author, "my-article", ["wss://relay.example.com"])

        naddr.StartsWith "naddr1" |> should equal true
        match Shareable.decodeNaddr naddr with
        | Some (kind, decodedAuthor, identifier, relays) ->
            int kind |> should equal 30023
            AuthorId.toHex decodedAuthor |> should equal (AuthorId.toHex author)
            identifier |> should equal "my-article"
            relays |> should equal ["wss://relay.example.com"]
        | None -> failwith "The naddr does not decode"

    [<Fact>]
    let ``A replaceable event's naddr has an empty identifier`` () =
        let author = SecretKey.createNewRandom () |> SecretKey.getPubKey
        let naddr = Shareable.encodeNaddr (Kind.Contacts, author, "", [])

        match Shareable.decodeNaddr naddr with
        | Some (kind, _, identifier, relays) ->
            kind |> should equal Kind.Contacts
            identifier |> should equal ""
            relays |> should be Empty
        | None -> failwith "The naddr does not decode"

    [<Theory>]
    [<InlineData("")>]
    [<InlineData("npub")>]
    [<InlineData("npub1")>]
    [<InlineData("npub1ñandú")>]
    [<InlineData("naddr1qqqqqqqq")>]
    [<InlineData("note1abc")>]
    let ``Malformed text decodes to nothing`` (text: string) =
        Shareable.decode text |> should equal None

    [<Fact>]
    let ``An naddr in a note's content becomes an "a" tag`` () =
        let author = AuthorId.parse "3bf0c63fcb93463407af97a5e5ee64fa883d107ef9e558472c4eb9aaaefa459d" |> Result.requiresOk
        let naddr = Shareable.encodeNaddr (enum<Kind> 30023, author, "my-article", ["wss://relay.example.com"])

        Content.extractReferences $"Read nostr:{naddr} now"
        |> should equal [ Tag ("a", ["30023:3bf0c63fcb93463407af97a5e5ee64fa883d107ef9e558472c4eb9aaaefa459d:my-article"; "wss://relay.example.com"]) ]
