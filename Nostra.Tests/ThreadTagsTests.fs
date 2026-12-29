module ThreadTagsTests

open Xunit
open FsUnit.Xunit
open Nostra

// Event ids, and an author's key where a tag has one
let private hex (n: int) = String.replicate 32 (sprintf "%02x" n)
let private author = String.replicate 64 "a"
let private e (n: int) (rest: string list) = Tag ("e", hex n :: rest)

let private parentOf tags = ThreadTags.parent tags |> Option.map EventId.toHex
let private rootOf tags = ThreadTags.root tags |> Option.map EventId.toHex
let private referencesOf tags = ThreadTags.references tags |> List.map EventId.toHex

type ``A note's thread (NIP-10)``() =

    [<Fact>]
    let ``Marked tags name the root and the note answered``() =
        let tags = [ e 1 [ "wss://relay.example.com"; "root"; author ]; e 2 [ ""; "reply"; author ]; Tag ("p", [ author ]) ]
        parentOf tags |> should equal (Some (hex 2))
        rootOf tags |> should equal (Some (hex 1))

    [<Fact>]
    let ``A reply to the root has the root tag alone``() =
        let tags = [ e 1 [ "wss://relay.example.com"; "root"; author ] ]
        parentOf tags |> should equal (Some (hex 1))
        rootOf tags |> should equal (Some (hex 1))

    [<Fact>]
    let ``A mention is neither the root nor the note answered``() =
        let tags = [ e 1 [ ""; "root" ]; e 2 [ ""; "reply" ]; e 3 [ ""; "mention" ] ]
        parentOf tags |> should equal (Some (hex 2))
        rootOf tags |> should equal (Some (hex 1))
        let mentionOnly = [ e 3 [ "wss://relay.example.com"; "mention" ] ]
        parentOf mentionOnly |> should equal None
        rootOf mentionOnly |> should equal None

    [<Fact>]
    let ``Positional tags name the root first and the note answered last``() =
        let tags = [ e 1 [ "wss://relay.example.com" ]; e 3 []; e 2 [] ]
        parentOf tags |> should equal (Some (hex 2))
        rootOf tags |> should equal (Some (hex 1))
        parentOf [ e 1 [] ] |> should equal (Some (hex 1))
        rootOf [ e 1 [] ] |> should equal (Some (hex 1))

    [<Fact>]
    let ``An empty marker is no marker``() =
        let tags = [ e 1 [ "wss://relay.example.com"; "" ]; e 2 [ ""; "" ] ]
        parentOf tags |> should equal (Some (hex 2))
        rootOf tags |> should equal (Some (hex 1))

    [<Fact>]
    let ``A note without "e" tags answers nothing``() =
        let tags = [ Tag ("p", [ author ]); Tag ("t", [ "nostr" ]) ]
        parentOf tags |> should equal None
        rootOf tags |> should equal None
        referencesOf tags |> should be Empty
        ThreadTags.rootTag tags |> should equal None

    [<Fact>]
    let ``A root that is no event id is none, and no other tag is taken for it``() =
        let tags = [ Tag ("e", [ "not an id"; ""; "root" ]); e 2 [ ""; "reply" ] ]
        rootOf tags |> should equal None
        parentOf tags |> should equal (Some (hex 2))

type ``The root tag a reply copies``() =

    [<Fact>]
    let ``A marked root tag is copied as written``() =
        let tag = e 1 [ "wss://relay.example.com"; "root"; author ]
        ThreadTags.rootTag [ e 2 [ ""; "reply" ]; tag ] |> should equal (Some tag)

    [<Fact>]
    let ``A positional root gets its marker, and keeps its relay``() =
        ThreadTags.rootTag [ e 1 [ "wss://relay.example.com" ]; e 2 [] ]
        |> should equal (Some (Tag ("e", [ hex 1; "wss://relay.example.com"; "root" ])))
        ThreadTags.rootTag [ e 1 [] ] |> should equal (Some (Tag ("e", [ hex 1; ""; "root" ])))

    [<Fact>]
    let ``Markers without a root name none``() =
        ThreadTags.rootTag [ e 2 [ ""; "reply" ]; e 3 [ ""; "mention" ] ] |> should equal None

type ``A comment's thread (NIP-22)``() =

    [<Fact>]
    let ``A comment on a note names its root with "E" and its parent with "e"``() =
        let tags =
            [ Tag ("E", [ hex 1; "wss://relay.example.com"; author ]); Tag ("K", [ "1" ]); Tag ("P", [ author ])
              e 2 [ "wss://relay.example.com"; author ]; Tag ("k", [ "1111" ]); Tag ("p", [ author ]) ]
        parentOf tags |> should equal (Some (hex 2))
        rootOf tags |> should equal (Some (hex 1))

    [<Fact>]
    let ``A comment on an article has its parent, and no event for a root``() =
        let address = $"30023:{author}:my-article"
        let tags = [ Tag ("A", [ address ]); Tag ("K", [ "30023" ]); Tag ("a", [ address ]); e 2 [ "wss://relay.example.com"; author ] ]
        parentOf tags |> should equal (Some (hex 2))
        rootOf tags |> should equal None

    [<Fact>]
    let ``The references are the "e" and "E" tags, in their order``() =
        let tags = [ Tag ("E", [ hex 1 ]); e 2 [ ""; author ]; Tag ("e", [ "nope" ]); Tag ("p", [ author ]); e 3 [ ""; "mention" ] ]
        referencesOf tags |> should equal [ hex 1; hex 2; hex 3 ]
