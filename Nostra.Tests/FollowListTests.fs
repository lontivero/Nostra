module FollowListTests

open Xunit
open FsUnit.Xunit
open Nostra

let private newAuthor () = SecretKey.getPubKey (SecretKey.createNewRandom ())

let private hexes (follows: FollowList.Follow list) = follows |> List.map (_.Author >> AuthorId.toHex)

type ``Follow lists (NIP-02)``() =

    [<Fact>]
    let ``Reads who a list follows, with their relays and petnames, in order`` () =
        let alice, bob = newAuthor (), newAuthor ()
        let tags = [
            Tag ("p", [ AuthorId.toHex alice; "wss://alice.example.com"; "alice" ])
            Tag ("t", [ "nostr" ])
            Tag ("p", [ AuthorId.toHex bob ]) ]

        let follows = FollowList.follows tags

        hexes follows |> should equal [ AuthorId.toHex alice; AuthorId.toHex bob ]
        follows[0].Relay |> should equal (Some "wss://alice.example.com")
        follows[0].Petname |> should equal (Some "alice")
        follows[1].Relay |> should equal None
        follows[1].Petname |> should equal None

    [<Fact>]
    let ``Leaves out invalid keys, empty fields and an author named twice`` () =
        let alice = newAuthor ()
        let tags = [
            Tag ("p", [ "not a key" ])
            Tag ("p", [ String.replicate 64 ":" ])
            Tag ("p", [ (AuthorId.toHex alice).ToUpperInvariant(); ""; " " ])
            Tag ("p", [ AuthorId.toHex alice; "wss://later.example.com" ]) ]

        let follows = FollowList.follows tags

        hexes follows |> should equal [ AuthorId.toHex alice ]
        follows[0].Relay |> should equal None
        follows[0].Petname |> should equal None

    [<Fact>]
    let ``Following adds a p tag last, with the relay, and keeps the other tags`` () =
        let alice, bob = newAuthor (), newAuthor ()
        let tags = [ Tag ("p", [ AuthorId.toHex alice; ""; "alice" ]); Tag ("t", [ "nostr" ]) ]

        FollowList.follow bob (Some "wss://bob.example.com") tags
        |> should equal (tags @ [ Tag ("p", [ AuthorId.toHex bob; "wss://bob.example.com" ]) ])
        FollowList.follow bob None tags
        |> should equal (tags @ [ Tag ("p", [ AuthorId.toHex bob ]) ])

    [<Fact>]
    let ``Following an author followed already changes nothing`` () =
        let alice = newAuthor ()
        let tags = [ Tag ("p", [ AuthorId.toHex alice; "wss://alice.example.com"; "alice" ]) ]

        FollowList.follow alice (Some "wss://other.example.com") tags |> should equal tags
        FollowList.isFollowing alice tags |> should be True

    [<Fact>]
    let ``Unfollowing removes the author's p tags only`` () =
        let alice, bob = newAuthor (), newAuthor ()
        let tags = [
            Tag ("p", [ AuthorId.toHex alice ])
            Tag ("t", [ "nostr" ])
            Tag ("p", [ AuthorId.toHex bob; "wss://bob.example.com"; "bob" ])
            Tag ("p", [ (AuthorId.toHex alice).ToUpperInvariant() ]) ]

        let tags = FollowList.unfollow alice tags

        tags |> should equal [ Tag ("t", [ "nostr" ]); Tag ("p", [ AuthorId.toHex bob; "wss://bob.example.com"; "bob" ]) ]
        FollowList.isFollowing alice tags |> should be False
