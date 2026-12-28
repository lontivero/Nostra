module CommentTests

open Xunit
open FsUnit.Xunit
open Nostra

let private author = SecretKey.createNewRandom ()
let private commenter = SecretKey.createNewRandom ()

let private hex (secret: SecretKey) = AuthorId.toHex (SecretKey.getPubKey secret)

let private article () =
    Event.create Kind.Article [ Tag ("d", [ "do-not-power-it-down" ]); Tag ("title", [ "Do not power it down" ]) ] "Text."
    |> Event.sign author

let private addressOfArticle = $"30023:{hex author}:do-not-power-it-down"

type ``An event's address (NIP-01)``() =

    [<Fact>]
    let ``An addressable event is named by its kind, author and "d" tag`` () =
        Event.addressOf (article ()) |> should equal (Some addressOfArticle)

    [<Fact>]
    let ``A replaceable event has an empty "d"`` () =
        Event.create Kind.Contacts [] "" |> Event.sign author |> Event.addressOf |> should equal (Some $"3:{hex author}:")

    [<Fact>]
    let ``Other events have no address`` () =
        Event.createNote "hello" |> Event.sign author |> Event.addressOf |> should equal None

type ``Comments (NIP-22)``() =

    // As NIP-22's comment on a blog post
    [<Fact>]
    let ``A comment on an article names it by its address, and the version by its id`` () =
        let commented = article ()
        let comment = Event.createComment commented "wss://relay.example.com" "Great blog post!"
        comment.Kind |> should equal Kind.Comment
        comment.Content |> should equal "Great blog post!"
        comment.Tags |> should equal [
            Tag ("A", [ addressOfArticle; "wss://relay.example.com" ])
            Tag ("K", [ "30023" ])
            Tag ("P", [ hex author ])
            Tag ("a", [ addressOfArticle; "wss://relay.example.com" ])
            Tag ("e", [ EventId.toHex commented.Id; "wss://relay.example.com"; hex author ])
            Tag ("k", [ "30023" ])
            Tag ("p", [ hex author ]) ]

    // As NIP-22's reply to a comment
    [<Fact>]
    let ``A comment on a comment keeps its root and names the comment as its parent`` () =
        let first = Event.createComment (article ()) "wss://relay.example.com" "Great blog post!" |> Event.sign commenter
        let reply = Event.createComment first "wss://other.example.com" "Thanks!"
        reply.Tags |> should equal [
            Tag ("A", [ addressOfArticle; "wss://relay.example.com" ])
            Tag ("K", [ "30023" ])
            Tag ("P", [ hex author ])
            Tag ("e", [ EventId.toHex first.Id; "wss://other.example.com"; hex commenter ])
            Tag ("k", [ "1111" ])
            Tag ("p", [ hex commenter ]) ]

    // As NIP-22's comment on a file
    [<Fact>]
    let ``An event without an address is named by its id`` () =
        let highlight = Event.create Kind.Highlight [] "A highlighted line." |> Event.sign author
        let comment = Event.createComment highlight "" "Indeed."
        comment.Tags |> should equal [
            Tag ("E", [ EventId.toHex highlight.Id; ""; hex author ])
            Tag ("K", [ "9802" ])
            Tag ("P", [ hex author ])
            Tag ("e", [ EventId.toHex highlight.Id; ""; hex author ])
            Tag ("k", [ "9802" ])
            Tag ("p", [ hex author ]) ]

type ``Reactions to an event with an address (NIP-25)``() =

    [<Fact>]
    let ``A reaction to an article names its address too`` () =
        let liked = article ()
        let reaction = Event.createReaction liked "wss://relay.example.com" "+" |> Event.sign commenter
        reaction.Tags |> should equal [
            Tag ("e", [ EventId.toHex liked.Id; "wss://relay.example.com"; hex author ])
            Tag ("a", [ addressOfArticle; "wss://relay.example.com"; hex author ])
            Tag ("p", [ hex author ])
            Tag ("k", [ "30023" ]) ]
        // Clients read the last "e" tag as the event reacted to
        Tag.findEvents reaction.Tags |> List.last |> should equal liked.Id
