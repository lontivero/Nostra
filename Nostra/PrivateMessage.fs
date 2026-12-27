namespace Nostra

open System

/// Private messages (NIP-17): chat messages (kind 14) that only the members of their room can
/// read, sealed and gift wrapped (NIP-59) for each member, the sender included, and published on
/// the relays each member receives them on (kind 10050). A room is the set of a message's author
/// and the receivers it names: a message to another set of people is in another room.
[<RequireQualifiedAccess>]
module PrivateMessage =

    /// A chat message of `sender`'s to `receivers`, dated `createdAt`, its real date, which only
    /// the members see. `replyTo`: the message it answers. `subject`: a new subject for the room.
    let create (sender: AuthorId) (receivers: AuthorId list) (createdAt: DateTime) (replyTo: EventId option) (subject: string option) (content: string) : Rumor =
        let tags = [
            for receiver in receivers |> List.distinctBy AuthorId.toHex do
                Tag.authorTag receiver
            match replyTo with
            | Some parent -> Tag ("e", [ EventId.toHex parent ])
            | None -> ()
            match subject |> Option.map _.Trim() with
            | Some subject when subject <> "" -> Tag ("subject", [ subject ])
            | _ -> ()
        ]
        Rumor.create sender { CreatedAt = createdAt; Kind = Kind.ChatMessage; Tags = tags; Content = content }

    /// The receivers a message names ("p" tags), each once
    let receivers (rumor: Rumor) =
        rumor.Tags
        |> List.choose (function
            | Tag ("p", key :: _) -> AuthorId.parse key |> Result.toOption
            | _ -> None)
        |> List.distinctBy AuthorId.toHex

    /// The members of a message's room: its author and its receivers, each once, in the order of
    /// their keys
    let members (rumor: Rumor) =
        rumor.PubKey :: receivers rumor
        |> List.distinctBy AuthorId.toHex
        |> List.sortBy AuthorId.toHex

    /// What names a room: its members' keys, in order
    let roomKey (members: AuthorId list) =
        members |> List.map AuthorId.toHex |> List.distinct |> List.sort |> String.concat ","

    /// The message a message answers ("e" tag)
    let replyTo (rumor: Rumor) =
        rumor.Tags |> List.tryPick (function
            | Tag ("e", parent :: _) -> EventId.parse parent |> Result.toOption
            | _ -> None)

    /// The subject it gives the room ("subject" tag): the newest one is the room's
    let subject (rumor: Rumor) =
        rumor.Tags |> List.tryPick (function
            | Tag ("subject", subject :: _) when not (String.IsNullOrWhiteSpace subject) -> Some (subject.Trim())
            | _ -> None)

    /// A message of `secret`'s owner gift wrapped for each member of its room, the sender
    /// included: their other clients get what they sent
    let wrapForMembers (secret: SecretKey) (now: DateTime) (rumor: Rumor) : (AuthorId * Event) list =
        members rumor |> List.map (fun recipient -> recipient, GiftWrap.create secret recipient now rumor)

    /// The relays a user receives private messages on (kind 10050): its "relay" tags. Others send
    /// them gift wraps there and nowhere else; a user without the list cannot receive any. It is
    /// replaceable: a change adds or removes "relay" tags and keeps the other tags as they were.
    module Relays =

        // Relays are compared by their address without its trailing slash, its scheme and host lowercase
        let private keyOf (url: string) = RelayInformation.normalizeUrl url

        let private isRelayUrl (url: string) =
            match Uri.TryCreate(url.Trim(), UriKind.Absolute) with
            | true, uri -> (uri.Scheme = "wss" || uri.Scheme = "ws") && uri.Host <> ""
            | _ -> false

        let private names (url: string) (tag: Tag) =
            match tag with
            | Tag ("relay", listed :: _) -> keyOf listed = keyOf url
            | _ -> false

        /// The relays the tags name, in their order, each once, as they write them
        let relays (tags: Tag list) =
            tags
            |> List.choose (function
                | Tag ("relay", url :: _) when isRelayUrl url -> Some (url.Trim())
                | _ -> None)
            |> List.distinctBy keyOf

        let contains (url: string) (tags: Tag list) = tags |> List.exists (names url)

        /// The tags with the relay last, when they do not list it already
        let withRelay (url: string) (tags: Tag list) =
            if contains url tags then tags else tags @ [ Tag ("relay", [ url ]) ]

        /// The tags without the relay
        let without (url: string) (tags: Tag list) =
            tags |> List.filter (names url >> not)

        /// The list of these relays, to sign
        let createEvent (relays: string list) =
            Event.create Kind.DirectMessageRelays (relays |> List.map (fun url -> Tag ("relay", [ url ]))) ""
