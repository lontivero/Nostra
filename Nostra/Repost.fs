namespace Nostra

open Thoth.Json.Net

/// Reposts (NIP-18): of a text note (kind 6, `Event.createRepost`), or of another event, such as
/// an article (a generic repost, kind 16, `Event.createGenericRepost`). An "e" tag names the event
/// shared, a "p" tag its author, a generic repost's "k" tag its kind and "a" tag its address when
/// it has one. Its content may hold the event, in JSON.
[<RequireQualifiedAccess>]
module Repost =

    /// Whether events of a kind are reposts: of a text note (6) or generic (16)
    let isKind (kind: Kind) = kind = Kind.Repost || kind = Kind.GenericRepost

    /// A repost of an event: of a text note, a kind 6; of any other (an article...), a generic
    /// repost, kind 16, as NIP-18 asks. `relayHint` is a relay where the event can be found, or "".
    let create (event: Event) (relayHint: string) =
        if event.Kind = Kind.Text then Event.createRepost event relayHint
        else Event.createGenericRepost event relayHint

    // The event a repost's content holds, signed or not
    let private contentOf (repost: Event) =
        Decode.fromString Event.Decode.event repost.Content |> Result.toOption

    /// The event a repost shares: the one its first "e" tag names, or else the one its content
    /// holds. Its content may also be empty, or the event's id alone.
    let sharedEvent (repost: Event) : EventId option =
        Tag.findEvents repost.Tags
        |> List.tryHead
        |> Option.orElse (contentOf repost |> Option.map _.Id)

    /// The event a repost holds in its content, when it is the one the repost shares
    /// (`sharedEvent`) and its signature holds: no relay need be asked for it
    let heldEvent (repost: Event) : Event option =
        contentOf repost
        |> Option.filter (fun held ->
            sharedEvent repost |> Option.exists (fun shared -> EventId.toHex shared = EventId.toHex held.Id)
            && Event.verify held)

    /// Whose event a repost shares: the author of the event its content holds, else its last
    /// "p" tag. NIP-18 gives a repost one "p" tag, the author's; a reaction copies the other "p"
    /// tags of the event before it, and a client may do the same with a repost.
    let sharedAuthor (repost: Event) : AuthorId option =
        match contentOf repost with
        | Some held -> Some held.PubKey
        | None ->
            repost.Tags
            |> List.choose (function Tag ("p", key :: _) -> Some key | _ -> None)
            |> List.tryLast
            |> Option.bind (AuthorId.parse >> Result.toOption)

    /// The kind of event a repost shares: a text note for a kind 6, a generic repost's "k" tag
    /// for a kind 16. None when a generic repost does not say, and for an event that is no repost.
    let sharedKind (repost: Event) : Kind option =
        if repost.Kind = Kind.Repost then Some Kind.Text
        elif repost.Kind <> Kind.GenericRepost then None
        else
            repost.Tags
            |> List.tryPick (function
                | Tag ("k", kind :: _) ->
                    match System.Int32.TryParse kind with
                    | true, kind -> Some (enum<Kind> kind)
                    | _ -> None
                | _ -> None)

    /// The address of the event a repost shares, when it has one (an article's): its "a" tag,
    /// written as `Event.address` writes it, so that it matches the event's own
    /// (`Event.addressOf`). A generic repost names an article so; some kind 6 do too, alone.
    let sharedAddress (repost: Event) : string option =
        if not (isKind repost.Kind) then None
        else
            repost.Tags
            |> List.tryPick (function Tag ("a", address :: _) -> Event.parseAddress address | _ -> None)
            |> Option.map (fun (kind, author, identifier) -> Event.address kind author identifier)
