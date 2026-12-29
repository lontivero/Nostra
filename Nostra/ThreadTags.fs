namespace Nostra

/// How a note names the thread it is in, in its tags: NIP-10 for text notes (kind 1), NIP-22 for
/// comments (kind 1111).
/// - A text note names notes with "e" tags, ["e", <id>, <relay>, <marker>, <author>]: "root" the
///   thread's first note, "reply" the note it answers (a reply to the root has the "root" tag
///   alone), "mention" a note it only cites. Before markers, clients wrote positional tags
///   (deprecated, still around): the first "e" tag the root, the last the parent, the others
///   mentions.
/// - A comment names its root with an uppercase tag, "E" for an event ("A" for an address, "I"
///   for something outside Nostr), and its parent with a lowercase one, "e" ("a", "i"), whose
///   value after the relay is the parent's author, where a note's tag has its marker.
[<RequireQualifiedAccess>]
module ThreadTags =

    // Each "e" tag's event id, and what follows it: the relay, the marker, the author
    let private eventTags (tags: Tag list) =
        tags |> List.choose (function Tag ("e", eventId :: rest) -> Some (eventId, rest) | _ -> None)

    // What follows an "e" tag's id: its marker, None without one (or an empty one)
    let private markerOf (rest: string list) =
        rest |> List.tryItem 1 |> Option.filter ((<>) "")

    let private parse (eventId: string) = EventId.parse eventId |> Result.toOption

    /// The "e" tag that names the thread's root, as a reply copies it: the one marked "root", as
    /// written; or, when no "e" tag has a marker (deprecated), the first, with its relay and the
    /// marker "root". None without "e" tags, or when they have markers and none is "root".
    let rootTag (tags: Tag list) : Tag option =
        let refs = eventTags tags
        match refs |> List.tryFind (fun (_, rest) -> markerOf rest = Some "root") with
        | Some (eventId, rest) -> Some (Tag ("e", eventId :: rest))
        | None when refs |> List.forall (snd >> markerOf >> Option.isNone) ->
            refs
            |> List.tryHead
            |> Option.map (fun (eventId, rest) -> Tag ("e", [ eventId; List.tryHead rest |> Option.defaultValue ""; "root" ]))
        | None -> None

    /// The note a note answers, or None when it answers none: the "e" tag marked "reply", or else
    /// the one marked "root" (a reply to the root), or else, without markers, the last "e" tag
    /// that is not a "mention". A comment's one "e" tag is its parent (the parent's author in
    /// place of a marker).
    let parent (tags: Tag list) : EventId option =
        let refs = eventTags tags |> List.map (fun (eventId, rest) -> eventId, markerOf rest)
        let markedWith marker = refs |> List.tryFind (fun (_, refMarker) -> refMarker = Some marker)
        markedWith "reply"
        |> Option.orElse (markedWith "root")
        |> Option.orElse (refs |> List.filter (fun (_, refMarker) -> refMarker <> Some "mention") |> List.tryLast)
        |> Option.bind (fst >> parse)

    /// The thread's root: a comment's "E" tag, else the "e" tag `rootTag` finds. None for a note
    /// that is not a reply, and for a comment whose root is no event ("A", "I").
    let root (tags: Tag list) : EventId option =
        tags
        |> List.tryPick (function Tag ("E", eventId :: _) -> Some eventId | _ -> None)
        |> Option.orElse (rootTag tags |> Option.bind (function Tag (_, eventId :: _) -> Some eventId | _ -> None))
        |> Option.bind parse

    /// Every event the tags name, as the root, the parent or a mention: the "e" tags and a
    /// comment's "E" tag, in their order. A value that is no event id is left out.
    let references (tags: Tag list) : EventId list =
        tags
        |> List.choose (function Tag (("e" | "E"), eventId :: _) -> Some eventId | _ -> None)
        |> List.choose parse
