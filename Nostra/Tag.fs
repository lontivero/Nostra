namespace Nostra

open System

[<CompiledName("TagT")>]
type Tag = Tag of string * string list
type SingleTag = string * string

/// How the owner of a relay list uses one of its relays (NIP-65). A relay listed without a
/// marker is used for both reading and writing.
type RelayUsage =
    | ReadWrite
    | ReadOnly
    | WriteOnly

[<RequireQualifiedAccess>]
module Tag =
    open Utils

    let ungroup (tags: Tag list) : SingleTag list = tags |> List.map (fun (Tag (key, values)) -> (key, values) ) |> List.ungroup |> List.distinct
    let group (tags: SingleTag list) : Tag list = tags |> List.groupBy fst |> List.map (fun (k,vs) -> Tag (k, vs |> List.map snd))
    let normalize (tags: Tag list) = tags |> ungroup |> group

    /// Each tag's name and first value, once each: what a relay matches a filter's "#x" against
    /// (NIP-01 indexes the first value only). A tag without a value has none.
    let firstValues (tags: Tag list) : SingleTag list =
        tags
        |> List.choose (fun (Tag (key, values)) -> values |> List.tryHead |> Option.map (fun value -> key, value))
        |> List.distinct

    let findByKey key (tags : Tag list) =
        tags
        |> ungroup
        |> List.filter (fun (k,_) -> k = key)
        |> List.map snd

    let findRelays (tags : Tag list) =
        tags
        |> findByKey "r"
        |> List.choose (fun relayUrl ->
            try Some (Uri relayUrl)
            with _ -> None)

    /// The relays of a relay list (NIP-65) with how their owner uses them
    let findRelayList (tags : Tag list) =
        tags
        |> List.choose (function
            | Tag ("r", relayUrl :: marker) ->
                let usage =
                    match marker with
                    | "read" :: _ -> ReadOnly
                    | "write" :: _ -> WriteOnly
                    | _ -> ReadWrite
                try Some (Uri relayUrl, usage)
                with _ -> None
            | _ -> None)

    /// The events "e" tags name: the first value of each. The others are a relay, a marker or an
    /// author's key, which reads as an event id too: a reaction (NIP-25) names its note's author
    /// there, and was taken for a reaction to that key.
    let findEvents (tags : Tag list) =
        tags
        |> List.choose (function
            | Tag ("e", eventId :: _) -> Some eventId
            | _ -> None)
        |> List.distinct
        |> List.choose (EventId.parse >> Result.toOption)

    let findAuthors (tags : Tag list) =
        tags
        |> findByKey "p"
        |> List.choose (AuthorId.parse >> Result.toOption)

    [<CompiledName "Create">]
    let create (tag : string) (values: string list) =
        Tag (tag, values)

    let createSingle key value = create key [value]

    [<CompiledName "Reply">]
    let replyTag (EventId replyTo) uri = Tag("e", [ toHex replyTo; uri; "reply" ])

    [<CompiledName "ReferenceAuthor">]
    let authorTag (AuthorId pubkey) = Tag("p", [ toHex (pubkey.ToBytes()) ])

    [<CompiledName "EncryptedTo">]
    let encryptedTo  = authorTag

    [<CompiledName "ReferenceEvent">]
    let eventRefTag (EventId eventId) = Tag("e", [ toHex eventId ])

    [<CompiledName "ReferenceRootEvent">]
    let rootEventRefTag (EventId eventId) = Tag("e", [ toHex eventId; ""; "root" ])

    let relayTag relay = Tag("r", relay)
    let relayReadTag relayUri = relayTag [ relayUri; "read" ]
    let relayWriteTag relayUri = relayTag [ relayUri; "write" ]

    open Thoth.Json.Net

    module Decode =
        let tag: Decoder<Tag> =
            Decode.list Decode.string
            |> Decode.andThen (function
                | key :: values -> Decode.succeed (Tag(key, values))
                | _ -> Decode.fail "The Tag isn't a key/value pair.")

        let tagList: Decoder<Tag list> =
            Decode.list tag

    module Encode =
        let tag (Tag (key, values)) =
            Encode.list ([ Encode.string key ] @ (values |> List.map Encode.string))

        let tagList (tags : Tag list) =
            tags |> List.map tag |> Encode.list
