namespace Nostra

open System

/// A relay list (NIP-65, kind 10002): its "r" tags name the relays its author uses, each to write
/// (where they publish, and where others look for what they post), to read (where others send
/// what mentions them), or both when the tag has no marker. It is replaceable: a list published
/// replaces the whole of the previous one, so a change only adds, changes or removes "r" tags,
/// and keeps the rest as it was.
[<RequireQualifiedAccess>]
module RelayList =

    type Relay = {
        /// As the list writes it
        Url: string
        Usage: RelayUsage
    }

    // Relays are compared by their address without its trailing slash, its scheme and host lowercase
    let private keyOf (url: string) = RelayInformation.normalizeUrl url

    let private isRelayUrl (url: string) =
        match Uri.TryCreate(url.Trim(), UriKind.Absolute) with
        | true, uri -> (uri.Scheme = "wss" || uri.Scheme = "ws") && uri.Host <> ""
        | _ -> false

    let private usageOf (marker: string list) =
        match marker with
        | "read" :: _ -> ReadOnly
        | "write" :: _ -> WriteOnly
        | _ -> ReadWrite

    /// The relays the tags name, in their order: each "r" tag with a websocket address, the first
    /// one of each relay
    let relays (tags: Tag list) : Relay list =
        tags
        |> List.choose (function
            | Tag ("r", url :: marker) when isRelayUrl url -> Some { Url = url.Trim(); Usage = usageOf marker }
            | _ -> None)
        |> List.distinctBy (fun relay -> keyOf relay.Url)

    let private names (url: string) (tag: Tag) =
        match tag with
        | Tag ("r", tagged :: _) -> keyOf tagged = keyOf url
        | _ -> false

    let contains (url: string) (tags: Tag list) = tags |> List.exists (names url)

    /// The tag that lists a relay for a use
    let tagOf (url: string) (usage: RelayUsage) =
        match usage with
        | ReadWrite -> Tag ("r", [ url ])
        | ReadOnly -> Tag ("r", [ url; "read" ])
        | WriteOnly -> Tag ("r", [ url; "write" ])

    /// The tags with the relay used for `usage`: its tag changed where it is, as the list writes
    /// its address, or a new tag last
    let withRelay (url: string) (usage: RelayUsage) (tags: Tag list) =
        match tags |> List.tryFindIndex (names url) with
        | Some first ->
            tags
            |> List.indexed
            |> List.choose (fun (index, tag) ->
                match tag with
                | Tag (_, tagged :: _) when index = first -> Some (tagOf tagged usage)
                | _ when names url tag -> None
                | _ -> Some tag)
        | None -> tags @ [ tagOf url usage ]

    /// The tags without the relay
    let without (url: string) (tags: Tag list) =
        tags |> List.filter (names url >> not)

    /// A relay's address as a user types it: wss:// or ws://, or a host alone, which is wss://.
    /// None when it is not one, as an https:// address, which is a web page's.
    let parseUrl (text: string) =
        let text = text.Trim()
        let text = if text.Contains "://" then text else "wss://" + text
        match Uri.TryCreate(text, UriKind.Absolute) with
        | true, uri when (uri.Scheme = "wss" || uri.Scheme = "ws") && (uri.Host.Contains '.' || uri.Host = "localhost") ->
            Some (keyOf text)
        | _ -> None

/// A list of relays as "relay" tags (NIP-51), as the relays a user receives private messages on
/// (kind 10050) or searches on (kind 10007) are published. It is replaceable: a change adds or
/// removes "relay" tags and keeps the other tags as they were.
[<RequireQualifiedAccess>]
module RelayTags =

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

    /// A list of these relays, of `kind`, to sign
    let createEvent (kind: Kind) (relays: string list) =
        Event.create kind (relays |> List.map (fun url -> Tag ("relay", [ url ]))) ""
