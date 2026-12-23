namespace Nostra.Desktop

open System
open System.Net.Http
open Nostra
open Nostra.Client
open Nostra.Client.Request
open Nostra.Relay.InfoDocument
open Thoth.Json.Net

module NostrService =

    let parseAuthorId (query: string) : Result<AuthorId, string> =
        let query = query.Trim()
        if query.StartsWith("npub") then
            match Shareable.decodeNpub query with
            | Some author -> Ok author
            | None -> Error "Invalid npub format"
        else
            match AuthorId.parse query with
            | Ok author -> Ok author
            | Error e -> Error e

    let formatAuthorId (author: AuthorId) =
        Shareable.encodeNpub author

    let authorIdToBytes (author: AuthorId) =
        AuthorId.toBytes author

    /// The note a text note replies to (NIP-10), or None when it is not a reply.
    /// Marked "e" tags, ["e", <event-id>, <relay-url>, <marker>], name the parent with "reply",
    /// or with "root" when the note replies to the thread's root; a "mention" tag only
    /// references a note. Without markers (deprecated), the last "e" tag names the parent.
    let extractReplyTo (tags: Tag list) : EventId option =
        let eventRefs =
            tags
            |> List.choose (function
                | Tag ("e", eventId :: rest) -> Some (eventId, List.tryItem 1 rest)
                | _ -> None)
        let markedWith marker =
            eventRefs |> List.tryFind (fun (_, refMarker) -> refMarker = Some marker)
        let parent =
            markedWith "reply"
            |> Option.orElse (markedWith "root")
            |> Option.orElse (
                eventRefs
                |> List.filter (fun (_, refMarker) -> refMarker <> Some "mention")
                |> List.tryLast)
        parent |> Option.bind (fst >> EventId.parse >> Result.toOption)

    /// Extract contacts (followed authors) from a Kind 3 event
    let private extractContacts (tags: Tag list) : AuthorId list =
        tags
        |> List.choose (fun (Tag (key, values)) ->
            if key = "p" then
                match values with
                | pubkeyHex :: _ ->
                    match AuthorId.parse pubkeyHex with
                    | Ok author -> Some author
                    | Error _ -> None
                | [] -> None
            else None)

    /// Extract relay URLs from a Kind 10002 event
    let private extractRelayList (tags: Tag list) : string list =
        tags
        |> List.choose (fun (Tag (key, values)) ->
            if key = "r" then
                match values with
                | relayUrl :: _ -> Some relayUrl
                | [] -> None
            else None)

    /// What an event received from Ndk means to the app.
    type NostrUpdate =
        | NoteEvent of FeedEvent
        | ProfileEvent of AuthorId * Nostra.Profile
        | ContactsEvent of AuthorId * AuthorId list
        | RelayListEvent of AuthorId * string list
        | OtherEvent

    let isNote (event: Event) =
        event.Kind = Kind.Text || event.Kind = Kind.Repost

    /// Whether a note replies to another. The feed does not show replies.
    let isReply (event: Event) =
        event.Kind = Kind.Text && (extractReplyTo event.Tags).IsSome

    /// The note a repost (NIP-18) reposts: the one its "e" tag names, or else the one its
    /// content embeds. Its content may also be empty, or the note's id only.
    let repostedNote (repost: Event) : EventId option =
        repost.Tags
        |> List.tryPick (function
            | Tag ("e", eventId :: _) -> EventId.parse eventId |> Result.toOption
            | _ -> None)
        |> Option.orElse (
            Decode.fromString Event.Decode.event repost.Content
            |> Result.toOption
            |> Option.map _.Id)

    /// A feed item for a note, seen on the given relays. A repost's content is the reposted
    /// note in JSON, so its item shows a reference to that note instead, which the feed draws
    /// as a quote.
    let toFeedEvent (relays: string list) (event: Event) : FeedEvent = {
        Id = event.Id
        Author = event.PubKey
        AuthorName = None
        Content =
            if event.Kind = Kind.Repost then
                repostedNote event
                |> Option.map (fun eventId -> "nostr:" + Shareable.encodeNote eventId)
                |> Option.defaultValue ""
            else
                event.Content
        CreatedAt = event.CreatedAt
        Kind = event.Kind
        // A repost's "e" tag names the note it reposts, not a parent
        ReplyTo = if event.Kind = Kind.Text then extractReplyTo event.Tags else None
        Relays = relays
        RawJson = Event.Encode.event event |> Encode.toString 2
    }

    let classifyEvent (relayUrl: string) (event: Event) : NostrUpdate =
        match event.Kind with
        | Kind.Metadata ->
            match Decode.fromString Profile.Decode.profile event.Content with
            | Ok profile -> ProfileEvent (event.PubKey, profile)
            | Error _ -> OtherEvent
        | Kind.Contacts ->
            ContactsEvent (event.PubKey, extractContacts event.Tags)
        | Kind.RelayList ->
            RelayListEvent (event.PubKey, extractRelayList event.Tags)
        | Kind.Text | Kind.Repost ->
            NoteEvent (toFeedEvent [relayUrl] event)
        | _ -> OtherEvent

    let private newSubscriptionId (prefix: string) =
        let guidStr = Guid.NewGuid().ToString("N")
        $"{prefix}-{guidStr[..7]}"

    /// Subscriptions that only fetch stored events. They are closed once every relay has
    /// answered, so Ndk neither keeps them open nor replays them to relays that connect later.
    let private oneShotPrefixes = [ "metadata-"; "search-"; "profile-"; "fetch-" ]

    let isOneShot (subscriptionId: SubscriptionId) =
        oneShotPrefixes |> List.exists (fun (prefix: string) -> subscriptionId.StartsWith prefix)

    let isMetadataSubscription (subscriptionId: SubscriptionId) =
        subscriptionId.StartsWith "metadata-"

    /// Subscribe to metadata only (profiles + relay lists) for authors.
    /// Returns the subscription ID for EOSE tracking.
    let subscribeMetadataOnly (ndk: NdkClient.NdkClient) (account: AuthorId option) (authors: AuthorId list) : SubscriptionId option =
        if authors.IsEmpty then
            None
        else
            let profileFilter =
                Filter.all
                |> Filter.metadata
                |> Filter.authors authors

            let relayListFilter =
                Filter.all
                |> Filter.relayList
                |> Filter.authors authors

            let subscriptionId = newSubscriptionId "metadata"
            NdkClient.subscribe account subscriptionId [profileFilter; relayListFilter] ndk
            Some subscriptionId

    /// Subscribe to events only (notes) for authors. Used after metadata is loaded.
    let subscribeEventsOnly (ndk: NdkClient.NdkClient) (account: AuthorId option) (authors: AuthorId list) (since: DateTime) =
        if not authors.IsEmpty then
            let eventsFilter =
                Filter.all
                |> Filter.notes
                |> Filter.authors authors
                |> Filter.since since
                |> Filter.limit 50

            NdkClient.subscribe account (newSubscriptionId "events") [eventsFilter] ndk

    /// Subscribe to an author's notes, the notes mentioning them, and their profile
    let subscribeToAuthor (ndk: NdkClient.NdkClient) (account: AuthorId option) (author: AuthorId) (since: DateTime) =
        let eventsFilter =
            Filter.all
            |> Filter.notes
            |> Filter.authors [author]
            |> Filter.since since
            |> Filter.limit 50

        let mentionsFilter =
            Filter.all
            |> Filter.notes
            |> Filter.referenceAuthor [author]
            |> Filter.since since
            |> Filter.limit 20

        let metadataFilter =
            Filter.all
            |> Filter.metadata
            |> Filter.authors [author]

        NdkClient.subscribe account (newSubscriptionId "feed") [eventsFilter; mentionsFilter; metadataFilter] ndk

    let searchUser (ndk: NdkClient.NdkClient) (account: AuthorId option) (author: AuthorId) =
        let metadataFilter =
            Filter.all
            |> Filter.metadata
            |> Filter.authors [author]
            |> Filter.limit 1

        NdkClient.subscribe account (newSubscriptionId "search") [metadataFilter] ndk

    let fetchProfiles (ndk: NdkClient.NdkClient) (account: AuthorId option) (authors: AuthorId list) =
        if not authors.IsEmpty then
            let metadataFilter =
                Filter.all
                |> Filter.metadata
                |> Filter.authors authors

            NdkClient.subscribe account (newSubscriptionId "profile") [metadataFilter] ndk

    let fetchEvents (ndk: NdkClient.NdkClient) (account: AuthorId option) (eventIds: EventId list) =
        if not eventIds.IsEmpty then
            // Ids name one event each, so no kind is asked for: a note can quote any kind
            let eventsFilter = { Filter.all with Ids = eventIds }

            NdkClient.subscribe account (newSubscriptionId "fetch") [eventsFilter] ndk

    /// Fetch account metadata (profile, contacts, relay list) for an account, as one of its subscriptions
    let fetchAccountMetadata (ndk: NdkClient.NdkClient) (author: AuthorId) =
        let metadataFilter =
            Filter.all
            |> Filter.metadata
            |> Filter.authors [author]
            |> Filter.limit 1

        let contactsFilter =
            Filter.all
            |> Filter.contacts
            |> Filter.authors [author]
            |> Filter.limit 1

        let relayListFilter =
            Filter.all
            |> Filter.relayList
            |> Filter.authors [author]
            |> Filter.limit 1

        NdkClient.subscribe
            (Some author)
            (newSubscriptionId "account-metadata")
            [metadataFilter; contactsFilter; relayListFilter]
            ndk

    /// Fetch the relay lists of authors, which say where events reach them (NIP-65)
    let fetchRelayLists (ndk: NdkClient.NdkClient) (account: AuthorId option) (authors: AuthorId list) =
        if not authors.IsEmpty then
            let relayListFilter =
                Filter.all
                |> Filter.relayList
                |> Filter.authors authors

            NdkClient.subscribe account (newSubscriptionId "fetch") [relayListFilter] ndk

    /// What the user publishes. Relay hints name a relay where the other note can be found, or "".
    type Publication =
        | NewNote of content: string
        | Reply of parent: Event * relayHint: string * content: string
        | Repost of note: Event * relayHint: string

    /// The signed event of a publication. The text of notes and replies is parsed: the profiles
    /// it mentions, the notes it quotes and its hashtags become tags.
    let signPublication (secret: SecretKey) (publication: Publication) =
        match publication with
        | NewNote content ->
            Event.createNote content |> Content.withReferenceTags
        | Reply (parent, relayHint, content) ->
            Event.createReplyEvent parent relayHint content |> Content.withReferenceTags
        | Repost (note, relayHint) ->
            Event.createRepost note relayHint
        |> Event.sign secret

    /// Fetch NIP-11 relay information document
    let fetchRelayInfo (relayUrl: string) = async {
        try
            // Convert wss:// to https:// or ws:// to http://
            let httpUrl =
                relayUrl
                    .Replace("wss://", "https://")
                    .Replace("ws://", "http://")

            use client = new HttpClient()
            client.DefaultRequestHeaders.Add("Accept", "application/nostr+json")

            let! response = client.GetAsync(httpUrl) |> Async.AwaitTask
            if response.IsSuccessStatusCode then
                let! content = response.Content.ReadAsStringAsync() |> Async.AwaitTask
                match Decode.fromString RelayInfo.decode content with
                | Ok info -> return Ok info
                | Error e -> return Error $"Failed to parse relay info: {e}"
            else
                return Error $"HTTP {int response.StatusCode}: {response.ReasonPhrase}"
        with ex ->
            return Error $"Failed to fetch relay info: {ex.Message}"
    }

    /// Check if a string looks like a NIP-05 identifier (contains @)
    let isNip05Identifier (query: string) =
        query.Contains("@") && not (query.StartsWith("@"))

    /// Parse a NIP-05 identifier into (name, domain)
    let parseNip05 (identifier: string) =
        let parts = identifier.Split('@')
        if parts.Length = 2 then
            let name = if parts.[0] = "_" then "_" else parts.[0].ToLowerInvariant()
            let domain = parts.[1].ToLowerInvariant()
            Some (name, domain)
        else
            None

    /// Lookup a NIP-05 identifier and return the associated public key
    let lookupNip05 (identifier: string) = async {
        match parseNip05 identifier with
        | None -> return Error "Invalid NIP-05 identifier format"
        | Some (name, domain) ->
            try
                use client = new HttpClient()
                client.Timeout <- TimeSpan.FromSeconds(10.0)
                client.DefaultRequestHeaders.Add("User-Agent", "Nostra/1.0")

                let url = $"https://{domain}/.well-known/nostr.json?name={name}"
                let! response = client.GetAsync(url) |> Async.AwaitTask

                if response.IsSuccessStatusCode then
                    let! content = response.Content.ReadAsStringAsync() |> Async.AwaitTask

                    // Parse the JSON: {"names": {"username": "hex_pubkey"}}
                    let decoder =
                        Decode.field "names" (Decode.dict Decode.string)

                    match Decode.fromString decoder content with
                    | Ok names ->
                        match Map.tryFind name names with
                        | Some hexPubKey ->
                            match parseAuthorId hexPubKey with
                            | Ok author -> return Ok author
                            | Error e -> return Error $"Invalid public key in NIP-05 response: {e}"
                        | None ->
                            return Error $"Name '{name}' not found at {domain}"
                    | Error e ->
                        return Error $"Failed to parse NIP-05 response: {e}"
                else
                    return Error $"NIP-05 lookup failed: HTTP {int response.StatusCode}"
            with ex ->
                return Error $"NIP-05 lookup failed: {ex.Message}"
    }

    // URL Preview types and functions
    type UrlPreviewData = {
        Image: string option
        Title: string option
        Description: string option
        SiteName: string option
    }

    type TweetPreviewData = {
        AuthorName: string
        AuthorHandle: string
        Content: string
        ProfileImage: string option
    }

    type PreviewResult =
        | WebPreview of UrlPreviewData
        | TweetPreview of TweetPreviewData
        | NoPreview

    let private extractMetaContent (html: string) (property: string) =
        let patterns = [
            $"""<meta[^>]+property=["']{property}["'][^>]+content=["']([^"']+)["']"""
            $"""<meta[^>]+content=["']([^"']+)["'][^>]+property=["']{property}["']"""
            $"""<meta[^>]+name=["']{property}["'][^>]+content=["']([^"']+)["']"""
            $"""<meta[^>]+content=["']([^"']+)["'][^>]+name=["']{property}["']"""
        ]
        patterns
        |> List.tryPick (fun pattern ->
            let regex = System.Text.RegularExpressions.Regex(pattern, System.Text.RegularExpressions.RegexOptions.IgnoreCase)
            let m = regex.Match(html)
            if m.Success then Some (System.Net.WebUtility.HtmlDecode(m.Groups.[1].Value))
            else None)

    let private isTwitterUrl (url: string) =
        url.Contains("twitter.com") || url.Contains("x.com")

    /// Fetch URL preview data (og:image, og:title, og:description, og:site_name)
    let fetchUrlPreview (url: string) = async {
        try
            use client = new HttpClient()
            client.Timeout <- TimeSpan.FromSeconds(10.0)
            client.DefaultRequestHeaders.Add("User-Agent", "Mozilla/5.0 (compatible; Nostra/1.0)")

            let! response = client.GetAsync(url) |> Async.AwaitTask
            if response.IsSuccessStatusCode then
                let! html = response.Content.ReadAsStringAsync() |> Async.AwaitTask

                if isTwitterUrl url then
                    // Try to extract tweet info from meta tags
                    let authorName = extractMetaContent html "og:title" |> Option.defaultValue "Tweet"
                    let content = extractMetaContent html "og:description" |> Option.defaultValue ""
                    let profileImage = extractMetaContent html "og:image"

                    // Try to extract handle from URL
                    let handleRegex = System.Text.RegularExpressions.Regex(@"(?:twitter\.com|x\.com)/([^/]+)")
                    let handleMatch = handleRegex.Match(url)
                    let handle = if handleMatch.Success then $"@{handleMatch.Groups.[1].Value}" else "@unknown"

                    return TweetPreview {
                        AuthorName = authorName
                        AuthorHandle = handle
                        Content = content
                        ProfileImage = profileImage
                    }
                else
                    let image = extractMetaContent html "og:image"
                    let title = extractMetaContent html "og:title"
                    let description = extractMetaContent html "og:description"
                    let siteName = extractMetaContent html "og:site_name"

                    if image.IsSome || title.IsSome then
                        return WebPreview {
                            Image = image
                            Title = title
                            Description = description
                            SiteName = siteName
                        }
                    else
                        return NoPreview
            else
                return NoPreview
        with _ ->
            return NoPreview
    }

