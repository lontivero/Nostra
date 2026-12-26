namespace Nostra.Ndk

open System
open System.Collections.Concurrent
open System.Collections.Generic
open System.IO
open System.Net.Http
open System.Net.NetworkInformation
open System.Net.WebSockets
open System.Threading
open Nostra
open Nostra.Client
open Nostra.Client.Request
open Nostra.Client.Communication
open Nostra.Client.Response

// ============================================================================
// SEEN EVENTS - Thread-safe deduplication of events across relays
// ============================================================================
module SeenEvents =
    type SeenEvents = private SeenEvents of ConcurrentDictionary<EventId, HashSet<Uri>>

    let create () = SeenEvents (ConcurrentDictionary<EventId, HashSet<Uri>>())

    let tryAdd (relayUri: Uri) (eventId: EventId) (SeenEvents seen) =
        let isNew = not (seen.ContainsKey eventId)
        let relays = seen.GetOrAdd(eventId, fun _ -> HashSet<Uri>())
        lock relays (fun () -> relays.Add(relayUri) |> ignore)
        isNew

    let contains (eventId: EventId) (SeenEvents seen) =
        seen.ContainsKey(eventId)

    let getRelays (eventId: EventId) (SeenEvents seen) =
        match seen.TryGetValue(eventId) with
        | true, relays -> lock relays (fun () -> relays |> Seq.toList)
        | false, _ -> []

    let count (SeenEvents seen) = seen.Count

    /// Forget an event, so the next relay that sends it is passed on as if it were the first
    let forget (eventId: EventId) (SeenEvents seen) =
        seen.TryRemove(eventId) |> ignore


// ============================================================================
// EVENT STORE - Persist and load events from disk
// ============================================================================
module EventStore =
    type EventStore = {
        /// Load all cached events (called once at startup)
        LoadAll: unit -> Event list
        /// Save a single event (called on each new event)
        Save: Event -> unit
    }

    /// No-op store that doesn't persist anything
    let noOp : EventStore = {
        LoadAll = fun () -> []
        Save = fun _ -> ()
    }

    /// `replaces`, for events known by their date and id
    let replacesAt (newerAt: DateTime, newerId: EventId) (olderAt: DateTime, olderId: EventId) =
        newerAt > olderAt || (newerAt = olderAt && EventId.toHex newerId < EventId.toHex olderId)

    /// Whether `newer` replaces `older`, two replaceable events (NIP-01: profiles, follow lists,
    /// relay lists...) of one author and kind: the later one does, and of two made in the same
    /// second, the one with the lower id
    let replaces (newer: Event) (older: Event) =
        replacesAt (newer.CreatedAt, newer.Id) (older.CreatedAt, older.Id)

    /// What a replaceable event replaces: its author's event of the same kind
    let private replaceableKey (event: Event) =
        AuthorId.toHex event.PubKey, event.Kind

    /// The file is written again without the events it no longer needs when they take this
    /// share of it or more
    let rewriteShare = 0.1

    /// File store in JSON Lines format: one event per line, in NIP-01 JSON.
    /// Saving appends a line; an event already in the file is not written again, nor is a
    /// replaceable event older than the one of its author and kind the file has.
    /// Loading leaves out what replaceable events replaced, as well as repeated events, and
    /// writes the file again without them once they take `rewriteShare` of it.
    /// Lines that cannot be read (for example one cut short by a crash) are skipped, and kept.
    let createFileStore (path: string) : EventStore =
        let lockObj = obj ()
        // Ids of the events in the file, known once the file has been read
        let storedIds = HashSet<EventId>()
        // The newest replaceable event of each author and kind in the file
        let newest = Dictionary<string * Kind, Event>()
        let loaded = ref false

        let decodeLine (line: string) =
            match Thoth.Json.Net.Decode.fromString Event.Decode.event line with
            | Ok event -> Some event
            | Error error ->
                Console.Error.WriteLine($"Skipping unreadable event in {path}: {error}")
                None

        let isNewest (event: Event) =
            if Event.isReplaceable event then
                match newest.TryGetValue (replaceableKey event) with
                | true, current -> not (replaces current event)
                | _ -> true
            else
                true

        // Written through a temporary file, so a crash leaves the old file whole
        let rewrite (lines: string seq) =
            try
                let temporary = path + ".tmp"
                do
                    use writer = new StreamWriter(temporary)
                    writer.NewLine <- "\n"
                    for line in lines do
                        writer.WriteLine line
                File.Move(temporary, path, true)
            with ex ->
                Console.Error.WriteLine($"Failed to compact the event cache: {ex.Message}")

        let loadEvents () =
            lock lockObj (fun () ->
                try
                    let lines =
                        if File.Exists(path) then
                            File.ReadAllLines(path) |> Array.filter (String.IsNullOrWhiteSpace >> not)
                        else
                            [||]
                    let seen = HashSet<EventId>()
                    let decoded =
                        lines
                        |> Array.map (fun line -> line, decodeLine line)
                        |> Array.filter (function
                            | _, Some event -> seen.Add event.Id
                            | _, None -> true)
                    for _, event in decoded do
                        match event with
                        | Some event when Event.isReplaceable event && isNewest event ->
                            newest[replaceableKey event] <- event
                        | _ -> ()
                    let kept =
                        decoded
                        |> Array.filter (function
                            | _, Some event -> isNewest event
                            | _, None -> true)
                    let size (lines: string seq) = lines |> Seq.sumBy (fun line -> int64 line.Length)
                    let total = size lines
                    if float (total - size (Array.map fst kept)) >= rewriteShare * float total && total > 0L then
                        rewrite (Array.map fst kept)
                    let events = kept |> Array.choose snd |> Array.toList
                    storedIds.UnionWith (events |> List.map _.Id)
                    loaded.Value <- true
                    events
                with ex ->
                    Console.Error.WriteLine($"Failed to load event cache: {ex.Message}")
                    [])

        let saveEvent (event: Event) =
            lock lockObj (fun () ->
                try
                    if not loaded.Value then
                        loadEvents () |> ignore
                    if isNewest event && storedIds.Add event.Id then
                        match Path.GetDirectoryName(path) with
                        | null | "" -> ()
                        | dir -> Directory.CreateDirectory(dir) |> ignore
                        File.AppendAllText(path, Event.serialize event + "\n")
                        if Event.isReplaceable event then
                            newest[replaceableKey event] <- event
                with ex ->
                    storedIds.Remove event.Id |> ignore
                    Console.Error.WriteLine($"Failed to save event to cache: {ex.Message}"))

        {
            LoadAll = loadEvents
            Save = saveEvent
        }


// ============================================================================
// IMAGE CACHE - Fetch and cache profile images to disk
// ============================================================================
/// The picture of each author's profile, one file per author, named after their public key,
/// with the URL it was downloaded from beside it. A picture is never removed: a new picture of the
/// author replaces it. Files saved before URLs were recorded have none, and count as not current.
module ImageCache =
    type ImageFetchStatus =
        | NotFetched
        | Fetching
        | Fetched
        | Failed

    type ImageCache = {
        CacheDir: string
        /// By author and URL, the downloads of this session
        Status: ConcurrentDictionary<string, ImageFetchStatus>
    }

    let create (cacheDir: string) =
        Directory.CreateDirectory(cacheDir) |> ignore
        // What a crash left half written: not pictures, which are never removed
        for file in Directory.GetFiles(cacheDir, "*.tmp") do
            if DateTime.UtcNow - File.GetLastWriteTimeUtc file > TimeSpan.FromHours 1.0 then
                try File.Delete file with _ -> ()
        { CacheDir = cacheDir; Status = ConcurrentDictionary<string, ImageFetchStatus>() }

    let private getImagePath (cache: ImageCache) (authorKey: byte[]) =
        let hex = Utils.toHex authorKey
        Path.Combine(cache.CacheDir, $"{hex}.jpg")

    let private getUrlPath (cache: ImageCache) (authorKey: byte[]) =
        let hex = Utils.toHex authorKey
        Path.Combine(cache.CacheDir, $"{hex}.url")

    let exists (authorKey: byte[]) (cache: ImageCache) =
        let path = getImagePath cache authorKey
        File.Exists(path)

    /// The URL the author's picture was downloaded from, when it was recorded
    let savedUrl (authorKey: byte[]) (cache: ImageCache) =
        let path = getUrlPath cache authorKey
        if File.Exists path then
            try Some (File.ReadAllText path)
            with _ -> None
        else None

    /// Whether the author's saved picture is the one at `url`
    let isCurrent (authorKey: byte[]) (url: string) (cache: ImageCache) =
        exists authorKey cache && savedUrl authorKey cache = Some url

    let tryLoad (authorKey: byte[]) (cache: ImageCache) =
        let path = getImagePath cache authorKey
        if File.Exists(path) then
            try Some (File.ReadAllBytes(path))
            with _ -> None
        else None

    /// The author's saved picture, if it is the one at `url`
    let tryLoadCurrent (authorKey: byte[]) (url: string) (cache: ImageCache) =
        if savedUrl authorKey cache = Some url then tryLoad authorKey cache else None

    // Writes a file whole or not at all, in place of the one there
    let private replace (path: string) (write: string -> unit) =
        let temporary = $"{path}.{Guid.NewGuid():N}.tmp"
        try
            write temporary
            File.Move(temporary, path, true)
            true
        with _ ->
            try File.Delete temporary with _ -> ()
            false

    /// Saves the author's picture, downloaded from `url`, in place of the one saved before. The
    /// URL is written after the picture: a picture is current only once it is whole.
    let save (authorKey: byte[]) (url: string) (data: byte[]) (cache: ImageCache) =
        replace (getImagePath cache authorKey) (fun path -> File.WriteAllBytes(path, data))
        && replace (getUrlPath cache authorKey) (fun path -> File.WriteAllText(path, url))

    let private statusKey (authorKey: byte[]) (url: string) = $"{Utils.toHex authorKey} {url}"

    let getStatus (authorKey: byte[]) (url: string) (cache: ImageCache) =
        match cache.Status.TryGetValue(statusKey authorKey url) with
        | true, status -> status
        | false, _ -> if isCurrent authorKey url cache then Fetched else NotFetched

    let setStatus (authorKey: byte[]) (url: string) (status: ImageFetchStatus) (cache: ImageCache) =
        cache.Status.[statusKey authorKey url] <- status

    let fetchAndCache (imageUrl: string) (authorKey: byte[]) (cache: ImageCache) = async {
        if String.IsNullOrEmpty(imageUrl) then
            return (false, "Empty URL")
        else
            let setStatus status = setStatus authorKey imageUrl status cache
            try
                setStatus Fetching
                use client = new HttpClient()
                client.Timeout <- TimeSpan.FromSeconds(15.0)
                client.DefaultRequestHeaders.Add("User-Agent", "Mozilla/5.0 (compatible; Nostra/1.0)")

                let! response = client.GetAsync(imageUrl) |> Async.AwaitTask
                if response.IsSuccessStatusCode then
                    let! bytes = response.Content.ReadAsByteArrayAsync() |> Async.AwaitTask
                    if bytes.Length > 0 && bytes.Length < 5 * 1024 * 1024 then
                        let saved = save authorKey imageUrl bytes cache
                        setStatus (if saved then Fetched else Failed)
                        if saved then return (true, "")
                        else return (false, "Failed to save to disk")
                    else
                        setStatus Failed
                        return (false, $"Invalid size: {bytes.Length} bytes")
                else
                    setStatus Failed
                    return (false, $"HTTP {int response.StatusCode}")
            with ex ->
                setStatus Failed
                return (false, ex.Message)
    }


// ============================================================================
// RELAY POOL - Standalone module for managing a pool of relay connections
// ============================================================================
module RelayPool =
    type ConnectToRelay = Uri -> CancellationToken -> Async<RelayClient>

    type RelayStatus =
        | Connecting
        | Connected
        | Failed of string

    /// Why a relay is open. A relay is connected while it has a reason, and closed once it has
    /// none left.
    type RelayReason =
        /// The application asked to connect it
        | Chosen
        /// It is in the relay list (NIP-65) of an account, given by its public key bytes
        | AccountRelay of account: byte[]
        /// Events wait to be published on it, or wait for its answer
        | Publishing
        /// A subscription names it, as the relays a NIP-19 entity hints at: it gets that
        /// subscription only, and is closed with it if nothing else needs it
        | Named of SubscriptionId

    type RelayInfo = {
        Uri: Uri
        Client: RelayClient option
        Status: RelayStatus
        Reasons: Set<RelayReason>
    }

    /// Who a subscription is for, which decides the relays it goes to
    type SubscriptionOwner =
        /// The application: the subscription goes to the relays the application chose
        | Application
        /// An account: the subscription also goes to the relays of the account's relay list, and
        /// it is closed when the account is removed
        | Account of AuthorId
        /// No one's: the subscription goes only to the relays it names (see SubscribeOn), as for
        /// the notes of one relay
        | NamedRelaysOnly

    /// Whether a relay open for these reasons gets the subscriptions of this owner. A relay open
    /// only to publish gets none.
    let receives (owner: SubscriptionOwner) (reasons: Set<RelayReason>) =
        match owner with
        | Application -> reasons.Contains Chosen
        | NamedRelaysOnly -> false
        | Account account -> reasons.Contains Chosen || reasons.Contains (AccountRelay (AuthorId.toBytes account))

    /// Whether a relay open for these reasons is tried again when it fails to connect or loses
    /// its connection: when the application chose it or an account lists it. A relay open only
    /// for a subscription that names it, or to publish, is not.
    let keepsTrying (reasons: Set<RelayReason>) =
        reasons |> Set.exists (function Chosen | AccountRelay _ -> true | Named _ | Publishing -> false)

    type RelayPool = {
        Relays: Map<string, RelayInfo>
        ConnectToRelay: ConnectToRelay
    }

    let createWebSocketConnector (logger: TextWriter) : ConnectToRelay =
        fun uri cancellationToken -> async {
            let ws = new ClientWebSocket()
            Client.keepAlive ws
            let ctx = buildContext ws logger
            let pushToRelay = Monad.injectedWith ctx (sender ())

            let cts = CancellationTokenSource.CreateLinkedTokenSource(Async.DefaultCancellationToken, cancellationToken)
            do! ws.ConnectAsync(uri, cts.Token) |> Async.AwaitTask

            return {
                publish = fun event -> pushToRelay (ClientMessage.CMEvent event)
                subscribe = fun sid filters -> pushToRelay (ClientMessage.CMSubscribe (sid, filters))
                unsubscribe = fun sid -> pushToRelay (ClientMessage.CMUnsubscribe sid)
                startListening = fun callback ct ->
                    Async.StartAsTask(Monad.injectedWith ctx (startReceiving callback), cancellationToken = ct)
                    |> Async.AwaitTask
                disconnect = fun () -> async {
                    if ws.State = WebSocketState.Open then
                        do! ws.CloseAsync(WebSocketCloseStatus.NormalClosure, "Disconnect", CancellationToken.None) |> Async.AwaitTask
                }
            }
        }

    let defaultConnector = createWebSocketConnector Console.Out

    let empty : RelayPool = {
        Relays = Map.empty
        ConnectToRelay = defaultConnector
    }

    let create (connector: ConnectToRelay) : RelayPool = {
        Relays = Map.empty
        ConnectToRelay = connector
    }

    let relayKey (uri: Uri) = uri.ToString()

    /// Whether a URI can be a relay connection
    let isWebSocket (uri: Uri) = uri.Scheme = "wss" || uri.Scheme = "ws"

    let tryGetRelay (uri: Uri) (pool: RelayPool) =
        Map.tryFind (relayKey uri) pool.Relays

    let hasRelay (uri: Uri) (pool: RelayPool) =
        Map.containsKey (relayKey uri) pool.Relays

    let isConnected (uri: Uri) (pool: RelayPool) =
        match tryGetRelay uri pool with
        | Some { Status = Connected } -> true
        | _ -> false

    /// Adds a relay with no reason to be open
    let addRelay (uri: Uri) (status: RelayStatus) (client: RelayClient option) (pool: RelayPool) =
        let info = { Uri = uri; Client = client; Status = status; Reasons = Set.empty }
        { pool with Relays = Map.add (relayKey uri) info pool.Relays }

    let setReasons (uri: Uri) (reasons: Set<RelayReason>) (pool: RelayPool) =
        match tryGetRelay uri pool with
        | Some info -> { pool with Relays = Map.add (relayKey uri) { info with Reasons = reasons } pool.Relays }
        | None -> pool

    let updateRelayStatus (uri: Uri) (status: RelayStatus) (client: RelayClient option) (pool: RelayPool) =
        let key = relayKey uri
        match Map.tryFind key pool.Relays with
        | Some info ->
            let newInfo = { info with Status = status; Client = client }
            { pool with Relays = Map.add key newInfo pool.Relays }
        | None ->
            addRelay uri status client pool

    let removeRelay (uri: Uri) (pool: RelayPool) =
        { pool with Relays = Map.remove (relayKey uri) pool.Relays }

    let connectedClients (pool: RelayPool) =
        pool.Relays
        |> Map.values
        |> Seq.choose (fun info ->
            match info.Status, info.Client with
            | Connected, Some client -> Some (info.Uri, client)
            | _ -> None)
        |> Seq.toList

    /// The connected relays that get the subscriptions of this owner
    let clientsFor (owner: SubscriptionOwner) (pool: RelayPool) =
        pool.Relays
        |> Map.values
        |> Seq.choose (fun info ->
            match info.Status, info.Client with
            | Connected, Some client when receives owner info.Reasons -> Some (info.Uri, client)
            | _ -> None)
        |> Seq.toList

    let publish (event: Event) (pool: RelayPool) =
        for (_, client) in connectedClients pool do
            client.publish event

    let subscribe (subId: SubscriptionId) (filters: SubscriptionFilter list) (pool: RelayPool) =
        for (_, client) in connectedClients pool do
            client.subscribe subId filters

    let unsubscribe (subId: SubscriptionId) (pool: RelayPool) =
        for (_, client) in connectedClients pool do
            client.unsubscribe subId

    let relayUris (pool: RelayPool) =
        pool.Relays |> Map.values |> Seq.map _.Uri |> Seq.toList


// ============================================================================
// SPAM FILTER - What happens to an event a relay sends
// ============================================================================
module SpamFilter =
    open System.Text.RegularExpressions

    type Verdict =
        /// Kept and passed on to the application
        | Accept
        /// Kept aside with the reason (see `Hidden`): neither passed on nor stored
        | Hide of reason: string
        /// Forgotten
        | Drop of reason: string

    /// What a filter knows besides the event
    type FilterContext = {
        /// The relay that sent the event
        Relay: Uri
        /// The subscription the event came on
        SubscriptionId: SubscriptionId
        Accounts: AuthorId list
        /// The authors someone follows, as the latest follow list Ndk has of them says: none when
        /// it has none. Ndk has the lists the application asked for.
        FollowsOf: AuthorId -> AuthorId list
        /// How many of the authors the accounts follow follow this author, as the follow lists
        /// Ndk has say: the second step of the accounts' web of trust. The authors whose list Ndk
        /// does not have count as following no one.
        FollowersAmongFollows: AuthorId -> int
    }

    type SpamFilter = FilterContext -> Event -> Verdict

    /// An event a filter hid, with where it came from and why
    type HiddenEvent = {
        Relay: Uri
        SubscriptionId: SubscriptionId
        Event: Event
        Reason: string
    }

    /// How many hidden events are kept, the newest
    let hiddenLimit = 500

    let acceptAll : SpamFilter = fun _ _ -> Accept

    /// What a rule says of an event: a verdict, or None to leave it to the next rule
    type Rule = FilterContext -> Event -> Verdict option

    /// The verdict of the first rule that has one, and Accept when none has
    let ofRules (rules: Rule list) : SpamFilter =
        fun context event ->
            rules
            |> List.tryPick (fun rule -> rule context event)
            |> Option.defaultValue Accept

    module Rule =
        /// The rule, for events of these kinds only
        let forKinds (kinds: Kind list) (rule: Rule) : Rule =
            fun context event ->
                if List.contains event.Kind kinds then rule context event else None

        /// Accepts the events of the accounts and of the authors they follow
        let trustFollows : Rule =
            fun context event ->
                let author = AuthorId.toBytes event.PubKey
                let isAuthor (someone: AuthorId) = AuthorId.toBytes someone = author
                let trusted =
                    context.Accounts
                    |> List.exists (fun account -> isAuthor account || context.FollowsOf account |> List.exists isAuthor)
                if trusted then Some Accept else None

        /// Accepts the events of the accounts' web of trust, and hides the others: an author
        /// belongs to it when an account follows them, or when at least `followers` of the authors
        /// the accounts follow do. Following costs a bot nothing; being followed by people the
        /// accounts trust is what it cannot do for itself.
        let webOfTrust (followers: int) : Rule =
            fun context event ->
                match trustFollows context event with
                | Some verdict -> Some verdict
                | None ->
                    let count = context.FollowersAmongFollows event.PubKey
                    if count >= followers then Some Accept
                    elif count = 0 then Some (Hide "outside the web of trust: no followed author follows them")
                    else Some (Hide $"outside the web of trust: {count} followed authors follow them, under {followers}")

        /// Hides events with less proof of work (NIP-13) than this many bits
        let minProofOfWork (bits: int) : Rule =
            fun _ event ->
                let work = Event.proofOfWork event |> Option.defaultValue 0
                if work < bits then Some (Hide $"proof of work of {work} bits, under {bits}") else None

        /// Hides events that tag more than this many authors
        let maxMentions (count: int) : Rule =
            fun _ event ->
                let mentions = Tag.findAuthors event.Tags |> List.distinctBy AuthorId.toBytes |> List.length
                if mentions > count then Some (Hide $"mentions {mentions} authors, over {count}") else None

        /// Hides events with more than this many hashtags ("t" tags, whatever their case)
        let maxHashtags (count: int) : Rule =
            fun _ event ->
                let hashtags =
                    event.Tags
                    |> List.choose (function Tag ("t", value :: _) -> Some (value.ToLowerInvariant()) | _ -> None)
                    |> List.distinct
                    |> List.length
                if hashtags > count then Some (Hide $"has {hashtags} hashtags, over {count}") else None

        /// Hides events dated more than `margin` after the clock's time: lists show the newest
        /// first, so they would stay at the top
        let notFromTheFuture (clock: unit -> DateTime) (margin: TimeSpan) : Rule =
            fun _ event ->
                if event.CreatedAt - clock () > margin then Some (Hide $"dated {event.CreatedAt:u}, in the future")
                else None

        /// Hides events whose content matches the pattern
        let contentMatches (pattern: Regex) : Rule =
            fun _ event ->
                if pattern.IsMatch event.Content then Some (Hide $"content matches {pattern}") else None


// ============================================================================
// STATE - Pure immutable state types
// ============================================================================
module State =
    open RelayPool

    type ListenerId = ListenerId of Guid

    type Listeners = {
        OnEvent: Map<ListenerId, Uri -> SubscriptionId -> Event -> unit>
        OnNotice: Map<ListenerId, Uri -> string -> unit>
        OnAck: Map<ListenerId, Uri -> EventId -> bool -> string -> unit>
        OnEose: Map<ListenerId, Uri -> string -> unit>
        OnCount: Map<ListenerId, Uri -> SubscriptionId -> int -> unit>
    }

    /// The event a profile, follow list or relay list was read from: when it was made, and its id
    type Stamp = Stamp of createdAt: DateTime * EventId

    /// Complete user metadata: profile, follow list, and relays
    type UserMetadata = {
        Profile: Profile option
        /// The keys of the follow list's "p" tags, as written. Set with `UserMetadata.withFollows`.
        Follows: byte[] list
        /// `Follows` made into public keys, the first time `Contacts` is read: making one checks
        /// that it is a point of the curve, which is slow, and most follow lists are only counted
        /// for the web of trust, which needs no more than the bytes
        FollowedAuthors: Lazy<AuthorId list>
        /// The user's relay list (NIP-65)
        Relays: (Uri * RelayUsage) list
        /// The events `Profile`, `Follows` and `Relays` were read from. Relays may send older
        /// versions: one replaces them only when it replaces their event (`EventStore.replaces`).
        ProfileFrom: Stamp option
        FollowsFrom: Stamp option
        RelaysFrom: Stamp option
    }
    with
        /// The authors the follow list names, those of its keys that are public keys
        member this.Contacts = this.FollowedAuthors.Value

    module UserMetadata =
        let empty =
            { Profile = None; Follows = []; FollowedAuthors = Lazy<_>.CreateFromValue []; Relays = []
              ProfileFrom = None; FollowsFrom = None; RelaysFrom = None }

        let private authorOfKey (key: byte[]) =
            match NBitcoin.Secp256k1.ECXOnlyPubKey.TryCreate key with
            | true, author -> Some (AuthorId author)
            | _ -> None

        /// The user metadata with this follow list
        let withFollows (follows: byte[] list) (user: UserMetadata) =
            { user with Follows = follows; FollowedAuthors = lazy (follows |> List.choose authorOfKey) }

        /// The keys a follow list's "p" tags name, read as bytes, not checked to be public keys
        let followsOf (tags: Tag list) =
            tags
            |> Tag.findByKey "p"
            |> List.filter (fun hex -> hex.Length = 64 && hex |> Seq.forall Uri.IsHexDigit)
            |> List.map Convert.FromHexString

        /// Where the user reads: others publish there to reach them (their inbox)
        let readRelays (user: UserMetadata) =
            user.Relays |> List.choose (function uri, (ReadWrite | ReadOnly) -> Some uri | _ -> None)

        /// Where the user publishes (their outbox)
        let writeRelays (user: UserMetadata) =
            user.Relays |> List.choose (function uri, (ReadWrite | WriteOnly) -> Some uri | _ -> None)

    /// A subscription, who it is for, and the relays it names
    type Subscription = {
        Owner: SubscriptionOwner
        Filters: SubscriptionFilter list
        /// Relays it goes to besides its owner's (see RelayReason.Named): connected for it while
        /// it is open
        Relays: Uri list
    }

    let isOwnedBy (account: AuthorId) (subscription: Subscription) =
        match subscription.Owner with
        | Account owner -> AuthorId.equals owner account
        | Application | NamedRelaysOnly -> false

    /// Whether a relay open for these reasons gets this subscription: as one of its owner's
    /// relays, or as a relay it names
    let receivesSubscription (subId: SubscriptionId) (subscription: Subscription) (reasons: Set<RelayReason>) =
        receives subscription.Owner reasons || reasons.Contains (Named subId)

    type LibraryState = {
        /// Every relay connection, whatever it is open for
        RelayPool: RelayPool
        /// The relays the application asked to connect, by relay key
        ChosenRelays: Map<string, Uri>
        /// The accounts whose relay lists are kept connected
        Accounts: AuthorId list
        /// Events waiting for a relay to connect before they are published on it, by relay key
        PendingPublishes: Map<string, Event list>
        /// Events published on a relay that it has not answered yet, by relay key
        AwaitingOk: Map<string, Set<EventId>>
        /// How many times in a row each relay failed to connect or lost its connection, by relay
        /// key: how long it waits to be tried again (`Update.retryDelay`). Forgotten once a
        /// connection lasts (`Update.steadyAfter`), or once nothing needs the relay.
        RelayFailures: Map<string, int>
        Listeners: Listeners
        Subscriptions: Map<SubscriptionId, Subscription>
        Events: Event list  // Sorted by CreatedAt descending (newer first)
        Users: Map<byte[], UserMetadata>  // User metadata keyed by author pubkey bytes
        EoseReceived: Map<SubscriptionId, Set<string>>  // Track which relays (by URI string) sent EOSE per subscription
        /// The subscriptions relays ended (CLOSED), with what each said, by relay URI string as
        /// EoseReceived. Kept while the relay is connected and gets the subscription: forgotten
        /// when it is sent again, or no longer goes there.
        ClosedByRelay: Map<SubscriptionId, Map<string, string>>
        /// What is done with each event a relay sends: everything is accepted until the
        /// application sets a filter (SetSpamFilter)
        SpamFilter: SpamFilter.SpamFilter
        /// Whether the picture of each profile a relay sends is downloaded into the image folder.
        /// On until the application turns it off (SetProfilePictureDownloads).
        DownloadsProfilePictures: bool
        /// The events the spam filter hid, newest first: at most `SpamFilter.hiddenLimit`
        Hidden: SpamFilter.HiddenEvent list
        /// For each author, by pubkey bytes, how many of the authors the accounts follow follow
        /// them, as the follow lists in `Users` say. Authors no one counts for are left out.
        FollowersAmongFollows: Map<byte[], int>
    }

    let emptyListeners: Listeners = {
        OnEvent = Map.empty
        OnNotice = Map.empty
        OnAck = Map.empty
        OnEose = Map.empty
        OnCount = Map.empty
    }

    let empty (connector: ConnectToRelay) : LibraryState = {
        RelayPool = RelayPool.create connector
        ChosenRelays = Map.empty
        Accounts = []
        PendingPublishes = Map.empty
        AwaitingOk = Map.empty
        RelayFailures = Map.empty
        Listeners = emptyListeners
        Subscriptions = Map.empty
        Events = []
        Users = Map.empty
        EoseReceived = Map.empty
        ClosedByRelay = Map.empty
        SpamFilter = SpamFilter.acceptAll
        DownloadsProfilePictures = true
        Hidden = []
        FollowersAmongFollows = Map.empty
    }

    /// Get or create user metadata for an author
    let getOrCreateUser (authorId: AuthorId) (state: LibraryState) =
        let key = AuthorId.toBytes authorId
        state.Users |> Map.tryFind key |> Option.defaultValue UserMetadata.empty

    /// Update user metadata for an author
    let updateUser (authorId: AuthorId) (updater: UserMetadata -> UserMetadata) (state: LibraryState) =
        let key = AuthorId.toBytes authorId
        let current = getOrCreateUser authorId state
        let updated = updater current
        { state with Users = Map.add key updated state.Users }

    let isAccount (author: AuthorId) (state: LibraryState) =
        state.Accounts |> List.exists (AuthorId.equals author)

    /// The authors the accounts follow, by pubkey bytes
    let followedByAccounts (state: LibraryState) =
        state.Accounts
        |> List.collect (fun account -> (getOrCreateUser account state).Follows)
        |> Set.ofList

    /// Adds `delta` to the count of each author of a follow list, counted once
    let private countFollowers (delta: int) (follows: byte[] list) (counts: Map<byte[], int>) =
        follows
        |> List.distinct
        |> List.fold (fun counts key ->
            match (counts |> Map.tryFind key |> Option.defaultValue 0) + delta with
            | 0 -> Map.remove key counts
            | count -> Map.add key count counts) counts

    /// Counts `FollowersAmongFollows` again from the follow lists in `Users`, for when the
    /// accounts, or who they follow, change
    let countFollowersAmongFollows (state: LibraryState) =
        let counts =
            followedByAccounts state
            |> Seq.fold (fun counts key ->
                let follows = state.Users |> Map.tryFind key |> Option.map _.Follows |> Option.defaultValue []
                countFollowers 1 follows counts) Map.empty
        { state with FollowersAmongFollows = counts }

    // Whether an event replaces the one a record was read from
    let private replacesRecord (event: Event) (from: Stamp option) =
        match from with
        | Some (Stamp (createdAt, id)) -> EventStore.replacesAt (event.CreatedAt, event.Id) (createdAt, id)
        | None -> true

    /// Record what a metadata, contacts or relay-list event says about its author, unless the
    /// author's record was read from a newer one of its kind: relays may send older versions.
    /// Other events, and metadata events whose content does not parse, change nothing.
    let recordUserMetadata (event: Event) (state: LibraryState) =
        let user = getOrCreateUser event.PubKey state
        let stamp = Some (Stamp (event.CreatedAt, event.Id))
        match event.Kind with
        | Kind.Metadata when replacesRecord event user.ProfileFrom ->
            match Thoth.Json.Net.Decode.fromString Profile.Decode.profile event.Content with
            | Ok profile -> updateUser event.PubKey (fun u -> { u with Profile = Some profile; ProfileFrom = stamp }) state
            | Error _ -> state
        | Kind.Contacts when replacesRecord event user.FollowsFrom ->
            let follows = UserMetadata.followsOf event.Tags
            let previous = user.Follows
            let recorded = updateUser event.PubKey (fun u -> { UserMetadata.withFollows follows u with FollowsFrom = stamp }) state
            if isAccount event.PubKey state then
                // Who the accounts follow changed
                countFollowersAmongFollows recorded
            elif (followedByAccounts state).Contains (AuthorId.toBytes event.PubKey) then
                let counts = state.FollowersAmongFollows |> countFollowers -1 previous |> countFollowers 1 follows
                { recorded with FollowersAmongFollows = counts }
            else
                recorded
        | Kind.RelayList when replacesRecord event user.RelaysFrom ->
            let relays = Tag.findRelayList event.Tags
            updateUser event.PubKey (fun u -> { u with Relays = relays; RelaysFrom = stamp }) state
        | _ -> state

    /// Whether `Users` holds what this profile, follow list or relay list says: it is the newest
    /// of its author's that Ndk received, and not an older version a relay sent
    let holdsUserMetadata (event: Event) (state: LibraryState) =
        state.Users
        |> Map.tryFind (AuthorId.toBytes event.PubKey)
        |> Option.bind (fun user ->
            match event.Kind with
            | Kind.Metadata -> user.ProfileFrom
            | Kind.Contacts -> user.FollowsFrom
            | Kind.RelayList -> user.RelaysFrom
            | _ -> None)
        |> Option.exists (fun (Stamp (_, id)) -> EventId.toBytes id = EventId.toBytes event.Id)

    let newListenerId () = ListenerId (Guid.NewGuid())

    /// Insert event in sorted position (newer first = descending by CreatedAt)
    let insertSorted (event: Event) (events: Event list) =
        let rec insert acc = function
            | [] -> List.rev (event :: acc)
            | head :: tail when event.CreatedAt > head.CreatedAt ->
                List.rev acc @ [event] @ (head :: tail)
            | head :: tail ->
                insert (head :: acc) tail
        insert [] events

    /// Who events of this author are for: the author when it is an account, otherwise the application
    let ownerOf (author: AuthorId) (state: LibraryState) =
        if isAccount author state then Account author else Application

    /// Why each relay should be open, by relay key: the application chose it, an account lists
    /// it, a subscription names it, or events wait for it
    let relayReasons (state: LibraryState) : Map<string, Uri * Set<RelayReason>> =
        let add reason (wanted: Map<string, Uri * Set<RelayReason>>) (uri: Uri) =
            let key = relayKey uri
            match Map.tryFind key wanted with
            | Some (known, reasons) -> Map.add key (known, Set.add reason reasons) wanted
            | None -> Map.add key (uri, Set.singleton reason) wanted
        let chosen = state.ChosenRelays |> Map.values |> Seq.fold (add Chosen) Map.empty
        let listed =
            state.Accounts
            |> List.fold (fun wanted account ->
                (getOrCreateUser account state).Relays
                |> List.map fst
                |> List.filter isWebSocket
                |> List.fold (add (AccountRelay (AuthorId.toBytes account))) wanted) chosen
        let named =
            state.Subscriptions
            |> Map.fold (fun wanted subId subscription ->
                subscription.Relays
                |> List.filter isWebSocket
                |> List.fold (add (Named subId)) wanted) listed
        Seq.append (Map.keys state.PendingPublishes) (Map.keys state.AwaitingOk)
        |> Seq.map (fun key -> Uri key)
        |> Seq.fold (add Publishing) named

    /// Check if all connected relays that got a subscription have sent EOSE for it. The relays it
    /// names are waited for while they connect too: they get it once connected. A relay connecting
    /// again after it failed is not: it stopped being waited for when it failed.
    let allRelaysReceivedEose (subId: SubscriptionId) (state: LibraryState) =
        match state.Subscriptions |> Map.tryFind subId with
        | Some subscription ->
            let targetUris =
                state.RelayPool.Relays.Values
                |> Seq.filter (fun relay ->
                    match relay.Status, relay.Client with
                    | Connected, Some _ -> receivesSubscription subId subscription relay.Reasons
                    | Connecting, _ ->
                        relay.Reasons.Contains (Named subId)
                        && not (state.RelayFailures.ContainsKey (relayKey relay.Uri))
                    | _ -> false)
                |> Seq.map (fun relay -> relay.Uri.ToString())
                |> Set.ofSeq
            let eoseUris = state.EoseReceived |> Map.tryFind subId |> Option.defaultValue Set.empty
            not (Set.isEmpty targetUris) && Set.isSubset targetUris eoseUris
        | None ->
            false

    /// Record EOSE from a relay for a subscription
    let recordEose (uri: Uri) (subId: SubscriptionId) (state: LibraryState) =
        let uriStr = uri.ToString()
        let currentSet = state.EoseReceived |> Map.tryFind subId |> Option.defaultValue Set.empty
        let newSet = Set.add uriStr currentSet
        { state with EoseReceived = Map.add subId newSet state.EoseReceived }

    /// Record that a relay ended a subscription (CLOSED), and what it said
    let recordClosed (uri: Uri) (subId: SubscriptionId) (message: string) (state: LibraryState) =
        let closed = state.ClosedByRelay |> Map.tryFind subId |> Option.defaultValue Map.empty
        { state with ClosedByRelay = Map.add subId (Map.add (uri.ToString()) message closed) state.ClosedByRelay }

    /// Whether a relay is connected and gets this subscription
    let private getsNow (subId: SubscriptionId) (subscription: Subscription) (relay: RelayInfo) =
        match relay.Status, relay.Client with
        | Connected, Some _ -> receivesSubscription subId subscription relay.Reasons
        | _ -> false

    /// Forgets what relays said of the subscriptions they no longer get: closed, no longer sent
    /// there, or the relay's connection lost. A relay that gets one again starts anew.
    let forgetClosed (state: LibraryState) =
        if Map.isEmpty state.ClosedByRelay then
            state
        else
            let closedByRelay =
                state.ClosedByRelay
                |> Map.toList
                |> List.choose (fun (subId, relays) ->
                    match state.Subscriptions |> Map.tryFind subId with
                    | Some subscription ->
                        let kept =
                            relays
                            |> Map.filter (fun key _ ->
                                state.RelayPool.Relays |> Map.tryFind key |> Option.exists (getsNow subId subscription))
                        if Map.isEmpty kept then None else Some (subId, kept)
                    | None -> None)
                |> Map.ofList
            { state with ClosedByRelay = closedByRelay }

    /// What a relay did with a subscription it gets
    type SubscriptionProgress =
        /// Nothing yet: it is sending the events it holds
        | Sending
        /// It sent the events it held (EOSE), and sends the new ones as they come
        | Live
        /// It ended the subscription (CLOSED), saying why
        | Closed of reason: string

    /// A subscription a connected relay gets
    type RelaySubscription = {
        Id: SubscriptionId
        Subscription: Subscription
        /// It goes there only because it names the relay (`RelayReason.Named`), as a relay hint,
        /// and not as one of its owner's relays
        Named: bool
        Progress: SubscriptionProgress
    }

    /// The subscriptions a relay gets, in the order of their ids: none while it is not connected
    let subscriptionsOn (uri: Uri) (state: LibraryState) : RelaySubscription list =
        match tryGetRelay uri state.RelayPool with
        | Some relay ->
            let key = relay.Uri.ToString()
            [ for KeyValue (subId, subscription) in state.Subscriptions do
                if getsNow subId subscription relay then
                    let closed = state.ClosedByRelay |> Map.tryFind subId |> Option.bind (Map.tryFind key)
                    let eose = state.EoseReceived |> Map.tryFind subId |> Option.exists (Set.contains key)
                    { Id = subId
                      Subscription = subscription
                      Named = not (receives subscription.Owner relay.Reasons)
                      Progress =
                        match closed with
                        | Some reason -> Closed reason
                        | None when eose -> Live
                        | None -> Sending } ]
        | None -> []


// ============================================================================
// OUTBOX - Where events belong under the outbox model (NIP-65)
// ============================================================================
module Outbox =
    open State

    /// The relays an event should be published to: its author's write relays, and the read
    /// relays of every other author it tags, so it reaches their inbox. Authors whose relay
    /// list is unknown add nothing. A profile or a list (a replaceable kind: a follow list, a
    /// mute list...) goes to its author's write relays only: its "p" tags are not addressed to
    /// those authors, a follow list names hundreds, and a mute list must not reach the muted.
    let publishTargets (users: Map<byte[], UserMetadata>) (event: Event) : Uri list =
        let relaysOf select (author: AuthorId) =
            users
            |> Map.tryFind (AuthorId.toBytes author)
            |> Option.map select
            |> Option.defaultValue []
        let taggedAuthors =
            if Event.isReplaceable event then []
            else
                Tag.findAuthors event.Tags
                |> List.filter (fun author -> not (AuthorId.equals author event.PubKey))
        relaysOf UserMetadata.writeRelays event.PubKey
        @ (taggedAuthors |> List.collect (relaysOf UserMetadata.readRelays))
        |> List.distinctBy RelayPool.relayKey


// ============================================================================
// MESSAGES - All possible state transitions
// ============================================================================
module Msg =
    open State

    type Msg =
        // Relays
        /// Connect a relay and keep it connected until DisconnectFromRelay. A relay that failed is
        /// tried again at once.
        | ConnectToRelay of Uri
        /// Undo ConnectToRelay. The relay stays connected while an account lists it or events wait for it.
        | DisconnectFromRelay of Uri
        | RelayConnected of Uri * RelayClient
        | RelayFailed of Uri * string
        /// The connection of a relay ended, and why: the relay closed it or it broke. Ignored
        /// when the relay no longer has that connection, as when Ndk closed it.
        | RelayDisconnected of Uri * RelayClient * string
        /// Try a failed relay again, unless it failed again since it failed this many times in a
        /// row, or it connected
        | RetryRelay of Uri * failures: int
        /// Try every failed relay that waits to be tried again at once: the network changed, as
        /// it does when a laptop wakes up
        | RetryFailedRelays
        /// A relay still has this connection `steadyAfter` after making it: its failures are forgotten
        | RelayStayedConnected of Uri * RelayClient

        // Accounts
        /// Keep the relays of an account's relay list (NIP-65) connected, following its changes
        | AddAccount of AuthorId
        /// Undo AddAccount: the account's subscriptions are closed, and relays nothing else needs too
        | RemoveAccount of AuthorId

        // Relay messages received
        | RelayMessageReceived of Uri * RelayMessage
        | EventReceived of Uri * SubscriptionId * Event

        // Subscriptions
        /// Subscribe on the relays the owner's subscriptions go to (see SubscriptionOwner), and on
        /// each one that connects later. The filters are sent as given. A subscription with the
        /// same id is replaced.
        | Subscribe of RelayPool.SubscriptionOwner * SubscriptionId * SubscriptionFilter list
        /// Like Subscribe, and also on these relays, connected for it until it is closed (see
        /// RelayReason.Named). A relay hint of a NIP-19 entity, for example.
        | SubscribeOn of RelayPool.SubscriptionOwner * SubscriptionId * Uri list * SubscriptionFilter list
        | Unsubscribe of SubscriptionId

        // Publishing
        /// Publish an event on the relays the subscriptions of its author go to: the relays the
        /// application chose, and the author's relays when the author is an account
        | Publish of Event
        /// Publish an event on the given relays, connecting the ones that are not connected
        /// until they answer. The event is kept like one received from a relay.
        | PublishTo of Uri list * Event
        /// A relay did not answer an event in time
        | PublishTimedOut of Uri * EventId

        // Spam
        /// Judge with this filter the events relays send from now on, and the hidden ones again.
        /// Events accepted already are not judged again.
        | SetSpamFilter of SpamFilter.SpamFilter

        // Pictures
        /// Download, or not, the picture of each profile relays send from now on
        | SetProfilePictureDownloads of bool

        // Listeners
        | AddEventListener of ListenerId * (Uri -> SubscriptionId -> Event -> unit)
        | AddNoticeListener of ListenerId * (Uri -> string -> unit)
        | AddAckListener of ListenerId * (Uri -> EventId -> bool -> string -> unit)
        | AddEoseListener of ListenerId * (Uri -> string -> unit)
        | AddCountListener of ListenerId * (Uri -> SubscriptionId -> int -> unit)
        | RemoveEventListener of ListenerId
        | RemoveNoticeListener of ListenerId
        | RemoveAckListener of ListenerId
        | RemoveEoseListener of ListenerId
        | RemoveCountListener of ListenerId

        // Data fetching workflow
        | FetchContactProfiles of account: AuthorId  // Phase 1: After user-metadata EOSE, fetch profiles from contacts
        | FetchUnknownAuthorProfiles        // Phase 2: After user-events EOSE, fetch profiles we don't have
        | FetchRelatedEvents                // Phase 3: Fetch replies, references, reposts, reactions


// ============================================================================
// EFFECTS - Side effects to be executed
// ============================================================================
module Effect =
    open State

    type Effect =
        | NoEffect
        | ConnectToRelayEffect of Uri
        | DisconnectFromRelayEffect of Uri * RelayClient
        | StartListeningEffect of Uri * RelayClient
        | PublishToRelayEffect of RelayClient * Event
        | SubscribeOnRelayEffect of RelayClient * SubscriptionId * SubscriptionFilter list
        | UnsubscribeOnRelayEffect of RelayClient * SubscriptionId
        | NotifyEventListeners of Uri * SubscriptionId * Event * Map<ListenerId, (Uri -> SubscriptionId -> Event -> unit)>
        | NotifyNoticeListeners of Uri * string * Map<ListenerId, (Uri -> string -> unit)>
        | NotifyAckListeners of Uri * EventId * bool * string * Map<ListenerId, (Uri -> EventId -> bool -> string -> unit)>
        | NotifyEoseListeners of Uri * string * Map<ListenerId, (Uri -> string -> unit)>
        | NotifyCountListeners of Uri * SubscriptionId * int * Map<ListenerId, (Uri -> SubscriptionId -> int -> unit)>
        /// Pure effect: all relays have sent EOSE for this subscription
        | AllEoseReceived of SubscriptionId
        /// Pure effect: relay closed a subscription
        | SubscriptionClosed of Uri * SubscriptionId * string
        /// Persist event to disk cache
        | PersistEvent of Event
        /// Record an event as seen, so relays sending it are ignored
        | MarkSeen of Uri * EventId
        /// Undo the mark an event got when a relay sent it, so the next relay that sends it is heard
        | ForgetSeen of EventId
        | DispatchMsg of Msg.Msg
        | DispatchAfter of TimeSpan * Msg.Msg
        | FetchProfileImageEffect of AuthorId * string * string  // author, picture URL, profile name
        | Batch of Effect list


// ============================================================================
// UPDATE - Pure state transition function
// ============================================================================
module Update =
    open State
    open Msg
    open Effect
    open RelayPool

    /// How long a relay has to answer an event published on it
    let okTimeout = TimeSpan.FromSeconds 10.0

    /// Where the events this library publishes are recorded as seen
    let publishedUri = Uri "local://published"

    /// How long a relay waits to be tried again after failing this many times in a row: a
    /// second, doubled at each failure, up to a minute
    let retryDelay (failures: int) =
        TimeSpan.FromSeconds (min 60.0 (2.0 ** float (max 0 (failures - 1))))

    /// How long a connection has to last for its relay's failures to be forgotten. A relay that
    /// takes connections and drops them at once is not tried again every second.
    let steadyAfter = TimeSpan.FromSeconds 30.0

    /// The subscriptions a connected relay starts or stops getting when the reasons it is open
    /// change from `before` to `after`
    let private subscriptionChanges (client: RelayClient) (before: Set<RelayReason>) (after: Set<RelayReason>) (state: LibraryState) =
        [ for KeyValue (subId, subscription) in state.Subscriptions do
            match receivesSubscription subId subscription before, receivesSubscription subId subscription after with
            | false, true -> SubscribeOnRelayEffect (client, subId, subscription.Filters)
            | true, false -> UnsubscribeOnRelayEffect (client, subId)
            | _ -> () ]

    /// Closes subscriptions on the connected relays that got them
    let private closeSubscriptions (subscriptions: Map<SubscriptionId, Subscription>) (state: LibraryState) =
        [ for KeyValue (subId, subscription) in subscriptions do
            for relay in state.RelayPool.Relays.Values do
                match relay.Status, relay.Client with
                | Connected, Some client when receivesSubscription subId subscription relay.Reasons ->
                    UnsubscribeOnRelayEffect (client, subId)
                | _ -> () ]

    /// Subscribes on the connected relays the owner's subscriptions go to. The relays it names
    /// get it once `reconcile` has connected them, or given them the reason. A subscription with
    /// the same id is replaced: it is closed on the relays the new one does not go to.
    let private subscribe (owner: SubscriptionOwner) (subId: SubscriptionId) (relays: Uri list) (filters: SubscriptionFilter list) (state: LibraryState) =
        let previous = state.Subscriptions |> Map.tryFind subId
        let subscription = { Owner = owner; Filters = filters; Relays = relays }
        let effects =
            [ for relay in state.RelayPool.Relays.Values do
                match relay.Status, relay.Client with
                | Connected, Some client ->
                    if receivesSubscription subId subscription relay.Reasons then
                        SubscribeOnRelayEffect (client, subId, filters)
                    elif previous |> Option.exists (fun old -> receivesSubscription subId old relay.Reasons) then
                        UnsubscribeOnRelayEffect (client, subId)
                | _ -> () ]
        // Sent again: what relays said of the one it replaces is forgotten
        { state with
            Subscriptions = Map.add subId subscription state.Subscriptions
            EoseReceived = Map.remove subId state.EoseReceived
            ClosedByRelay = Map.remove subId state.ClosedByRelay },
        effects

    /// Sends an event on a connected relay, which then has `okTimeout` to answer it
    let private sendOn (uri: Uri) (client: RelayClient) (event: Event) (state: LibraryState) =
        let key = relayKey uri
        let awaiting = state.AwaitingOk |> Map.tryFind key |> Option.defaultValue Set.empty
        { state with AwaitingOk = Map.add key (Set.add event.Id awaiting) state.AwaitingOk },
        [ PublishToRelayEffect (client, event); DispatchAfter (okTimeout, PublishTimedOut (uri, event.Id)) ]

    /// Publishes an event on one relay: at once when it is connected, otherwise once it connects.
    /// The event waiting for the relay is what gets it connected (see `reconcile`).
    let private publishOn (event: Event) (state: LibraryState) (uri: Uri) =
        match tryGetRelay uri state.RelayPool with
        | Some { Status = Connected; Client = Some client } ->
            sendOn uri client event state
        | relay ->
            let key = relayKey uri
            let pending = state.PendingPublishes |> Map.tryFind key |> Option.defaultValue []
            let withPending = { state with PendingPublishes = Map.add key (pending @ [event]) state.PendingPublishes }
            match relay with
            // Removed, so it is connected again
            | Some { Status = Failed _ } -> { withPending with RelayPool = removeRelay uri state.RelayPool }, []
            | _ -> withPending, []

    /// Publishes an event on the given relays. It is kept like an event received from a relay:
    /// stored, and ignored when relays send it back.
    let private publishTo (uris: Uri list) (event: Event) (state: LibraryState) =
        let isKnown = state.Events |> List.exists (fun e -> EventId.toBytes e.Id = EventId.toBytes event.Id)
        let withEvent, recordEffects =
            if isKnown then state, []
            else
                recordUserMetadata event { state with Events = insertSorted event state.Events },
                [ MarkSeen (publishedUri, event.Id); PersistEvent event ]
        uris
        |> List.filter isWebSocket
        |> List.distinctBy relayKey
        |> List.fold (fun (s, effects) uri ->
            let s', more = publishOn event s uri
            s', effects @ more) (withEvent, recordEffects)

    /// Publishes the events waiting for a relay that just connected
    let private publishPending (uri: Uri) (client: RelayClient) (state: LibraryState) =
        let key = relayKey uri
        let pending = state.PendingPublishes |> Map.tryFind key |> Option.defaultValue []
        pending
        |> List.fold (fun (s, effects) event ->
            let s', more = sendOn uri client event s
            s', effects @ more) ({ state with PendingPublishes = Map.remove key state.PendingPublishes }, [])

    /// Tells the ack listeners that the events waiting for a relay will not be published on it
    let private failPending (uri: Uri) (reason: string) (state: LibraryState) =
        let key = relayKey uri
        let pending = state.PendingPublishes |> Map.tryFind key |> Option.defaultValue []
        { state with PendingPublishes = Map.remove key state.PendingPublishes },
        pending |> List.map (fun event -> NotifyAckListeners (uri, event.Id, false, reason, state.Listeners.OnAck))

    /// The subscriptions every relay they wait for has answered in `after` and not in `before`:
    /// the relays that failed in between are no longer waited for
    let private newlyAnswered (before: LibraryState) (after: LibraryState) =
        [ for subId in after.Subscriptions.Keys do
            if allRelaysReceivedEose subId after && not (allRelaysReceivedEose subId before) then
                AllEoseReceived subId ]

    /// Marks a relay failed: it could not connect, or lost its connection. The subscriptions that
    /// waited for it have every answer they will get. A relay the application chose or an
    /// account lists (`keepsTrying`) is tried again after `retryDelay`.
    let private failRelay (uri: Uri) (error: string) (state: LibraryState) =
        let key = relayKey uri
        let failures = (state.RelayFailures |> Map.tryFind key |> Option.defaultValue 0) + 1
        let failed =
            { state with
                RelayPool = updateRelayStatus uri (Failed error) None state.RelayPool
                RelayFailures = Map.add key failures state.RelayFailures }
        let retry =
            match tryGetRelay uri state.RelayPool with
            | Some relay when keepsTrying relay.Reasons -> [ DispatchAfter (retryDelay failures, RetryRelay (uri, failures)) ]
            | _ -> []
        failed, newlyAnswered state failed @ retry

    /// Whether a relay holds this connection
    let private holds (client: RelayClient) (relay: RelayInfo) =
        relay.Client |> Option.exists (fun held -> obj.ReferenceEquals (held, client))

    /// A relay answered an event, or ran out of time to. None when the relay was not awaiting that event.
    let private stopAwaiting (uri: Uri) (eventId: EventId) (state: LibraryState) =
        let key = relayKey uri
        match state.AwaitingOk |> Map.tryFind key with
        | Some awaiting when Set.contains eventId awaiting ->
            let remaining = Set.remove eventId awaiting
            let awaitingOk =
                if Set.isEmpty remaining then Map.remove key state.AwaitingOk
                else Map.add key remaining state.AwaitingOk
            Some { state with AwaitingOk = awaitingOk }
        | _ -> None

    /// Brings the pool in line with why each relay should be open (`relayReasons`): connects the
    /// relays that should be open and are not in the pool, closes the ones left without a reason,
    /// and sends or closes the subscriptions of relays that start or stop reading. A relay still
    /// connecting is left to finish: it is closed once it connects if nothing needs it then.
    let private reconcile (state: LibraryState) : LibraryState * Effect list =
        let wanted = relayReasons state
        let reasonsFor key = wanted |> Map.tryFind key |> Option.map snd |> Option.defaultValue Set.empty
        let held, heldEffects =
            state.RelayPool.Relays
            |> Map.fold (fun (pool, effects) key relay ->
                let reasons = reasonsFor key
                match relay.Status, relay.Client with
                | Connected, Some client when Set.isEmpty reasons ->
                    removeRelay relay.Uri pool, effects @ [ DisconnectFromRelayEffect (relay.Uri, client) ]
                | Failed _, _ when Set.isEmpty reasons ->
                    removeRelay relay.Uri pool, effects
                | _ when reasons = relay.Reasons ->
                    pool, effects
                | Connected, Some client ->
                    let subscriptionEffects = subscriptionChanges client relay.Reasons reasons state
                    setReasons relay.Uri reasons pool, effects @ subscriptionEffects
                | _ ->
                    setReasons relay.Uri reasons pool, effects) (state.RelayPool, [])
        let finalPool, connectEffects =
            wanted
            |> Map.fold (fun (pool, effects) key (uri, reasons) ->
                if Map.containsKey key pool.Relays then
                    pool, effects
                else
                    addRelay uri Connecting None pool |> setReasons uri reasons,
                    effects @ [ ConnectToRelayEffect uri ]) (held, [])
        // The failures of a relay nothing needs are forgotten
        let failures =
            if Map.isEmpty state.RelayFailures then state.RelayFailures
            else state.RelayFailures |> Map.filter (fun key _ -> finalPool.Relays.ContainsKey key)
        { state with RelayPool = finalPool; RelayFailures = failures }, heldEffects @ connectEffects

    /// Whether a subscription asks for an event by its id or its author
    let private asksFor (event: Event) (subscription: Subscription) =
        let id = EventId.toBytes event.Id
        let author = AuthorId.toBytes event.PubKey
        subscription.Filters
        |> List.exists (fun filter ->
            filter.Ids |> List.exists (fun asked -> EventId.toBytes asked = id)
            || filter.Authors |> List.exists (fun asked -> AuthorId.toBytes asked = author))

    /// What the spam filter says of an event, wherever it came from. The accounts' events are
    /// accepted without asking it. A filter that fails hides the event.
    let private verdictOf (uri: Uri) (subId: SubscriptionId) (event: Event) (state: LibraryState) =
        if isAccount event.PubKey state then
            SpamFilter.Accept
        else
            let context : SpamFilter.FilterContext = {
                Relay = uri
                SubscriptionId = subId
                Accounts = state.Accounts
                FollowsOf = fun author -> (getOrCreateUser author state).Contacts
                FollowersAmongFollows = fun author ->
                    state.FollowersAmongFollows |> Map.tryFind (AuthorId.toBytes author) |> Option.defaultValue 0
            }
            try state.SpamFilter context event
            with ex -> SpamFilter.Hide $"the spam filter failed: {ex.Message}"

    /// What the spam filter says of an event a relay sent. Events the subscription asks for by
    /// id or author are accepted without asking it: what the application asked for by name is
    /// never spam.
    let private judge (uri: Uri) (subId: SubscriptionId) (event: Event) (state: LibraryState) =
        let asked = state.Subscriptions |> Map.tryFind subId |> Option.exists (asksFor event)
        if not (isWebSocket uri) || asked then SpamFilter.Accept
        else verdictOf uri subId event state

    /// Where `judgeHeld` says the events it judges come from
    let heldUri = Uri "local://held"

    /// What the spam filter says now of an event Ndk holds, as if a relay sent it on a
    /// subscription that does not ask for it by id or author. Events loaded from the store were
    /// judged when they arrived, by the filter of that time if there was one, and relays sending
    /// them again are ignored: an application showing them can judge them again with this.
    let judgeHeld (event: Event) (state: LibraryState) =
        verdictOf heldUri "" event state

    /// Keeps an event the filter hid, in place of an earlier copy of it
    let private hide (hidden: SpamFilter.HiddenEvent) (state: LibraryState) =
        let id = EventId.toBytes hidden.Event.Id
        let others = state.Hidden |> List.filter (fun h -> EventId.toBytes h.Event.Id <> id)
        { state with Hidden = hidden :: others |> List.truncate SpamFilter.hiddenLimit }

    /// Keeps an event a relay sent, records what it says of its author and passes it on
    let private receive (uri: Uri) (subId: SubscriptionId) (event: Event) (state: LibraryState) =
        // Add event to sorted list (newer first)
        let newEvents = insertSorted event state.Events

        // Update user metadata based on event kind. A new relay list of an account changes
        // the relays kept open for it.
        let newState = recordUserMetadata event { state with Events = newEvents }

        // Fetch the profile picture of a metadata event
        let imageFetchEffect =
            match event.Kind with
            | Kind.Metadata when state.DownloadsProfilePictures ->
                (getOrCreateUser event.PubKey newState).Profile
                |> Option.filter (fun profile -> not (String.IsNullOrEmpty profile.Picture))
                |> Option.map (fun profile ->
                    let name = if String.IsNullOrEmpty profile.Name then "unknown" else profile.Name
                    FetchProfileImageEffect (event.PubKey, profile.Picture, name))
            | _ -> None

        let notifyEffect = NotifyEventListeners (uri, subId, event, state.Listeners.OnEvent)
        // Only persist events from real relays (not from cache reload)
        let persistEffect =
            if isWebSocket uri then Some (PersistEvent event)
            else None
        let effects =
            notifyEffect :: (imageFetchEffect |> Option.toList) @ (persistEffect |> Option.toList)
        newState, effects

    let private step (msg: Msg) (state: LibraryState) : LibraryState * Effect list =
        match msg with
        // ---- Relays ----
        | ConnectToRelay uri ->
            // A relay that failed is removed, so it is connected again
            let pool =
                match tryGetRelay uri state.RelayPool with
                | Some { Status = Failed _ } -> removeRelay uri state.RelayPool
                | _ -> state.RelayPool
            { state with RelayPool = pool; ChosenRelays = Map.add (relayKey uri) uri state.ChosenRelays }, []

        | DisconnectFromRelay uri ->
            { state with ChosenRelays = Map.remove (relayKey uri) state.ChosenRelays }, []

        | RelayConnected (uri, client) ->
            match tryGetRelay uri state.RelayPool with
            | Some ({ Status = Connecting } as relay) when not relay.Reasons.IsEmpty ->
                let connected = { state with RelayPool = updateRelayStatus uri Connected (Some client) state.RelayPool }
                // The subscriptions its reasons call for: none when it is open only to publish
                let subscriptionEffects = subscriptionChanges client Set.empty relay.Reasons state
                let finalState, publishEffects = publishPending uri client connected
                // A relay that failed before forgets it once this connection lasts
                let steady =
                    if state.RelayFailures.ContainsKey (relayKey uri) then
                        [ DispatchAfter (steadyAfter, RelayStayedConnected (uri, client)) ]
                    else []
                finalState, StartListeningEffect (uri, client) :: subscriptionEffects @ publishEffects @ steady
            | relay ->
                // Nothing needs the relay anymore: the connection is closed again
                let pool =
                    match relay with
                    | Some { Status = Connecting } -> removeRelay uri state.RelayPool
                    | _ -> state.RelayPool
                { state with RelayPool = pool }, [ DisconnectFromRelayEffect (uri, client) ]

        | RelayFailed (uri, error) ->
            match tryGetRelay uri state.RelayPool with
            | Some { Status = Connecting } ->
                let failed, effects = failRelay uri error state
                let finalState, refusals = failPending uri $"could not connect: {error}" failed
                finalState, refusals @ effects
            | _ ->
                state, []

        | RelayDisconnected (uri, client, reason) ->
            match tryGetRelay uri state.RelayPool with
            | Some ({ Status = Connected } as relay) when holds client relay ->
                let error = $"connection lost: {reason}"
                // The events it had not answered will not be answered
                let key = relayKey uri
                let unanswered = state.AwaitingOk |> Map.tryFind key |> Option.defaultValue Set.empty
                let refusals = [ for eventId in unanswered -> NotifyAckListeners (uri, eventId, false, error, state.Listeners.OnAck) ]
                let failed, effects = failRelay uri error { state with AwaitingOk = Map.remove key state.AwaitingOk }
                failed, refusals @ effects
            | _ ->
                // A connection Ndk closed, or that another one replaced
                state, []

        | RetryRelay (uri, failures) ->
            match tryGetRelay uri state.RelayPool with
            | Some { Status = Failed _ } when state.RelayFailures |> Map.tryFind (relayKey uri) = Some failures ->
                // Removed, so that `reconcile` connects it again if it is still needed
                { state with RelayPool = removeRelay uri state.RelayPool }, []
            | _ ->
                state, []

        | RetryFailedRelays ->
            let waiting =
                state.RelayPool.Relays.Values
                |> Seq.filter (fun relay ->
                    match relay.Status with
                    | Failed _ -> keepsTrying relay.Reasons
                    | Connecting | Connected -> false)
                |> Seq.map _.Uri
                |> Seq.toList
            // Removed, so that `reconcile` connects them again
            { state with RelayPool = waiting |> List.fold (fun pool uri -> removeRelay uri pool) state.RelayPool }, []

        | RelayStayedConnected (uri, client) ->
            match tryGetRelay uri state.RelayPool with
            | Some ({ Status = Connected } as relay) when holds client relay ->
                { state with RelayFailures = Map.remove (relayKey uri) state.RelayFailures }, []
            | _ ->
                state, []

        // ---- Accounts ----
        | AddAccount account ->
            if isAccount account state then state, []
            else countFollowersAmongFollows { state with Accounts = state.Accounts @ [account] }, []

        | RemoveAccount account ->
            let owned, others = state.Subscriptions |> Map.partition (fun _ subscription -> isOwnedBy account subscription)
            countFollowersAmongFollows
                { state with
                    Accounts = state.Accounts |> List.filter (AuthorId.equals account >> not)
                    Subscriptions = others },
            closeSubscriptions owned state

        // ---- Relay Messages ----
        | RelayMessageReceived (uri, relayMsg) ->
            match relayMsg with
            | RMEvent (subId, event) ->
                let effect = NotifyEventListeners (uri, subId, event, state.Listeners.OnEvent)
                state, [effect]

            | RMNotice message ->
                let effect = NotifyNoticeListeners (uri, message, state.Listeners.OnNotice)
                state, [effect]

            | RMACK (eventId, success, message) ->
                let effect = NotifyAckListeners (uri, eventId, success, message, state.Listeners.OnAck)
                stopAwaiting uri eventId state |> Option.defaultValue state, [effect]

            | RMEOSE subId ->
                // Record this EOSE and check if all relays have sent EOSE
                let stateWithEose = recordEose uri subId state
                let notifyEffect = NotifyEoseListeners (uri, subId, state.Listeners.OnEose)

                // Check if all relays have sent EOSE for this subscription
                let allEose = allRelaysReceivedEose subId stateWithEose

                let effects =
                    if allEose then
                        [notifyEffect; AllEoseReceived subId]
                    else
                        [notifyEffect]

                stateWithEose, effects

            | RMCount (subId, count) ->
                let effect = NotifyCountListeners (uri, subId, count, state.Listeners.OnCount)
                state, [effect]

            | RMClosed (subId, message) ->
                // Relay closed the subscription - treat as EOSE for workflow purposes
                // (some relays send CLOSE instead of EOSE)

                // Record as EOSE and check if all relays are done
                let stateWithEose = recordEose uri subId state |> recordClosed uri subId message
                let allEose = allRelaysReceivedEose subId stateWithEose

                let closedEffect = SubscriptionClosed (uri, subId, message)
                let effects =
                    if allEose then [closedEffect; AllEoseReceived subId]
                    else [closedEffect]

                stateWithEose, effects

        | EventReceived (uri, subId, event) ->
            // An event filtered out is not marked seen: when a subscription asks for it by id
            // later, the relays that send it again are heard, and it is accepted
            match judge uri subId event state with
            | SpamFilter.Accept ->
                receive uri subId event state
            | SpamFilter.Hide reason ->
                hide { Relay = uri; SubscriptionId = subId; Event = event; Reason = reason } state,
                [ ForgetSeen event.Id ]
            | SpamFilter.Drop _ ->
                state, [ ForgetSeen event.Id ]

        // ---- Subscriptions ----
        | Subscribe (owner, subId, filters) ->
            subscribe owner subId [] filters state

        | SubscribeOn (owner, subId, relays, filters) ->
            subscribe owner subId relays filters state

        | Unsubscribe subId ->
            let closed = state.Subscriptions |> Map.filter (fun id _ -> id = subId)
            { state with Subscriptions = Map.remove subId state.Subscriptions },
            closeSubscriptions closed state

        // ---- Publishing ----
        | Publish event ->
            let owner = ownerOf event.PubKey state
            let relays =
                state.RelayPool.Relays
                |> Map.values
                |> Seq.filter (fun relay ->
                    match relay.Status with
                    | Connected | Connecting -> receives owner relay.Reasons
                    | Failed _ -> false)
                |> Seq.map _.Uri
                |> Seq.toList
            publishTo relays event state

        | PublishTo (uris, event) ->
            publishTo uris event state

        | PublishTimedOut (uri, eventId) ->
            match stopAwaiting uri eventId state with
            | Some newState ->
                let reason = "timed out: the relay did not answer"
                newState, [ NotifyAckListeners (uri, eventId, false, reason, state.Listeners.OnAck) ]
            | None ->
                state, []

        // ---- Spam ----
        | SetSpamFilter filter ->
            { state with SpamFilter = filter }, []

        // ---- Pictures ----
        | SetProfilePictureDownloads on ->
            { state with DownloadsProfilePictures = on }, []

        // ---- Listeners ----
        | AddEventListener (id, listener) ->
            let newListeners = { state.Listeners with OnEvent = Map.add id listener state.Listeners.OnEvent }
            { state with Listeners = newListeners }, []

        | AddNoticeListener (id, listener) ->
            let newListeners = { state.Listeners with OnNotice = Map.add id listener state.Listeners.OnNotice }
            { state with Listeners = newListeners }, []

        | AddAckListener (id, listener) ->
            let newListeners = { state.Listeners with OnAck = Map.add id listener state.Listeners.OnAck }
            { state with Listeners = newListeners }, []

        | AddEoseListener (id, listener) ->
            let newListeners = { state.Listeners with OnEose = Map.add id listener state.Listeners.OnEose }
            { state with Listeners = newListeners }, []

        | AddCountListener (id, listener) ->
            let newListeners = { state.Listeners with OnCount = Map.add id listener state.Listeners.OnCount }
            { state with Listeners = newListeners }, []

        | RemoveEventListener id ->
            let newListeners = { state.Listeners with OnEvent = Map.remove id state.Listeners.OnEvent }
            { state with Listeners = newListeners }, []

        | RemoveNoticeListener id ->
            let newListeners = { state.Listeners with OnNotice = Map.remove id state.Listeners.OnNotice }
            { state with Listeners = newListeners }, []

        | RemoveAckListener id ->
            let newListeners = { state.Listeners with OnAck = Map.remove id state.Listeners.OnAck }
            { state with Listeners = newListeners }, []

        | RemoveEoseListener id ->
            let newListeners = { state.Listeners with OnEose = Map.remove id state.Listeners.OnEose }
            { state with Listeners = newListeners }, []

        | RemoveCountListener id ->
            let newListeners = { state.Listeners with OnCount = Map.remove id state.Listeners.OnCount }
            { state with Listeners = newListeners }, []

        // ---- Data Fetching Workflow ----

        // Phase 1: After user-metadata EOSE, fetch profiles and relay lists for the account's
        // contacts we don't have
        | FetchContactProfiles account ->
            // The account and the authors it follows, without those we already have
            let unknownAuthors =
                account :: (getOrCreateUser account state).Contacts
                |> List.distinctBy AuthorId.toBytes
                |> List.filter (fun authorId ->
                    let key = AuthorId.toBytes authorId
                    not (Map.containsKey key state.Users))

            match unknownAuthors with
            | [] -> state, []
            | authors ->
                // Fetch profile and relay list (not contacts) for each author
                let metadataFilter =
                    Filter.all
                    |> Filter.kinds [Kind.Metadata; Kind.RelayList]
                    |> Filter.authors authors

                subscribe (Account account) "profiles" [] [metadataFilter] state

        // Phase 2: After user-events EOSE, fetch metadata for authors we don't have yet
        | FetchUnknownAuthorProfiles ->
            // Collect all unique authors from text notes that we don't have
            let unknownAuthors =
                state.Events
                |> List.filter (fun e -> e.Kind = Kind.Text)
                |> List.map (fun e -> e.PubKey)
                |> List.distinct
                |> List.filter (fun authorId ->
                    let key = AuthorId.toBytes authorId
                    not (Map.containsKey key state.Users))

            match unknownAuthors with
            | [] ->
                // All profiles known, proceed to fetch related events
                state, [DispatchMsg FetchRelatedEvents]
            | authors ->
                // Fetch profile and relay list (not contacts) for each author
                let metadataFilter =
                    Filter.all
                    |> Filter.kinds [Kind.Metadata; Kind.RelayList]
                    |> Filter.authors authors

                subscribe Application "profiles" [] [metadataFilter] state

        // Phase 3: Fetch replies, referenced events, reposts, and reactions
        | FetchRelatedEvents ->
            // Collect all note IDs from user's text events
            let noteIds =
                state.Events
                |> List.filter (fun e -> e.Kind = Kind.Text)
                |> List.map (fun e -> e.Id)

            // Collect referenced event IDs from tags, excluding events we already have
            let knownEventIds = state.Events |> List.map (fun e -> e.Id) |> Set.ofList
            let referencedEventIds =
                state.Events
                |> List.filter (fun e -> e.Kind = Kind.Text)
                |> List.collect (fun e -> Tag.findEvents e.Tags)
                |> List.filter (fun eid -> not (Set.contains eid knownEventIds))
                |> List.distinct

            // Collect referenced author IDs from tags (those we don't have metadata for)
            let referencedAuthors =
                state.Events
                |> List.filter (fun e -> e.Kind = Kind.Text)
                |> List.collect (fun e -> Tag.findAuthors e.Tags)
                |> List.distinct
                |> List.filter (fun authorId ->
                    let key = AuthorId.toBytes authorId
                    not (Map.containsKey key state.Users))

            match noteIds with
            | [] -> state, []
            | _ ->
                // Filter for events that reference our notes (replies, reposts, reactions)
                let repliesFilter =
                    Some (Filter.all
                        |> Filter.kinds [Kind.Text; Kind.Repost; Kind.Reaction]
                        |> Filter.events noteIds)

                // Filter for events we reference (parent notes) - only if we have unknown references
                let referencedFilter =
                    if List.isEmpty referencedEventIds then None
                    else Some (Filter.all |> Filter.kinds [Kind.Text] |> Filter.ids referencedEventIds)

                // Filter for metadata of referenced authors (profile + relay list, not contacts)
                let profilesFilter =
                    if List.isEmpty referencedAuthors then None
                    else Some (Filter.all |> Filter.kinds [Kind.Metadata; Kind.RelayList] |> Filter.authors referencedAuthors)

                let filters =
                    [repliesFilter; referencedFilter; profilesFilter]
                    |> List.choose id

                subscribe Application "related" [] filters state

    /// Judges the hidden events again when what the filter goes by changed: the filter, the
    /// accounts or their web of trust (a follow list arrived). Those it accepts now are received
    /// as if they had just arrived, oldest first, and marked seen again; those it drops are
    /// forgotten. A note hidden because the follow lists were not in yet shows up once they are.
    let private judgeHiddenAgain (before: LibraryState) (state: LibraryState) =
        let changed =
            not (obj.ReferenceEquals (before.SpamFilter, state.SpamFilter))
            || not (obj.ReferenceEquals (before.Accounts, state.Accounts))
            || not (obj.ReferenceEquals (before.FollowersAmongFollows, state.FollowersAmongFollows))
        if not changed || List.isEmpty state.Hidden then
            state, []
        else
            let verdicts =
                state.Hidden |> List.map (fun hidden -> hidden, judge hidden.Relay hidden.SubscriptionId hidden.Event state)
            let stillHidden =
                verdicts |> List.choose (function hidden, SpamFilter.Hide reason -> Some { hidden with Reason = reason } | _ -> None)
            let accepted =
                verdicts |> List.choose (function hidden, SpamFilter.Accept -> Some hidden | _ -> None) |> List.rev
            accepted
            |> List.fold (fun (s, effects) hidden ->
                let received, more = receive hidden.Relay hidden.SubscriptionId hidden.Event s
                received, effects @ MarkSeen (hidden.Relay, hidden.Event.Id) :: more)
                ({ state with Hidden = stillHidden }, [])

    /// Pure function: (State, Msg) -> (State, Effect list). After every message the hidden
    /// events are judged again if what the filter goes by changed, the pool is brought in line
    /// with why each relay should be open, and what relays said of the subscriptions they no
    /// longer get is forgotten.
    let update (msg: Msg) (state: LibraryState) : LibraryState * Effect list =
        let newState, effects = step msg state
        let judged, releaseEffects = judgeHiddenAgain state newState
        let reconciled, poolEffects = reconcile judged
        forgetClosed reconciled, effects @ releaseEffects @ poolEffects


// ============================================================================
// EFFECT EXECUTOR - Impure function that runs effects
// ============================================================================
module EffectExecutor =
    open State
    open Msg
    open Effect
    open RelayPool

    /// Execute all listeners in parallel, catching errors per-listener
    let notifyParallel (listeners: Map<'k, 'listener>) (invoke: 'listener -> unit) =
        listeners
        |> Map.toSeq
        |> Seq.map (fun (_, listener) -> async {
            try invoke listener
            with ex -> Console.Error.WriteLine($"Listener error: {ex.Message}")
        })
        |> Async.Parallel
        |> Async.Ignore

    /// Why a connection broke, from what listening on it raised. The socket gives up on a relay
    /// that does not answer its pings (`Client.keepAliveTimeout`) by cancelling what it was
    /// reading, which says only "A task was canceled".
    let rec listeningError (ex: exn) =
        match ex with
        | :? AggregateException as aggregate ->
            match aggregate.InnerException with
            | null -> aggregate.Message
            | inner -> listeningError inner
        | :? OperationCanceledException -> "the relay stopped answering"
        | _ -> ex.Message

    /// Execute a single effect
    let rec executeEffect
        (seenEvents: SeenEvents.SeenEvents)
        (imageCache: ImageCache.ImageCache)
        (eventStore: EventStore.EventStore)
        (cancellationToken: CancellationToken)
        (dispatch: Msg -> unit)
        (connector: ConnectToRelay)
        (onAllEose: SubscriptionId -> unit)
        (onSubscriptionClosed: Uri -> SubscriptionId -> string -> unit)
        (effect: Effect)
        : Async<unit> =

        async {
            match effect with
            | NoEffect -> ()

            | ConnectToRelayEffect uri ->
                try
                    let! client = connector uri cancellationToken
                    dispatch (RelayConnected (uri, client))
                with ex ->
                    // The innermost: a failed connection comes wrapped, as "One or more errors occurred. (...)"
                    dispatch (RelayFailed (uri, ex.GetBaseException().Message))

            | DisconnectFromRelayEffect (_, client) ->
                try
                    do! client.disconnect ()
                with _ -> ()

            | StartListeningEffect (uri, client) ->
                let messageHandler (result: Result<RelayMessage, string>) =
                    match result with
                    | Ok msg ->
                        match msg with
                        | RMEvent (subId, event) ->
                            if SeenEvents.tryAdd uri event.Id seenEvents then
                                dispatch (EventReceived (uri, subId, event))
                        | _ ->
                            dispatch (RelayMessageReceived (uri, msg))
                    | Error err ->
                        Console.Error.WriteLine($"[{uri.Host}] Error: {err}")

                // Listening lasts as long as the connection, and Ndk hears how it ended. On its
                // own, so that what runs this effect does not wait for it.
                let listening = async {
                    let! ended = client.startListening messageHandler cancellationToken |> Async.Catch
                    let reason =
                        match ended with
                        | Choice1Of2 () -> "the relay closed it"
                        | Choice2Of2 ex -> listeningError ex
                    dispatch (RelayDisconnected (uri, client, reason))
                }
                Async.Start (listening, cancellationToken)

            | PublishToRelayEffect (client, event) ->
                client.publish event

            | SubscribeOnRelayEffect (client, subId, filters) ->
                client.subscribe subId filters

            | UnsubscribeOnRelayEffect (client, subId) ->
                client.unsubscribe subId

            | NotifyEventListeners (uri, subId, event, listeners) ->
                do! notifyParallel listeners (fun l -> l uri subId event)

            | NotifyNoticeListeners (uri, message, listeners) ->
                do! notifyParallel listeners (fun l -> l uri message)

            | NotifyAckListeners (uri, eventId, success, message, listeners) ->
                do! notifyParallel listeners (fun l -> l uri eventId success message)

            | NotifyEoseListeners (uri, subId, listeners) ->
                do! notifyParallel listeners (fun l -> l uri subId)

            | NotifyCountListeners (uri, subId, count, listeners) ->
                do! notifyParallel listeners (fun l -> l uri subId count)

            | AllEoseReceived subId ->
                try onAllEose subId
                with ex -> Console.Error.WriteLine($"AllEose handler error: {ex.Message}")

            | SubscriptionClosed (uri, subId, message) ->
                try onSubscriptionClosed uri subId message
                with ex -> Console.Error.WriteLine($"SubscriptionClosed handler error: {ex.Message}")

            | PersistEvent event ->
                try eventStore.Save event
                with ex -> Console.Error.WriteLine($"PersistEvent error: {ex.Message}")

            | MarkSeen (uri, eventId) ->
                SeenEvents.tryAdd uri eventId seenEvents |> ignore

            | ForgetSeen eventId ->
                SeenEvents.forget eventId seenEvents

            | DispatchMsg msg ->
                dispatch msg

            | DispatchAfter (delay, msg) ->
                do! Async.Sleep delay
                dispatch msg

            | FetchProfileImageEffect (authorId, pictureUrl, _profileName) ->
                let authorKey = AuthorId.toBytes authorId
                // Downloaded unless the picture saved is this one already
                let status = ImageCache.getStatus authorKey pictureUrl imageCache
                match status with
                | ImageCache.NotFetched ->
                    let! (_success, _error) = ImageCache.fetchAndCache pictureUrl authorKey imageCache
                    ()
                | _ -> ()

            | Batch effects ->
                for eff in effects do
                    do! executeEffect seenEvents imageCache eventStore cancellationToken dispatch connector onAllEose onSubscriptionClosed eff
        }


// ============================================================================
// LIBRARY - The main agent that ties everything together
// ============================================================================
module Library =
    open State
    open Msg
    open Effect
    open Update
    open EffectExecutor
    open RelayPool

    type Library = {
        Dispatch: Msg -> unit
        /// The state as of the last message processed, read at once: messages dispatched just
        /// before may not be in it yet. So are the other reads below.
        GetState: unit -> LibraryState
        GetRelayPool: unit -> RelayPool
        GetEvents: unit -> Event list
        GetUsers: unit -> Map<byte[], UserMetadata>
        AddEventListener: (Uri -> SubscriptionId -> Event -> unit) -> ListenerId
        RemoveEventListener: ListenerId -> unit
        AddEoseListener: (Uri -> string -> unit) -> ListenerId
        RemoveEoseListener: ListenerId -> unit
        /// Connect a relay and keep it connected until Disconnect, connecting it again when it fails
        /// or loses its connection (see Update.retryDelay). A relay that failed is tried again at once.
        Connect: Uri -> unit
        /// Undo Connect. The relay stays connected while an account lists it or events wait for it.
        Disconnect: Uri -> unit
        /// Keep the relays of an account's relay list (NIP-65) connected, following its changes
        AddAccount: AuthorId -> unit
        /// Undo AddAccount: the account's subscriptions are closed, and relays nothing else needs too
        RemoveAccount: AuthorId -> unit
        /// Subscribe on the relays the owner's subscriptions go to: the relays the application
        /// chose, and for an account the relays of its relay list too. Relays that connect later
        /// get it as well. The filters are sent as given.
        Subscribe: SubscriptionOwner -> SubscriptionId -> SubscriptionFilter list -> unit
        /// Like Subscribe, and also on these relays, which are connected for it until it is
        /// closed if nothing else needs them: the relay hints of a NIP-19 entity, for example
        SubscribeOn: SubscriptionOwner -> SubscriptionId -> Uri list -> SubscriptionFilter list -> unit
        Unsubscribe: SubscriptionId -> unit
        /// Publish on the relays the application chose, and on the author's relays when the
        /// author is an account
        Publish: Event -> unit
        /// Publish on the given relays, connecting the ones that are not connected yet. Each
        /// relay's answer reaches the ack listeners; a relay that cannot be reached, or does not
        /// answer in time, is reported there as a refusal.
        PublishTo: Uri list -> Event -> unit
        /// The relays an event was received from. An event is passed on once, from the first
        /// relay that sends it; the others are only counted here. Events loaded from the event
        /// store, or published from here, have none until a relay sends them.
        SeenOn: EventId -> Uri list
        /// Judge the events relays send from now on with this filter (see SpamFilter). Events of
        /// the accounts, and those a subscription asks for by id or author, are always accepted.
        SetSpamFilter: SpamFilter.SpamFilter -> unit
        /// Whether the picture of each profile relays send from now on is downloaded into the
        /// image folder. On until turned off.
        SetProfilePictureDownloads: bool -> unit
        /// The events the spam filter hid, newest first, with why
        GetHidden: unit -> SpamFilter.HiddenEvent list
        /// The events of these that the spam filter accepts now, as if relays sent them on a
        /// subscription that does not ask for them by id or author (see Update.judgeHeld): for the
        /// events Ndk holds, which may have come before the filter or its web of trust
        Accepted: Event list -> Event list
    }

    let create
        (connector: ConnectToRelay)
        (cacheDir: string)
        (eventStore: EventStore.EventStore)
        (onAllEose: SubscriptionId -> unit)
        (onSubscriptionClosed: Uri -> SubscriptionId -> string -> unit)
        (cancellationToken: CancellationToken)
        : Library =

        let seenEvents = SeenEvents.create ()
        let imageCache = ImageCache.create cacheDir

        // Load cached events at startup
        let cachedEvents = eventStore.LoadAll()
        let cacheUri = Uri("cache://local")

        // Mark cached events as seen
        for event in cachedEvents do
            SeenEvents.tryAdd cacheUri event.Id seenEvents |> ignore

        // Create initial state with cached events (sorted by CreatedAt descending)
        // and the user metadata they carry. Events are applied oldest first, so the
        // newest profile, contacts and relay list of each author win.
        let initialEvents = cachedEvents |> List.sortByDescending (fun e -> e.CreatedAt)
        let initialState =
            initialEvents
            |> List.rev
            |> List.fold (fun state event -> recordUserMetadata event state)
                { State.empty connector with Events = initialEvents }

        // What the app hears (events, EOSE, notices, answers to publishing, every relay having
        // answered) is told one at a time, in the order the agent produced it: an event a relay
        // sent before its EOSE reaches the app before the EOSE does. The agent goes on meanwhile.
        let notifier = MailboxProcessor<Async<unit>>.Start((fun inbox ->
            let rec loop () = async {
                let! notification = inbox.Receive()
                try
                    do! notification
                with ex ->
                    Console.Error.WriteLine($"Notification error: {ex.Message}")
                return! loop ()
            }
            loop ()), cancellationToken)

        let isNotification = function
            | NotifyEventListeners _ | NotifyNoticeListeners _ | NotifyAckListeners _ | NotifyEoseListeners _
            | NotifyCountListeners _ | AllEoseReceived _ | SubscriptionClosed _ -> true
            | _ -> false

        // The state as of the last message the agent processed. It is immutable, so it is read
        // without asking the agent: a query does not wait behind the messages queued before it,
        // like the hundreds of events relays send at startup. It is published before the effects
        // run, so a callback about an event finds the event in it.
        let current = ref initialState

        let agent = MailboxProcessor<Msg>.Start(fun inbox ->
            let rec loop (state: LibraryState) = async {
                let! msg = inbox.Receive()
                let newState, effects = update msg state
                Volatile.Write(&current.contents, newState)

                for effect in effects do
                    let execution =
                        executeEffect seenEvents imageCache eventStore cancellationToken inbox.Post connector onAllEose onSubscriptionClosed effect
                    if isNotification effect then
                        notifier.Post execution
                    else
                        Async.Start(execution, cancellationToken)

                return! loop newState
            }
            loop initialState
        )

        let dispatch msg = agent.Post msg
        let getState () = Volatile.Read(&current.contents)

        // The relays waiting to be tried again are tried at once when the network changes, as
        // when a laptop wakes up and joins its network again
        try
            let onNetworkChange = NetworkAddressChangedEventHandler(fun _ _ -> dispatch RetryFailedRelays)
            NetworkChange.NetworkAddressChanged.AddHandler onNetworkChange
            cancellationToken.Register(fun () -> NetworkChange.NetworkAddressChanged.RemoveHandler onNetworkChange)
            |> ignore
        with ex ->
            Console.Error.WriteLine($"Network changes are not watched: {ex.Message}")

        {
            Dispatch = dispatch
            GetState = getState
            GetRelayPool = fun () -> getState().RelayPool
            GetEvents = fun () -> getState().Events
            GetUsers = fun () -> getState().Users

            AddEventListener = fun listener ->
                let id = newListenerId ()
                dispatch (AddEventListener (id, listener))
                id

            RemoveEventListener = fun id -> dispatch (RemoveEventListener id)

            AddEoseListener = fun listener ->
                let id = newListenerId ()
                dispatch (AddEoseListener (id, listener))
                id

            RemoveEoseListener = fun id -> dispatch (RemoveEoseListener id)

            Connect = fun uri -> dispatch (ConnectToRelay uri)
            Disconnect = fun uri -> dispatch (DisconnectFromRelay uri)
            AddAccount = fun account -> dispatch (AddAccount account)
            RemoveAccount = fun account -> dispatch (RemoveAccount account)
            Subscribe = fun owner subId filters -> dispatch (Subscribe (owner, subId, filters))
            SubscribeOn = fun owner subId relays filters -> dispatch (SubscribeOn (owner, subId, relays, filters))
            Unsubscribe = fun subId -> dispatch (Unsubscribe subId)
            Publish = fun event -> dispatch (Publish event)
            PublishTo = fun uris event -> dispatch (PublishTo (uris, event))
            SetSpamFilter = fun filter -> dispatch (SetSpamFilter filter)
            SetProfilePictureDownloads = fun on -> dispatch (SetProfilePictureDownloads on)
            GetHidden = fun () -> getState().Hidden
            Accepted = fun events ->
                let state = getState ()
                events |> List.filter (fun event -> judgeHeld event state = SpamFilter.Accept)
            // The event store and publishing mark events seen on URIs that are not relays
            SeenOn = fun eventId -> SeenEvents.getRelays eventId seenEvents |> List.filter isWebSocket
        }

    let defaultCacheDir =
        Path.Combine(Environment.GetFolderPath(Environment.SpecialFolder.LocalApplicationData), "nostra", "images")

    let defaultEventsCachePath =
        Path.Combine(Environment.GetFolderPath(Environment.SpecialFolder.LocalApplicationData), "nostra", "events.jsonl")

    let noOpAllEoseHandler : SubscriptionId -> unit = fun _ -> ()
    let noOpSubscriptionClosedHandler : Uri -> SubscriptionId -> string -> unit = fun _ _ _ -> ()

    let createDefault (cancellationToken: CancellationToken) =
        let eventStore = EventStore.createFileStore defaultEventsCachePath
        create RelayPool.defaultConnector defaultCacheDir eventStore noOpAllEoseHandler noOpSubscriptionClosedHandler cancellationToken
