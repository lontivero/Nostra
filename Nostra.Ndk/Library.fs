namespace Nostra.Ndk

open System
open System.Collections.Concurrent
open System.Collections.Generic
open System.IO
open System.Net.Http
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

    /// File store in JSON Lines format: one event per line, in NIP-01 JSON.
    /// Saving appends a line; an event already in the file is not written again.
    /// Lines that cannot be read (for example one cut short by a crash) are skipped.
    let createFileStore (path: string) : EventStore =
        let lockObj = obj ()
        // Ids of the events in the file, known once the file has been read
        let storedIds = HashSet<EventId>()
        let loaded = ref false

        let decodeLine (line: string) =
            match Thoth.Json.Net.Decode.fromString Event.Decode.event line with
            | Ok event -> Some event
            | Error error ->
                Console.Error.WriteLine($"Skipping unreadable event in {path}: {error}")
                None

        let loadEvents () =
            lock lockObj (fun () ->
                try
                    let seen = HashSet<EventId>()
                    let events =
                        if File.Exists(path) then
                            File.ReadLines(path)
                            |> Seq.filter (String.IsNullOrWhiteSpace >> not)
                            |> Seq.choose decodeLine
                            |> Seq.filter (fun event -> seen.Add event.Id)
                            |> Seq.toList
                        else
                            []
                    storedIds.UnionWith seen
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
                    if storedIds.Add event.Id then
                        match Path.GetDirectoryName(path) with
                        | null | "" -> ()
                        | dir -> Directory.CreateDirectory(dir) |> ignore
                        File.AppendAllText(path, Event.serialize event + "\n")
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
module ImageCache =
    type ImageFetchStatus =
        | NotFetched
        | Fetching
        | Fetched
        | Failed

    type ImageCache = {
        CacheDir: string
        Status: ConcurrentDictionary<byte[], ImageFetchStatus>
    }

    let create (cacheDir: string) =
        Directory.CreateDirectory(cacheDir) |> ignore
        { CacheDir = cacheDir; Status = ConcurrentDictionary<byte[], ImageFetchStatus>(HashIdentity.Structural) }

    let private getImagePath (cache: ImageCache) (authorKey: byte[]) =
        let hex = Utils.toHex authorKey
        Path.Combine(cache.CacheDir, $"{hex}.jpg")

    let exists (authorKey: byte[]) (cache: ImageCache) =
        let path = getImagePath cache authorKey
        File.Exists(path)

    let tryLoad (authorKey: byte[]) (cache: ImageCache) =
        let path = getImagePath cache authorKey
        if File.Exists(path) then
            try Some (File.ReadAllBytes(path))
            with _ -> None
        else None

    let save (authorKey: byte[]) (data: byte[]) (cache: ImageCache) =
        let path = getImagePath cache authorKey
        try
            File.WriteAllBytes(path, data)
            true
        with _ -> false

    let getStatus (authorKey: byte[]) (cache: ImageCache) =
        match cache.Status.TryGetValue(authorKey) with
        | true, status -> status
        | false, _ -> if exists authorKey cache then Fetched else NotFetched

    let setStatus (authorKey: byte[]) (status: ImageFetchStatus) (cache: ImageCache) =
        cache.Status.[authorKey] <- status

    let fetchAndCache (imageUrl: string) (authorKey: byte[]) (cache: ImageCache) = async {
        if String.IsNullOrEmpty(imageUrl) then
            return (false, "Empty URL")
        else
            try
                setStatus authorKey Fetching cache
                use client = new HttpClient()
                client.Timeout <- TimeSpan.FromSeconds(15.0)
                client.DefaultRequestHeaders.Add("User-Agent", "Mozilla/5.0 (compatible; Nostra/1.0)")

                let! response = client.GetAsync(imageUrl) |> Async.AwaitTask
                if response.IsSuccessStatusCode then
                    let! bytes = response.Content.ReadAsByteArrayAsync() |> Async.AwaitTask
                    if bytes.Length > 0 && bytes.Length < 5 * 1024 * 1024 then
                        let saved = save authorKey bytes cache
                        setStatus authorKey (if saved then Fetched else Failed) cache
                        if saved then return (true, "")
                        else return (false, "Failed to save to disk")
                    else
                        setStatus authorKey Failed cache
                        return (false, $"Invalid size: {bytes.Length} bytes")
                else
                    setStatus authorKey Failed cache
                    return (false, $"HTTP {int response.StatusCode}")
            with ex ->
                setStatus authorKey Failed cache
                return (false, ex.Message)
    }


// ============================================================================
// RELAY POOL - Standalone module for managing a pool of relay connections
// ============================================================================
module RelayPool =
    type ConnectToRelay = Uri -> CancellationToken -> Async<RelayClient>

    type RelayStatus =
        | Disconnected
        | Connecting
        | Connected
        | Failed of string

    type RelayInfo = {
        Uri: Uri
        Client: RelayClient option
        Status: RelayStatus
    }

    type RelayPool = {
        Relays: Map<string, RelayInfo>
        ConnectToRelay: ConnectToRelay
    }

    let createWebSocketConnector (logger: TextWriter) : ConnectToRelay =
        fun uri cancellationToken -> async {
            let ws = new ClientWebSocket()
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

    let tryGetRelay (uri: Uri) (pool: RelayPool) =
        Map.tryFind (relayKey uri) pool.Relays

    let hasRelay (uri: Uri) (pool: RelayPool) =
        Map.containsKey (relayKey uri) pool.Relays

    let isConnected (uri: Uri) (pool: RelayPool) =
        match tryGetRelay uri pool with
        | Some { Status = Connected } -> true
        | _ -> false

    let addRelay (uri: Uri) (status: RelayStatus) (client: RelayClient option) (pool: RelayPool) =
        let info = { Uri = uri; Client = client; Status = status }
        { pool with Relays = Map.add (relayKey uri) info pool.Relays }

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
// STATE - Pure immutable state types
// ============================================================================
module State =
    open RelayPool

    type PoolId =
        | MainPool
        | OutboxPool
        /// Connections opened only to publish events: they get no subscriptions, and they are
        /// closed once the relay has answered every event sent to it
        | PublishPool

    type User = {
        Id: AuthorId
        Relays: Uri list
    }

    type ListenerId = ListenerId of Guid

    type Listeners = {
        OnEvent: Map<ListenerId, PoolId -> Uri -> SubscriptionId -> Event -> unit>
        OnNotice: Map<ListenerId, PoolId -> Uri -> string -> unit>
        OnAck: Map<ListenerId, PoolId -> Uri -> EventId -> bool -> string -> unit>
        OnEose: Map<ListenerId, PoolId -> Uri -> string -> unit>
        OnCount: Map<ListenerId, PoolId -> Uri -> SubscriptionId -> int -> unit>
    }

    /// Complete user metadata: profile, contacts, and relays
    type UserMetadata = {
        Profile: Profile option
        Contacts: AuthorId list
        /// The user's relay list (NIP-65)
        Relays: (Uri * RelayUsage) list
    }

    module UserMetadata =
        let empty = { Profile = None; Contacts = []; Relays = [] }

        /// Where the user reads: others publish there to reach them (their inbox)
        let readRelays (user: UserMetadata) =
            user.Relays |> List.choose (function uri, (ReadWrite | ReadOnly) -> Some uri | _ -> None)

        /// Where the user publishes (their outbox)
        let writeRelays (user: UserMetadata) =
            user.Relays |> List.choose (function uri, (ReadWrite | WriteOnly) -> Some uri | _ -> None)

    type LibraryState = {
        RelayPool: RelayPool
        OutboxPool: RelayPool
        PublishPool: RelayPool
        /// Events waiting for a relay to connect before they are published on it, by relay key
        PendingPublishes: Map<string, Event list>
        /// Events published on a relay of the publish pool that it has not answered yet, by relay key
        AwaitingOk: Map<string, Set<EventId>>
        CurrentUser: User option
        Listeners: Listeners
        Subscriptions: Map<SubscriptionId, SubscriptionFilter list>
        Events: Event list  // Sorted by CreatedAt descending (newer first)
        Users: Map<byte[], UserMetadata>  // User metadata keyed by author pubkey bytes
        EoseReceived: Map<SubscriptionId, Set<string>>  // Track which relays (by URI string) sent EOSE per subscription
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
        OutboxPool = RelayPool.create connector
        PublishPool = RelayPool.create connector
        PendingPublishes = Map.empty
        AwaitingOk = Map.empty
        CurrentUser = None
        Listeners = emptyListeners
        Subscriptions = Map.empty
        Events = []
        Users = Map.empty
        EoseReceived = Map.empty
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

    /// Record what a metadata, contacts or relay-list event says about its author.
    /// Other events, and metadata events whose content does not parse, change nothing.
    let recordUserMetadata (event: Event) (state: LibraryState) =
        match event.Kind with
        | Kind.Metadata ->
            match Thoth.Json.Net.Decode.fromString Profile.Decode.profile event.Content with
            | Ok profile -> updateUser event.PubKey (fun u -> { u with Profile = Some profile }) state
            | Error _ -> state
        | Kind.Contacts ->
            let contacts = Tag.findAuthors event.Tags
            updateUser event.PubKey (fun u -> { u with Contacts = contacts }) state
        | Kind.RelayList ->
            let relays = Tag.findRelayList event.Tags
            updateUser event.PubKey (fun u -> { u with Relays = relays }) state
        | _ -> state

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

    let getPool (poolId: PoolId) (state: LibraryState) =
        match poolId with
        | MainPool -> state.RelayPool
        | OutboxPool -> state.OutboxPool
        | PublishPool -> state.PublishPool

    let updatePool (poolId: PoolId) (pool: RelayPool) (state: LibraryState) =
        match poolId with
        | MainPool -> { state with RelayPool = pool }
        | OutboxPool -> { state with OutboxPool = pool }
        | PublishPool -> { state with PublishPool = pool }

    /// Check if all connected relays in a pool have sent EOSE for a subscription
    let allRelaysReceivedEose (poolId: PoolId) (subId: SubscriptionId) (state: LibraryState) =
        let pool = getPool poolId state
        let connectedUris = RelayPool.connectedClients pool |> List.map (fun (uri, _) -> uri.ToString()) |> Set.ofList
        let eoseUris = state.EoseReceived |> Map.tryFind subId |> Option.defaultValue Set.empty
        not (Set.isEmpty connectedUris) && Set.isSubset connectedUris eoseUris

    /// Record EOSE from a relay for a subscription
    let recordEose (uri: Uri) (subId: SubscriptionId) (state: LibraryState) =
        let uriStr = uri.ToString()
        let currentSet = state.EoseReceived |> Map.tryFind subId |> Option.defaultValue Set.empty
        let newSet = Set.add uriStr currentSet
        { state with EoseReceived = Map.add subId newSet state.EoseReceived }


// ============================================================================
// OUTBOX - Where events belong under the outbox model (NIP-65)
// ============================================================================
module Outbox =
    open State

    /// The relays an event should be published to: its author's write relays, and the read
    /// relays of every other author it tags, so it reaches their inbox. Authors whose relay
    /// list is unknown add nothing.
    let publishTargets (users: Map<byte[], UserMetadata>) (event: Event) : Uri list =
        let relaysOf select (author: AuthorId) =
            users
            |> Map.tryFind (AuthorId.toBytes author)
            |> Option.map select
            |> Option.defaultValue []
        let taggedAuthors =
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
        // Relay connection lifecycle (with pool targeting)
        | ConnectToRelay of PoolId * Uri
        | RelayConnecting of PoolId * Uri
        | RelayConnected of PoolId * Uri * RelayClient
        | RelayDisconnected of PoolId * Uri
        | RelayFailed of PoolId * Uri * string
        | DisconnectFromRelay of PoolId * Uri

        // Relay messages received
        | RelayMessageReceived of PoolId * Uri * RelayMessage
        | EventReceived of PoolId * Uri * SubscriptionId * Event

        // Subscriptions (operate on specific pool)
        | Subscribe of PoolId * SubscriptionId * SubscriptionFilter list
        | Unsubscribe of PoolId * SubscriptionId
        | SubscribeAll of SubscriptionId * SubscriptionFilter list
        | UnsubscribeAll of SubscriptionId

        // Publishing (operate on specific pool)
        | Publish of PoolId * Event
        | PublishAll of Event
        /// Publish an event on the given relays, connecting the ones no pool has connected
        /// (in the publish pool). The event is kept like one received from a relay.
        | PublishTo of Uri list * Event
        /// A relay of the publish pool did not answer an event in time
        | PublishTimedOut of Uri * EventId

        // Listeners
        | AddEventListener of ListenerId * (PoolId -> Uri -> SubscriptionId -> Event -> unit)
        | AddNoticeListener of ListenerId * (PoolId -> Uri -> string -> unit)
        | AddAckListener of ListenerId * (PoolId -> Uri -> EventId -> bool -> string -> unit)
        | AddEoseListener of ListenerId * (PoolId -> Uri -> string -> unit)
        | AddCountListener of ListenerId * (PoolId -> Uri -> SubscriptionId -> int -> unit)
        | RemoveEventListener of ListenerId
        | RemoveNoticeListener of ListenerId
        | RemoveAckListener of ListenerId
        | RemoveEoseListener of ListenerId
        | RemoveCountListener of ListenerId

        // User management
        | SetCurrentUser of User

        // Data fetching workflow
        | FetchContactProfiles              // Phase 1: After user-metadata EOSE, fetch profiles from contacts
        | FetchUnknownAuthorProfiles        // Phase 2: After user-events EOSE, fetch profiles we don't have
        | FetchRelatedEvents                // Phase 3: Fetch replies, references, reposts, reactions


// ============================================================================
// EFFECTS - Side effects to be executed
// ============================================================================
module Effect =
    open State

    type Effect =
        | NoEffect
        | ConnectToRelayEffect of PoolId * Uri
        | DisconnectFromRelayEffect of PoolId * Uri * RelayClient
        | StartListeningEffect of PoolId * Uri * RelayClient
        | PublishToRelayEffect of RelayClient * Event
        | SubscribeOnRelayEffect of RelayClient * SubscriptionId * SubscriptionFilter list
        | UnsubscribeOnRelayEffect of RelayClient * SubscriptionId
        | NotifyEventListeners of PoolId * Uri * SubscriptionId * Event * Map<ListenerId, (PoolId -> Uri -> SubscriptionId -> Event -> unit)>
        | NotifyNoticeListeners of PoolId * Uri * string * Map<ListenerId, (PoolId -> Uri -> string -> unit)>
        | NotifyAckListeners of PoolId * Uri * EventId * bool * string * Map<ListenerId, (PoolId -> Uri -> EventId -> bool -> string -> unit)>
        | NotifyEoseListeners of PoolId * Uri * string * Map<ListenerId, (PoolId -> Uri -> string -> unit)>
        | NotifyCountListeners of PoolId * Uri * SubscriptionId * int * Map<ListenerId, (PoolId -> Uri -> SubscriptionId -> int -> unit)>
        /// Pure effect: all relays have sent EOSE for this subscription
        | AllEoseReceived of PoolId * SubscriptionId
        /// Pure effect: relay closed a subscription
        | SubscriptionClosed of PoolId * Uri * SubscriptionId * string
        /// Persist event to disk cache
        | PersistEvent of Event
        /// Record an event as seen, so relays sending it are ignored
        | MarkSeen of Uri * EventId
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

    /// How long a relay of the publish pool has to answer an event sent to it
    let okTimeout = TimeSpan.FromSeconds 10.0

    /// Where the events this library publishes are recorded as seen
    let publishedUri = Uri "local://published"

    /// Removes a relay from a pool and closes its connection
    let private disconnectRelay (poolId: PoolId) (uri: Uri) (state: LibraryState) =
        let pool = getPool poolId state
        let newState = updatePool poolId (removeRelay uri pool) state
        match tryGetRelay uri pool with
        | Some { Client = Some client } -> newState, [DisconnectFromRelayEffect (poolId, uri, client)]
        | _ -> newState, []

    /// Sends an event on a connected relay. A relay of the publish pool then has `okTimeout` to answer it.
    let private sendOn (poolId: PoolId) (uri: Uri) (client: RelayClient) (event: Event) (state: LibraryState) =
        match poolId with
        | PublishPool ->
            let key = relayKey uri
            let awaiting = state.AwaitingOk |> Map.tryFind key |> Option.defaultValue Set.empty
            { state with AwaitingOk = Map.add key (Set.add event.Id awaiting) state.AwaitingOk },
            [ PublishToRelayEffect (client, event); DispatchAfter (okTimeout, PublishTimedOut (uri, event.Id)) ]
        | MainPool | OutboxPool ->
            state, [ PublishToRelayEffect (client, event) ]

    /// Publishes an event on one relay: at once when a pool has it connected, otherwise once it
    /// connects. A relay that no pool has connected or is connecting is connected in the publish pool.
    let private publishOn (event: Event) (state: LibraryState) (uri: Uri) =
        let relays =
            [ MainPool; OutboxPool; PublishPool ]
            |> List.choose (fun poolId -> tryGetRelay uri (getPool poolId state) |> Option.map (fun info -> poolId, info))
        let connected =
            relays
            |> List.tryPick (function
                | poolId, { Status = Connected; Client = Some client } -> Some (poolId, client)
                | _ -> None)
        match connected with
        | Some (poolId, client) ->
            sendOn poolId uri client event state
        | None ->
            let key = relayKey uri
            let pending = state.PendingPublishes |> Map.tryFind key |> Option.defaultValue []
            let withPending = { state with PendingPublishes = Map.add key (pending @ [event]) state.PendingPublishes }
            if relays |> List.exists (fun (_, info) -> info.Status = Connecting) then
                withPending, []
            else
                let pool = state.PublishPool |> removeRelay uri |> addRelay uri Connecting None
                { withPending with PublishPool = pool }, [ ConnectToRelayEffect (PublishPool, uri) ]

    /// Publishes the events waiting for a relay that just connected. A relay of the publish pool
    /// left with nothing to answer is closed again.
    let private publishPending (poolId: PoolId) (uri: Uri) (client: RelayClient) (state: LibraryState) =
        let key = relayKey uri
        let pending = state.PendingPublishes |> Map.tryFind key |> Option.defaultValue []
        let cleared = { state with PendingPublishes = Map.remove key state.PendingPublishes }
        let newState, effects =
            pending
            |> List.fold (fun (s, effects) event ->
                let s', more = sendOn poolId uri client event s
                s', effects @ more) (cleared, [])
        if poolId = PublishPool && not (Map.containsKey key newState.AwaitingOk) then
            let closed, closeEffects = disconnectRelay PublishPool uri newState
            closed, effects @ closeEffects
        else
            newState, effects

    /// Tells the ack listeners that the events waiting for a relay will not be published on it
    let private failPending (poolId: PoolId) (uri: Uri) (reason: string) (state: LibraryState) =
        let key = relayKey uri
        let pending = state.PendingPublishes |> Map.tryFind key |> Option.defaultValue []
        { state with PendingPublishes = Map.remove key state.PendingPublishes },
        pending |> List.map (fun event -> NotifyAckListeners (poolId, uri, event.Id, false, reason, state.Listeners.OnAck))

    /// A relay of the publish pool answered an event, or ran out of time to: the relay is closed
    /// once it has nothing left to answer. None when the relay was not awaiting that event.
    let private stopAwaiting (uri: Uri) (eventId: EventId) (state: LibraryState) =
        let key = relayKey uri
        match state.AwaitingOk |> Map.tryFind key with
        | Some awaiting when Set.contains eventId awaiting ->
            let remaining = Set.remove eventId awaiting
            if Set.isEmpty remaining then
                Some (disconnectRelay PublishPool uri { state with AwaitingOk = Map.remove key state.AwaitingOk })
            else
                Some ({ state with AwaitingOk = Map.add key remaining state.AwaitingOk }, [])
        | _ -> None

    /// Pure function: (State, Msg) -> (State, Effect list)
    let update (msg: Msg) (state: LibraryState) : LibraryState * Effect list =
        match msg with
        // ---- Relay Connection Lifecycle ----
        | ConnectToRelay (poolId, uri) ->
            let pool = getPool poolId state
            if hasRelay uri pool then
                state, []
            else
                let newPool = addRelay uri Connecting None pool
                let newState = updatePool poolId newPool state
                newState, [ConnectToRelayEffect (poolId, uri)]

        | RelayConnecting (poolId, uri) ->
            let pool = getPool poolId state
            let newPool = updateRelayStatus uri Connecting None pool
            updatePool poolId newPool state, []

        | RelayConnected (poolId, uri, client) ->
            let pool = getPool poolId state
            let newPool = updateRelayStatus uri Connected (Some client) pool
            let newState = updatePool poolId newPool state

            // Connections of the publish pool only publish
            let subscriptionEffects =
                match poolId with
                | PublishPool -> []
                | MainPool | OutboxPool ->
                    [ for KeyValue(subId, filters) in state.Subscriptions -> SubscribeOnRelayEffect (client, subId, filters) ]
            let finalState, publishEffects = publishPending poolId uri client newState
            finalState, StartListeningEffect (poolId, uri, client) :: subscriptionEffects @ publishEffects

        | RelayDisconnected (PublishPool, _) ->
            // Relays leave the publish pool when they are asked to disconnect
            state, []

        | RelayDisconnected (poolId, uri) ->
            let pool = getPool poolId state
            let newPool = updateRelayStatus uri Disconnected None pool
            updatePool poolId newPool state, []

        | RelayFailed (poolId, uri, error) ->
            let pool = getPool poolId state
            let newPool =
                match poolId with
                | PublishPool -> removeRelay uri pool
                | MainPool | OutboxPool -> updateRelayStatus uri (Failed error) None pool
            failPending poolId uri $"could not connect: {error}" (updatePool poolId newPool state)

        | DisconnectFromRelay (poolId, uri) ->
            disconnectRelay poolId uri state

        // ---- Relay Messages ----
        | RelayMessageReceived (poolId, uri, relayMsg) ->
            match relayMsg with
            | RMEvent (subId, event) ->
                let effect = NotifyEventListeners (poolId, uri, subId, event, state.Listeners.OnEvent)
                state, [effect]

            | RMNotice message ->
                let effect = NotifyNoticeListeners (poolId, uri, message, state.Listeners.OnNotice)
                state, [effect]

            | RMACK (eventId, success, message) ->
                let effect = NotifyAckListeners (poolId, uri, eventId, success, message, state.Listeners.OnAck)
                match poolId, stopAwaiting uri eventId state with
                | PublishPool, Some (newState, closeEffects) -> newState, effect :: closeEffects
                | _ -> state, [effect]

            | RMEOSE subId ->
                // Record this EOSE and check if all relays have sent EOSE
                let stateWithEose = recordEose uri subId state
                let notifyEffect = NotifyEoseListeners (poolId, uri, subId, state.Listeners.OnEose)

                // Check if all relays have sent EOSE for this subscription
                let allEose = allRelaysReceivedEose poolId subId stateWithEose

                let effects =
                    if allEose then
                        [notifyEffect; AllEoseReceived (poolId, subId)]
                    else
                        [notifyEffect]

                stateWithEose, effects

            | RMCount (subId, count) ->
                let effect = NotifyCountListeners (poolId, uri, subId, count, state.Listeners.OnCount)
                state, [effect]

            | RMClosed (subId, message) ->
                // Relay closed the subscription - treat as EOSE for workflow purposes
                // (some relays send CLOSE instead of EOSE)

                // Record as EOSE and check if all relays are done
                let stateWithEose = recordEose uri subId state
                let allEose = allRelaysReceivedEose poolId subId stateWithEose

                let closedEffect = SubscriptionClosed (poolId, uri, subId, message)
                let effects =
                    if allEose then [closedEffect; AllEoseReceived (poolId, subId)]
                    else [closedEffect]

                stateWithEose, effects

        | EventReceived (poolId, uri, subId, event) ->
            // Add event to sorted list (newer first)
            let newEvents = insertSorted event state.Events

            // Update user metadata based on event kind
            let newState = recordUserMetadata event { state with Events = newEvents }

            // Fetch the profile picture of a metadata event
            let imageFetchEffect =
                match event.Kind with
                | Kind.Metadata ->
                    (getOrCreateUser event.PubKey newState).Profile
                    |> Option.filter (fun profile -> not (String.IsNullOrEmpty profile.Picture))
                    |> Option.map (fun profile ->
                        let name = if String.IsNullOrEmpty profile.Name then "unknown" else profile.Name
                        FetchProfileImageEffect (event.PubKey, profile.Picture, name))
                | _ -> None

            // Check if this is current user's relay list -> add relays to OUTBOX pool (without connecting)
            let finalState =
                let isCurrentUser = state.CurrentUser |> Option.map (fun u -> u.Id = event.PubKey) |> Option.defaultValue false
                if event.Kind = Kind.RelayList && isCurrentUser then
                    let newRelays = Tag.findRelays event.Tags |> List.filter (fun u -> not (hasRelay u newState.OutboxPool))
                    let updatedPool = newRelays |> List.fold (fun pool uri -> addRelay uri Disconnected None pool) newState.OutboxPool
                    { newState with OutboxPool = updatedPool }
                else
                    newState

            let notifyEffect = NotifyEventListeners (poolId, uri, subId, event, state.Listeners.OnEvent)
            // Only persist events from real relays (not from cache reload)
            let persistEffect =
                if uri.Scheme = "wss" || uri.Scheme = "ws" then Some (PersistEvent event)
                else None
            let effects =
                notifyEffect :: (imageFetchEffect |> Option.toList) @ (persistEffect |> Option.toList)
            finalState, effects

        // ---- Subscriptions ----
        | Subscribe (poolId, subId, filters) ->
            let newState = { state with Subscriptions = Map.add subId filters state.Subscriptions }
            let pool = getPool poolId state

            // Add `since` filter based on the latest cached event to avoid re-fetching
            let latestTimestamp =
                state.Events
                |> List.tryHead  // Events are sorted descending by CreatedAt
                |> Option.map (fun e -> e.CreatedAt)

            let filtersWithSince =
                match latestTimestamp with
                | Some ts -> filters |> List.map (Filter.since ts)
                | None -> filters

            let effects =
                connectedClients pool
                |> List.map (fun (_, client) -> SubscribeOnRelayEffect (client, subId, filtersWithSince))

            newState, effects

        | Unsubscribe (poolId, subId) ->
            let newState = { state with Subscriptions = Map.remove subId state.Subscriptions }
            let pool = getPool poolId state

            let effects =
                connectedClients pool
                |> List.map (fun (_, client) -> UnsubscribeOnRelayEffect (client, subId))

            newState, effects

        | SubscribeAll (subId, filters) ->
            let newState = { state with Subscriptions = Map.add subId filters state.Subscriptions }

            let mainEffects =
                connectedClients state.RelayPool
                |> List.map (fun (_, client) -> SubscribeOnRelayEffect (client, subId, filters))

            let outboxEffects =
                connectedClients state.OutboxPool
                |> List.map (fun (_, client) -> SubscribeOnRelayEffect (client, subId, filters))

            newState, mainEffects @ outboxEffects

        | UnsubscribeAll subId ->
            let newState = { state with Subscriptions = Map.remove subId state.Subscriptions }

            let mainEffects =
                connectedClients state.RelayPool
                |> List.map (fun (_, client) -> UnsubscribeOnRelayEffect (client, subId))

            let outboxEffects =
                connectedClients state.OutboxPool
                |> List.map (fun (_, client) -> UnsubscribeOnRelayEffect (client, subId))

            newState, mainEffects @ outboxEffects

        // ---- Publishing ----
        | Publish (poolId, event) ->
            let pool = getPool poolId state
            let effects =
                connectedClients pool
                |> List.map (fun (_, client) -> PublishToRelayEffect (client, event))

            state, effects

        | PublishAll event ->
            let mainEffects =
                connectedClients state.RelayPool
                |> List.map (fun (_, client) -> PublishToRelayEffect (client, event))

            let outboxEffects =
                connectedClients state.OutboxPool
                |> List.map (fun (_, client) -> PublishToRelayEffect (client, event))

            state, mainEffects @ outboxEffects

        | PublishTo (uris, event) ->
            // Kept like an event received from a relay: stored, and ignored when relays send it back
            let isKnown = state.Events |> List.exists (fun e -> EventId.toBytes e.Id = EventId.toBytes event.Id)
            let withEvent, recordEffects =
                if isKnown then state, []
                else
                    recordUserMetadata event { state with Events = insertSorted event state.Events },
                    [ MarkSeen (publishedUri, event.Id); PersistEvent event ]
            uris
            |> List.filter (fun uri -> uri.Scheme = "wss" || uri.Scheme = "ws")
            |> List.distinctBy relayKey
            |> List.fold (fun (s, effects) uri ->
                let s', more = publishOn event s uri
                s', effects @ more) (withEvent, recordEffects)

        | PublishTimedOut (uri, eventId) ->
            match stopAwaiting uri eventId state with
            | Some (newState, closeEffects) ->
                let reason = "timed out: the relay did not answer"
                newState, NotifyAckListeners (PublishPool, uri, eventId, false, reason, state.Listeners.OnAck) :: closeEffects
            | None ->
                state, []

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

        // ---- User ----
        | SetCurrentUser user ->
            { state with CurrentUser = Some user }, []

        // ---- Data Fetching Workflow ----

        // Phase 1: After user-metadata EOSE, fetch profiles and relay lists for contacts we don't have
        | FetchContactProfiles ->
            let latestContacts =
                state.Events
                |> List.tryFind (fun e -> e.Kind = Kind.Contacts)

            match latestContacts, state.CurrentUser with
            | Some contactsEvent, Some user ->
                // Extract followed AuthorIds + current user, filter out those we already have
                let followedAuthors = Tag.findAuthors contactsEvent.Tags
                let unknownAuthors =
                    (user.Id :: followedAuthors)
                    |> List.distinct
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

                    let effects =
                        connectedClients state.RelayPool
                        |> List.map (fun (_, client) -> SubscribeOnRelayEffect (client, "profiles", [metadataFilter]))

                    let newState = { state with Subscriptions = Map.add "profiles" [metadataFilter] state.Subscriptions }
                    newState, effects
            | _ ->
                state, []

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

                let effects =
                    connectedClients state.RelayPool
                    |> List.map (fun (_, client) -> SubscribeOnRelayEffect (client, "profiles", [metadataFilter]))

                let newState = { state with Subscriptions = Map.add "profiles" [metadataFilter] state.Subscriptions }
                newState, effects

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

                let effects =
                    connectedClients state.RelayPool
                    |> List.map (fun (_, client) -> SubscribeOnRelayEffect (client, "related", filters))

                let newState = { state with Subscriptions = Map.add "related" filters state.Subscriptions }
                newState, effects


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

    /// Execute a single effect
    let rec executeEffect
        (seenEvents: SeenEvents.SeenEvents)
        (imageCache: ImageCache.ImageCache)
        (eventStore: EventStore.EventStore)
        (cancellationToken: CancellationToken)
        (dispatch: Msg -> unit)
        (getConnector: PoolId -> ConnectToRelay)
        (onAllEose: PoolId -> SubscriptionId -> unit)
        (onSubscriptionClosed: PoolId -> Uri -> SubscriptionId -> string -> unit)
        (effect: Effect)
        : Async<unit> =

        async {
            match effect with
            | NoEffect -> ()

            | ConnectToRelayEffect (poolId, uri) ->
                dispatch (RelayConnecting (poolId, uri))
                try
                    let connector = getConnector poolId
                    let! client = connector uri cancellationToken
                    dispatch (RelayConnected (poolId, uri, client))
                with ex ->
                    dispatch (RelayFailed (poolId, uri, ex.Message))

            | DisconnectFromRelayEffect (poolId, uri, client) ->
                try
                    do! client.disconnect ()
                with _ -> ()
                dispatch (RelayDisconnected (poolId, uri))

            | StartListeningEffect (poolId, uri, client) ->
                let messageHandler (result: Result<RelayMessage, string>) =
                    match result with
                    | Ok msg ->
                        match msg with
                        | RMEvent (subId, event) ->
                            if SeenEvents.tryAdd uri event.Id seenEvents then
                                dispatch (EventReceived (poolId, uri, subId, event))
                        | _ ->
                            dispatch (RelayMessageReceived (poolId, uri, msg))
                    | Error err ->
                        Console.Error.WriteLine($"[{uri.Host}] Error: {err}")

                client.startListening messageHandler cancellationToken |> Async.Start

            | PublishToRelayEffect (client, event) ->
                client.publish event

            | SubscribeOnRelayEffect (client, subId, filters) ->
                client.subscribe subId filters

            | UnsubscribeOnRelayEffect (client, subId) ->
                client.unsubscribe subId

            | NotifyEventListeners (poolId, uri, subId, event, listeners) ->
                do! notifyParallel listeners (fun l -> l poolId uri subId event)

            | NotifyNoticeListeners (poolId, uri, message, listeners) ->
                do! notifyParallel listeners (fun l -> l poolId uri message)

            | NotifyAckListeners (poolId, uri, eventId, success, message, listeners) ->
                do! notifyParallel listeners (fun l -> l poolId uri eventId success message)

            | NotifyEoseListeners (poolId, uri, subId, listeners) ->
                do! notifyParallel listeners (fun l -> l poolId uri subId)

            | NotifyCountListeners (poolId, uri, subId, count, listeners) ->
                do! notifyParallel listeners (fun l -> l poolId uri subId count)

            | AllEoseReceived (poolId, subId) ->
                try onAllEose poolId subId
                with ex -> Console.Error.WriteLine($"AllEose handler error: {ex.Message}")

            | SubscriptionClosed (poolId, uri, subId, message) ->
                try onSubscriptionClosed poolId uri subId message
                with ex -> Console.Error.WriteLine($"SubscriptionClosed handler error: {ex.Message}")

            | PersistEvent event ->
                try eventStore.Save event
                with ex -> Console.Error.WriteLine($"PersistEvent error: {ex.Message}")

            | MarkSeen (uri, eventId) ->
                SeenEvents.tryAdd uri eventId seenEvents |> ignore

            | DispatchMsg msg ->
                dispatch msg

            | DispatchAfter (delay, msg) ->
                do! Async.Sleep delay
                dispatch msg

            | FetchProfileImageEffect (authorId, pictureUrl, _profileName) ->
                let authorKey = AuthorId.toBytes authorId
                let status = ImageCache.getStatus authorKey imageCache
                match status with
                | ImageCache.NotFetched ->
                    let! (_success, _error) = ImageCache.fetchAndCache pictureUrl authorKey imageCache
                    ()
                | _ -> ()

            | Batch effects ->
                for eff in effects do
                    do! executeEffect seenEvents imageCache eventStore cancellationToken dispatch getConnector onAllEose onSubscriptionClosed eff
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

    type AgentMsg =
        | ProcessMsg of Msg
        | Query of AsyncReplyChannel<LibraryState>

    type Library = {
        Dispatch: Msg -> unit
        GetState: unit -> LibraryState
        GetRelayPool: unit -> RelayPool
        GetOutboxPool: unit -> RelayPool
        GetEvents: unit -> Event list
        GetUsers: unit -> Map<byte[], UserMetadata>
        AddEventListener: (PoolId -> Uri -> SubscriptionId -> Event -> unit) -> ListenerId
        RemoveEventListener: ListenerId -> unit
        AddEoseListener: (PoolId -> Uri -> string -> unit) -> ListenerId
        RemoveEoseListener: ListenerId -> unit
        Connect: Uri -> unit
        ConnectOutbox: Uri -> unit
        Subscribe: SubscriptionId -> SubscriptionFilter list -> unit
        SubscribeOutbox: SubscriptionId -> SubscriptionFilter list -> unit
        SubscribeAll: SubscriptionId -> SubscriptionFilter list -> unit
        Unsubscribe: SubscriptionId -> unit
        Publish: Event -> unit
        PublishOutbox: Event -> unit
        PublishAll: Event -> unit
        /// Publish on the given relays, connecting the ones that are not connected yet. Each
        /// relay's answer reaches the ack listeners; a relay that cannot be reached, or does not
        /// answer in time, is reported there as a refusal.
        PublishTo: Uri list -> Event -> unit
    }

    let create
        (connector: ConnectToRelay)
        (cacheDir: string)
        (eventStore: EventStore.EventStore)
        (onAllEose: PoolId -> SubscriptionId -> unit)
        (onSubscriptionClosed: PoolId -> Uri -> SubscriptionId -> string -> unit)
        (cancellationToken: CancellationToken)
        : Library =

        let seenEvents = SeenEvents.create ()
        let imageCache = ImageCache.create cacheDir
        let getConnector _ = connector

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

        let agent = MailboxProcessor<AgentMsg>.Start(fun inbox ->
            let rec loop (state: LibraryState) = async {
                let! agentMsg = inbox.Receive()

                match agentMsg with
                | Query reply ->
                    reply.Reply(state)
                    return! loop state

                | ProcessMsg msg ->
                    let newState, effects = update msg state

                    let dispatch m = inbox.Post(ProcessMsg m)
                    for effect in effects do
                        Async.Start(
                            executeEffect seenEvents imageCache eventStore cancellationToken dispatch getConnector onAllEose onSubscriptionClosed effect,
                            cancellationToken
                        )

                    return! loop newState
            }
            loop initialState
        )

        let dispatch msg = agent.Post(ProcessMsg msg)
        let getState () = agent.PostAndReply(Query)

        {
            Dispatch = dispatch
            GetState = getState
            GetRelayPool = fun () -> getState().RelayPool
            GetOutboxPool = fun () -> getState().OutboxPool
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

            Connect = fun uri -> dispatch (ConnectToRelay (MainPool, uri))
            ConnectOutbox = fun uri -> dispatch (ConnectToRelay (OutboxPool, uri))
            Subscribe = fun subId filters -> dispatch (Subscribe (MainPool, subId, filters))
            SubscribeOutbox = fun subId filters -> dispatch (Subscribe (OutboxPool, subId, filters))
            SubscribeAll = fun subId filters -> dispatch (SubscribeAll (subId, filters))
            Unsubscribe = fun subId -> dispatch (Unsubscribe (MainPool, subId))
            Publish = fun event -> dispatch (Publish (MainPool, event))
            PublishOutbox = fun event -> dispatch (Publish (OutboxPool, event))
            PublishAll = fun event -> dispatch (PublishAll event)
            PublishTo = fun uris event -> dispatch (PublishTo (uris, event))
        }

    let defaultCacheDir =
        Path.Combine(Environment.GetFolderPath(Environment.SpecialFolder.LocalApplicationData), "nostra", "images")

    let defaultEventsCachePath =
        Path.Combine(Environment.GetFolderPath(Environment.SpecialFolder.LocalApplicationData), "nostra", "events.jsonl")

    let noOpAllEoseHandler : PoolId -> SubscriptionId -> unit = fun _ _ -> ()
    let noOpSubscriptionClosedHandler : PoolId -> Uri -> SubscriptionId -> string -> unit = fun _ _ _ _ -> ()

    let createDefault (cancellationToken: CancellationToken) =
        let eventStore = EventStore.createFileStore defaultEventsCachePath
        create RelayPool.defaultConnector defaultCacheDir eventStore noOpAllEoseHandler noOpSubscriptionClosedHandler cancellationToken
