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
        Listeners: Listeners
        Subscriptions: Map<SubscriptionId, Subscription>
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
        ChosenRelays = Map.empty
        Accounts = []
        PendingPublishes = Map.empty
        AwaitingOk = Map.empty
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

    let isAccount (author: AuthorId) (state: LibraryState) =
        state.Accounts |> List.exists (AuthorId.equals author)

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
    /// names are waited for while they connect too: they get it once connected.
    let allRelaysReceivedEose (subId: SubscriptionId) (state: LibraryState) =
        match state.Subscriptions |> Map.tryFind subId with
        | Some subscription ->
            let targetUris =
                state.RelayPool.Relays.Values
                |> Seq.filter (fun relay ->
                    match relay.Status, relay.Client with
                    | Connected, Some _ -> receivesSubscription subId subscription relay.Reasons
                    | Connecting, _ -> relay.Reasons.Contains (Named subId)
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
        // Relays
        /// Connect a relay and keep it connected until DisconnectFromRelay. A relay that failed is tried again.
        | ConnectToRelay of Uri
        /// Undo ConnectToRelay. The relay stays connected while an account lists it or events wait for it.
        | DisconnectFromRelay of Uri
        | RelayConnected of Uri * RelayClient
        | RelayFailed of Uri * string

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
        { state with Subscriptions = Map.add subId subscription state.Subscriptions },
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
        { state with RelayPool = finalPool }, heldEffects @ connectEffects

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
                finalState, StartListeningEffect (uri, client) :: subscriptionEffects @ publishEffects
            | relay ->
                // Nothing needs the relay anymore: the connection is closed again
                let pool =
                    match relay with
                    | Some { Status = Connecting } -> removeRelay uri state.RelayPool
                    | _ -> state.RelayPool
                { state with RelayPool = pool }, [ DisconnectFromRelayEffect (uri, client) ]

        | RelayFailed (uri, error) ->
            match tryGetRelay uri state.RelayPool with
            | Some ({ Status = Connecting } as relay) ->
                let failed = { state with RelayPool = updateRelayStatus uri (Failed error) None state.RelayPool }
                let finalState, effects = failPending uri $"could not connect: {error}" failed
                // The subscriptions that named it stop waiting for it, and may have every answer now
                let answered =
                    [ for reason in relay.Reasons do
                        match reason with
                        | Named subId when allRelaysReceivedEose subId finalState -> AllEoseReceived subId
                        | _ -> () ]
                finalState, effects @ answered
            | _ ->
                state, []

        // ---- Accounts ----
        | AddAccount account ->
            if isAccount account state then state, []
            else { state with Accounts = state.Accounts @ [account] }, []

        | RemoveAccount account ->
            let owned, others = state.Subscriptions |> Map.partition (fun _ subscription -> isOwnedBy account subscription)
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
                let stateWithEose = recordEose uri subId state
                let allEose = allRelaysReceivedEose subId stateWithEose

                let closedEffect = SubscriptionClosed (uri, subId, message)
                let effects =
                    if allEose then [closedEffect; AllEoseReceived subId]
                    else [closedEffect]

                stateWithEose, effects

        | EventReceived (uri, subId, event) ->
            // Add event to sorted list (newer first)
            let newEvents = insertSorted event state.Events

            // Update user metadata based on event kind. A new relay list of an account changes
            // the relays kept open for it.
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

            let notifyEffect = NotifyEventListeners (uri, subId, event, state.Listeners.OnEvent)
            // Only persist events from real relays (not from cache reload)
            let persistEffect =
                if isWebSocket uri then Some (PersistEvent event)
                else None
            let effects =
                notifyEffect :: (imageFetchEffect |> Option.toList) @ (persistEffect |> Option.toList)
            newState, effects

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

    /// Pure function: (State, Msg) -> (State, Effect list). After every message the pool is
    /// brought in line with why each relay should be open.
    let update (msg: Msg) (state: LibraryState) : LibraryState * Effect list =
        let newState, effects = step msg state
        let reconciled, poolEffects = reconcile newState
        reconciled, effects @ poolEffects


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

                client.startListening messageHandler cancellationToken |> Async.Start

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

    type AgentMsg =
        | ProcessMsg of Msg
        | Query of AsyncReplyChannel<LibraryState>

    type Library = {
        Dispatch: Msg -> unit
        GetState: unit -> LibraryState
        GetRelayPool: unit -> RelayPool
        GetEvents: unit -> Event list
        GetUsers: unit -> Map<byte[], UserMetadata>
        AddEventListener: (Uri -> SubscriptionId -> Event -> unit) -> ListenerId
        RemoveEventListener: ListenerId -> unit
        AddEoseListener: (Uri -> string -> unit) -> ListenerId
        RemoveEoseListener: ListenerId -> unit
        /// Connect a relay and keep it connected until Disconnect. A relay that failed is tried again.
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
                        let execution =
                            executeEffect seenEvents imageCache eventStore cancellationToken dispatch connector onAllEose onSubscriptionClosed effect
                        if isNotification effect then
                            notifier.Post execution
                        else
                            Async.Start(execution, cancellationToken)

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
