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
                | true, current -> not (Event.replaces current event)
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
// EVENT INDEX - The events Ndk holds, found as relays find them for a filter
// ============================================================================
/// The events Ndk holds, newest first, found by their id, author, kind and single-letter tags,
/// as a relay finds them for a filter (NIP-01). It is immutable: the state published after each
/// message holds its own, which readers query while the agent goes on.
///
/// The tags of follow lists (kind 3) are not indexed: each names hundreds of authors, and
/// 1,813 of them held 1,085,000 of the 1,195,000 tags of a store of 24,700 events. A filter by
/// tag that does not leave kind 3 out looks through the follow lists as well.
module EventIndex =

    /// Events, newest first, and how many
    type Bucket = { Count: int; Events: Event list }

    type EventIndex =
        private
            { ById: Map<string, Event>
              All: Bucket
              ByAuthor: Map<string, Bucket>
              ByKind: Map<Kind, Bucket>
              /// By the tag's name, then its first value
              ByTag: Map<string, Map<string, Bucket>> }

    let private emptyBucket = { Count = 0; Events = [] }

    let empty =
        { ById = Map.empty; All = emptyBucket; ByAuthor = Map.empty; ByKind = Map.empty; ByTag = Map.empty }

    /// Puts an event among events newest first, after those of its time. An event newer than
    /// all, as most are, goes first at once.
    let insertSorted (event: Event) (events: Event list) =
        let rec insert (newer: Event list) (rest: Event list) =
            match rest with
            | head :: tail when head.CreatedAt >= event.CreatedAt -> insert (head :: newer) tail
            | _ -> List.fold (fun events newer -> newer :: events) (event :: rest) newer
        insert [] events

    let private insert (event: Event) (bucket: Bucket option) =
        let bucket = bucket |> Option.defaultValue emptyBucket
        Some { Count = bucket.Count + 1; Events = insertSorted event bucket.Events }

    /// The tags of an event the index finds it by: each single-letter name and first value once,
    /// none of a follow list's
    let private indexedTags (event: Event) =
        if event.Kind = Kind.Contacts then []
        else
            event.Tags
            |> List.choose (function Tag (name, value :: _) when name.Length = 1 -> Some (name, value) | _ -> None)
            |> List.distinct

    let tryFind (eventId: EventId) (index: EventIndex) =
        index.ById |> Map.tryFind (EventId.toHex eventId)

    let contains (eventId: EventId) (index: EventIndex) =
        index.ById.ContainsKey (EventId.toHex eventId)

    /// How many events it holds
    let count (index: EventIndex) = index.All.Count

    /// Every event it holds, newest first
    let toList (index: EventIndex) = index.All.Events

    /// Adds an event. An event it holds already is not added again.
    let add (event: Event) (index: EventIndex) =
        let id = EventId.toHex event.Id
        if index.ById.ContainsKey id then index
        else
            { ById = index.ById |> Map.add id event
              All = (insert event (Some index.All)).Value
              ByAuthor = index.ByAuthor |> Map.change (AuthorId.toHex event.PubKey) (insert event)
              ByKind = index.ByKind |> Map.change event.Kind (insert event)
              ByTag =
                indexedTags event
                |> List.fold (fun byTag (name, value) ->
                    byTag |> Map.change name (fun byValue ->
                        byValue |> Option.defaultValue Map.empty |> Map.change value (insert event) |> Some))
                    index.ByTag }

    /// An index of these events. Added oldest first, each goes first in its lists at once.
    let ofList (events: Event list) =
        events |> List.sortBy _.CreatedAt |> List.fold (fun index event -> add event index) empty

    /// Two lists of events newest first made one, newest first
    let private mergeTwo (first: Event list) (second: Event list) =
        let rec merge (first: Event list) (second: Event list) (merged: Event list) =
            match first, second with
            | [], rest | rest, [] -> List.fold (fun rest event -> event :: rest) rest merged
            | a :: firstRest, b :: secondRest ->
                if a.CreatedAt >= b.CreatedAt then merge firstRest second (a :: merged)
                else merge first secondRest (b :: merged)
        merge first second []

    /// Events of several lists newest first, each once, newest first. They are merged two by
    /// two: each event is compared about log2(lists) times.
    let private merge (lists: Event list list) =
        let rec rounds (lists: Event list list) =
            match lists with
            | [] -> []
            | [ events ] -> events
            | lists ->
                lists
                |> List.chunkBySize 2
                |> List.map (function [ first; second ] -> mergeTwo first second | chunk -> List.concat chunk)
                |> rounds
        match lists with
        | [ events ] -> events
        | lists ->
            // An event is in several lists when it has several of the tags asked for
            let seen = HashSet<Event>(HashIdentity.Reference)
            rounds lists |> List.filter seen.Add

    /// The events that may match a filter, newest first: the ones of its ids, or else of the
    /// fewest among those of its authors, of its kinds and of each tag it names. Each holds every
    /// event that matches, so the choice changes only how many are looked through. A filter of
    /// thousands of authors (a feed's) does not look them up when its kinds or a tag hold fewer
    /// events than it names authors: the lookups would cost more.
    let private candidates (filter: SubscriptionFilter) (index: EventIndex) : Event list =
        if not filter.Ids.IsEmpty then
            filter.Ids
            |> List.choose (fun eventId -> tryFind eventId index)
            |> List.distinctBy (fun event -> EventId.toHex event.Id)
            |> List.sortByDescending _.CreatedAt.Ticks
        else
            let bucketsOf (keys: 'key list) (map: Map<'key, Bucket>) = keys |> List.distinct |> List.choose (fun key -> Map.tryFind key map)
            let followLists = lazy (bucketsOf [ Kind.Contacts ] index.ByKind)
            let size (buckets: Bucket list) = List.sumBy _.Count buckets
            let others =
                [ if not filter.Kinds.IsEmpty then bucketsOf filter.Kinds index.ByKind
                  for name, values in Filter.tagConditions filter do
                      if name.Length = 1 then
                          let tagged = index.ByTag |> Map.tryFind name |> Option.map (bucketsOf values) |> Option.defaultValue []
                          if filter.Kinds.IsEmpty || List.contains Kind.Contacts filter.Kinds then tagged @ followLists.Value else tagged ]
            let byAuthors =
                if filter.Authors.IsEmpty || others |> List.exists (fun buckets -> size buckets <= filter.Authors.Length) then []
                else [ bucketsOf (filter.Authors |> List.map AuthorId.toHex) index.ByAuthor ]
            match byAuthors @ others with
            | [] -> index.All.Events
            | sources -> sources |> List.minBy size |> List.map _.Events |> merge

    /// The events of one filter, newest first, at most its limit
    let private ofFilter (filter: SubscriptionFilter) (index: EventIndex) =
        let matches = Filter.matches filter
        let candidates = candidates filter index
        match filter.Limit with
        // Up to the limit, looking no further
        | Some limit -> candidates |> Seq.filter matches |> Seq.truncate limit |> List.ofSeq
        | None -> candidates |> List.filter matches

    /// The events that match any of these filters (`Filter.matches`, NIP-01), newest first, each
    /// once: what a relay holding them would send, each filter's limit applied to what it matches
    let query (filters: SubscriptionFilter list) (index: EventIndex) =
        filters |> List.map (fun filter -> ofFilter filter index) |> merge

    /// The newest version it holds of a replaceable or addressable event, by its kind, author
    /// and "d" ("" for a replaceable kind), as `Event.replaces` judges: relays send older
    /// versions too, and two may be of the same second
    let tryLatest (kind: Kind) (author: AuthorId) (identifier: string) (index: EventIndex) =
        query [ Filter.all |> Filter.address kind author identifier ] index |> Event.newestVersion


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
                authenticate = fun event -> pushToRelay (ClientMessage.CMAuth event)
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
        /// versions: one replaces them only when it replaces their event (`Event.replaces`).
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

    /// The part of a subscription the outbox model (NIP-65) sends to a relay besides its owner's
    /// and the ones it names (`Outbox.readRoutes`)
    type Route = {
        Uri: Uri
        /// What it asks there: each filter's index and the values of it (authors, event ids,
        /// addresses, users) whose events are there. Routes compare by it: filters do not, as
        /// public keys compare by reference.
        Values: Set<int * string>
        /// The filters it asks there: those of the subscription's filters with values there, each
        /// asking for those values only
        Filters: SubscriptionFilter list
    }

    /// Where a subscription goes besides its owner's relays, and what is kept of what it brings
    type SubscriptionOptions = {
        /// Relays it goes to besides its owner's (see RelayReason.Named), connected for it while
        /// it is open if nothing else needs them: the relay hints of a NIP-19 entity, for example
        Relays: Uri list
        /// Whether it also goes where the outbox model (NIP-65) says the events it asks for are,
        /// each relay with its part of the filters (`Outbox.readRoutes`): an author's events on
        /// their write relays, what names an event on its author's read relays and the relays it
        /// was seen on, what tags a user on theirs. Routed again as relay lists and the events it
        /// names arrive; Ndk asks the application's relays for the relay lists it lacks.
        Outbox: bool
        /// Whether the events it brings first are written to the event store. Those of the
        /// accounts, those that tag one and those of the authors they follow are written
        /// whatever it says. Not: what strangers did with the notes on screen, which Ndk holds
        /// while it runs and would fill the store.
        Stored: bool
    }

    module SubscriptionOptions =
        /// Its owner's relays, no others, and what it brings stored
        let defaults = { Relays = []; Outbox = false; Stored = true }

    /// A subscription, who it is for, and the relays it names
    type Subscription = {
        Owner: SubscriptionOwner
        Filters: SubscriptionFilter list
        /// Relays it goes to besides its owner's (see RelayReason.Named): connected for it while
        /// it is open
        Relays: Uri list
        /// None: it goes to its owner's relays and the ones it names. Some: also where the outbox
        /// model (NIP-65) says the events it asks for are (`Outbox.readRoutes`), given the relays
        /// each event it names by id was seen on, by the id's hex
        Outbox: Map<string, Uri list> option
        /// The relays the outbox model adds, by relay key, each with the part of the filters
        /// whose events are there: connected for it while it is open, as the ones it names. Made
        /// again as relay lists, and the events it names, arrive.
        Routes: Map<string, Route>
        /// Whether the events it brings first are written to the store (`SubscriptionOptions.Stored`)
        Stored: bool
    }

    module Subscription =
        /// A subscription that goes where its owner's go, and to these relays
        let create (owner: SubscriptionOwner) (relays: Uri list) (filters: SubscriptionFilter list) =
            { Owner = owner; Filters = filters; Relays = relays; Outbox = None; Routes = Map.empty; Stored = true }

        /// Whether it names this relay (`Relays`), and gets it whole there
        let names (uri: Uri) (subscription: Subscription) =
            let key = relayKey uri
            subscription.Relays |> List.exists (fun named -> relayKey named = key)

    /// Signs events for an account, as `Event.sign` does with its secret key: what Ndk logs in with
    /// on the relays that ask for a login (NIP-42)
    type Signer = Event.UnsignedEvent -> Event

    /// Where an account stands with the connection of a relay it logs in on (NIP-42)
    type AuthStatus =
        /// Something waits for its login, and the relay has not sent the challenge a login answers
        | AwaitingChallenge
        /// Its login is being signed (None), or was sent as this event and waits for the relay's answer
        | Authenticating of EventId option
        /// The relay took its login: it is logged in until the connection ends
        | Authenticated
        /// The relay refused its login or did not answer it, or it could not be signed. It is not
        /// tried again on this connection.
        | AuthenticationFailed of reason: string

    /// An account's login on a relay's connection, and what waits for it
    type AccountAuthentication = {
        Account: AuthorId
        Status: AuthStatus
        /// The subscriptions the relay ended for want of the login (CLOSED "auth-required:"), with
        /// what it said, the latest first: sent again once the account is logged in
        WaitingSubscriptions: (SubscriptionId * string) list
        /// The events the relay refused for want of the login (OK false "auth-required:"), with
        /// what it said, in the order refused: sent again once the account is logged in
        WaitingEvents: (Event * string) list
    }

    /// The logins on a relay's connection (NIP-42), forgotten with the connection. Ndk logs in
    /// only when the relay refuses something for want of a login, as the account it was for.
    type RelayAuthentication = {
        /// The relay's latest challenge, which a login answers
        Challenge: string option
        /// The accounts that log in or tried to, by public key bytes
        Accounts: Map<byte[], AccountAuthentication>
        /// What was sent again after a login, once: refused again for want of one, it is refused
        /// for good. A relay may answer what it got before the login after it took the login.
        ResentSubscriptions: Set<SubscriptionId>
        ResentEvents: Set<EventId>
    }

    module RelayAuthentication =
        let empty =
            { Challenge = None; Accounts = Map.empty; ResentSubscriptions = Set.empty; ResentEvents = Set.empty }

        /// Whether events wait on the relay for an account's login, to be published again
        let isWaitingToPublish (auth: RelayAuthentication) =
            auth.Accounts |> Map.exists (fun _ login -> not login.WaitingEvents.IsEmpty)

    /// Whether a relay refused a subscription or an event for want of a login (NIP-42): what it
    /// said starts with "auth-required:"
    let isAuthRequired (message: string) =
        message.StartsWith("auth-required", StringComparison.OrdinalIgnoreCase)

    let isOwnedBy (account: AuthorId) (subscription: Subscription) =
        match subscription.Owner with
        | Account owner -> AuthorId.equals owner account
        | Application | NamedRelaysOnly -> false

    /// Whether a relay open for these reasons gets this subscription: as one of its owner's
    /// relays, or as a relay it names or the outbox model adds
    let receivesSubscription (subId: SubscriptionId) (subscription: Subscription) (reasons: Set<RelayReason>) =
        receives subscription.Owner reasons || reasons.Contains (Named subId)

    /// The filters a relay open for these reasons gets of a subscription: all of them as one of
    /// its owner's relays or a relay it names, the part the outbox model routes there, or none.
    /// None too for a relay open for the subscription that it no longer names nor routes to, until
    /// `reconcile` takes that reason away. The same list as long as the subscription and its
    /// routes stay: what a relay got can be told from what it gets by reference.
    let filtersOn (subId: SubscriptionId) (uri: Uri) (reasons: Set<RelayReason>) (subscription: Subscription) =
        if receives subscription.Owner reasons then
            subscription.Filters
        elif reasons.Contains (Named subId) then
            if Subscription.names uri subscription then
                subscription.Filters
            else
                match subscription.Routes |> Map.tryFind (relayKey uri) with
                | Some route -> route.Filters
                | None -> []
        else
            []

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
        /// The events Ndk holds, from its store and from relays, found as filters ask
        Events: EventIndex.EventIndex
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
        /// What signs for each account Ndk can log in as (NIP-42), by public key bytes. Set with
        /// SetSigner.
        Signers: Map<byte[], Signer>
        /// The logins on each connected relay, by relay key: none until a relay refuses something
        /// for want of one, or sends its challenge
        Authentication: Map<string, RelayAuthentication>
        /// The authors whose relay list (NIP-65) Ndk asked relays for, by public key bytes, to
        /// route a subscription by the outbox model (`Outbox.readRoutes`): each is asked once
        RelayListsAsked: Set<byte[]>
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
        Events = EventIndex.empty
        Users = Map.empty
        EoseReceived = Map.empty
        ClosedByRelay = Map.empty
        SpamFilter = SpamFilter.acceptAll
        DownloadsProfilePictures = true
        Hidden = []
        FollowersAmongFollows = Map.empty
        Signers = Map.empty
        Authentication = Map.empty
        RelayListsAsked = Set.empty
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
        | Some (Stamp (createdAt, id)) -> Event.replacesAt (event.CreatedAt, event.Id) (createdAt, id)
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
                let routed = subscription.Routes |> Map.values |> Seq.map _.Uri |> Seq.toList
                subscription.Relays @ routed
                |> List.filter isWebSocket
                |> List.fold (add (Named subId)) wanted) listed
        let waitingForLogin =
            state.Authentication |> Map.filter (fun _ auth -> RelayAuthentication.isWaitingToPublish auth) |> Map.keys
        Seq.concat [ Map.keys state.PendingPublishes; Map.keys state.AwaitingOk; waitingForLogin ]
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
    let getsNow (subId: SubscriptionId) (subscription: Subscription) (relay: RelayInfo) =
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

    /// Forgets the logins of the relays no longer connected, and what waits there for a login
    /// that the relay no longer gets: closed, or no longer sent there. A relay that connects again
    /// starts anew. The events that wait for a login keep their relay open (`relayReasons`).
    let forgetAuthentication (state: LibraryState) =
        if Map.isEmpty state.Authentication then
            state
        else
            let connected key =
                state.RelayPool.Relays |> Map.tryFind key |> Option.filter (fun relay -> relay.Status = Connected)
            let gets (relay: RelayInfo) (subId: SubscriptionId, _) =
                state.Subscriptions |> Map.tryFind subId |> Option.exists (fun subscription -> getsNow subId subscription relay)
            let isStale key (auth: RelayAuthentication) =
                match connected key with
                | Some relay ->
                    auth.Accounts |> Map.exists (fun _ login -> login.WaitingSubscriptions |> List.exists (gets relay >> not))
                | None -> true
            if state.Authentication |> Map.exists isStale |> not then
                state
            else
                let kept =
                    state.Authentication
                    |> Map.toList
                    |> List.choose (fun (key, auth) ->
                        connected key
                        |> Option.map (fun relay ->
                            let accounts =
                                auth.Accounts
                                |> Map.map (fun _ login ->
                                    { login with WaitingSubscriptions = login.WaitingSubscriptions |> List.filter (gets relay) })
                            key, { auth with Accounts = accounts }))
                    |> Map.ofList
                { state with Authentication = kept }

    /// The accounts that log in on a relay's connection (NIP-42), or tried to, and where each stands
    let authenticationsOn (uri: Uri) (state: LibraryState) : (AuthorId * AuthStatus) list =
        match state.Authentication |> Map.tryFind (relayKey uri) with
        | Some auth -> [ for login in auth.Accounts.Values -> login.Account, login.Status ]
        | None -> []

    /// What a relay did with a subscription it gets
    type SubscriptionProgress =
        /// Nothing yet: it is sending the events it holds
        | Sending
        /// It sent the events it held (EOSE), and sends the new ones as they come
        | Live
        /// It ended the subscription for want of a login (NIP-42): it is sent again once the
        /// account it is for logged in
        | AwaitingAuthentication
        /// It ended the subscription (CLOSED), saying why
        | Closed of reason: string

    /// A subscription a connected relay gets
    type RelaySubscription = {
        Id: SubscriptionId
        Subscription: Subscription
        /// It goes there only because it names the relay (`RelayReason.Named`), as a relay hint,
        /// or the outbox model routes it there, and not as one of its owner's relays
        Named: bool
        /// The filters the relay got (`filtersOn`): the subscription's, or the part the outbox
        /// model routes there
        Filters: SubscriptionFilter list
        Progress: SubscriptionProgress
    }

    /// The subscriptions a relay gets, in the order of their ids: none while it is not connected
    let subscriptionsOn (uri: Uri) (state: LibraryState) : RelaySubscription list =
        match tryGetRelay uri state.RelayPool with
        | Some relay ->
            let key = relay.Uri.ToString()
            let waitingForLogin =
                match state.Authentication |> Map.tryFind key with
                | Some auth ->
                    auth.Accounts.Values |> Seq.collect (fun login -> login.WaitingSubscriptions |> List.map fst) |> Set.ofSeq
                | None -> Set.empty
            [ for KeyValue (subId, subscription) in state.Subscriptions do
                if getsNow subId subscription relay then
                    let closed = state.ClosedByRelay |> Map.tryFind subId |> Option.bind (Map.tryFind key)
                    let eose = state.EoseReceived |> Map.tryFind subId |> Option.exists (Set.contains key)
                    { Id = subId
                      Subscription = subscription
                      Named = not (receives subscription.Owner relay.Reasons)
                      Filters = filtersOn subId relay.Uri relay.Reasons subscription
                      Progress =
                        match closed with
                        | Some reason -> Closed reason
                        | None when waitingForLogin.Contains subId -> AwaitingAuthentication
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

    /// How many relays of a user's list the outbox model asks, in the list's order: NIP-65 advises
    /// 2 to 4, and some lists name dozens
    let relaysPerUser = 4

    /// How many relays the outbox model adds to one subscription at most
    let maxRoutedRelays = 20

    /// Where the outbox model sends a subscription (`readRoutes`)
    type ReadRoutes = {
        /// The relays, by relay key, each with the part of the filters whose events are there
        Routes: Map<string, Route>
        /// The users whose relay list the routes need, which Ndk does not hold
        Unknown: AuthorId list
    }

    /// The tags that name the events an event answers, quotes or reacts to (NIP-10, NIP-22,
    /// NIP-18, NIP-25), and those that name addressable events by their address
    let private eventTags = [ "e"; "E"; "q" ]
    let private addressTags = [ "a"; "A" ]

    /// The filter asking only for these values of a tag condition (see `Filter.tagConditions`)
    let private restrictTag (name: string) (kept: Set<string>) (filter: SubscriptionFilter) =
        { filter with
            Events = if name = "e" then filter.Events |> List.filter (EventId.toHex >> kept.Contains) else filter.Events
            PubKeys = if name = "p" then filter.PubKeys |> List.filter (AuthorId.toHex >> kept.Contains) else filter.PubKeys
            Tags =
                filter.Tags
                |> List.map (fun (Tag (tagName, values) as tag) ->
                    if tagName = name then Tag (tagName, values |> List.filter kept.Contains) else tag) }

    /// What tells where the events a filter asks for are: each value it names, with the user whose
    /// relays have them and which of their relays, and the relays it was seen on; and the filter
    /// asking for some of those values only. By its authors, their write relays. Otherwise by
    /// the events it names in a tag, the read relays of their authors (what answers an event
    /// tags its author, and goes to their inbox) and the relays they were seen on; by the
    /// addresses, the read relays of their authors; by the users it tags ("p"), their read
    /// relays. None for a filter that names none of them, as one by ids: its events could be anywhere.
    let private routable (authorOf: string -> AuthorId option) (seenOn: Map<string, Uri list>) (filter: SubscriptionFilter) =
        let conditions = Filter.tagConditions filter
        let firstOf names = names |> List.tryPick (fun name -> conditions |> List.tryFind (fst >> (=) name))
        let seen value = seenOn |> Map.tryFind value |> Option.defaultValue []
        if not filter.Authors.IsEmpty then
            let values = [ for author in filter.Authors -> AuthorId.toHex author, Some author, UserMetadata.writeRelays, [] ]
            Some (values, fun (kept: Set<string>) -> { filter with Authors = filter.Authors |> List.filter (AuthorId.toHex >> kept.Contains) })
        else
            let byTag (name, values: string list) (userOf: string -> AuthorId option) (seen: string -> Uri list) =
                Some ([ for value in values -> value, userOf value, UserMetadata.readRelays, seen value ], fun kept -> restrictTag name kept filter)
            match firstOf eventTags, firstOf addressTags, firstOf [ "p" ] with
            | Some condition, _, _ -> byTag condition authorOf seen
            | None, Some condition, _ ->
                byTag condition (Event.parseAddress >> Option.map (fun (_, author, _) -> author)) (fun _ -> [])
            | None, None, Some condition -> byTag condition (AuthorId.parse >> Result.toOption) (fun _ -> [])
            | None, None, None -> None

    /// Where the outbox model (NIP-65) says the events these filters ask for are, besides the
    /// relays the subscription goes to anyway, and the part of the filters each relay gets
    /// (`routable`). `authorOf` finds the author of an event by its id's hex, among the events
    /// Ndk holds; `seenOn` gives the relays an event was seen on, by its id's hex. Every relay
    /// of a value, as its events may be on any of them, up to `relaysPerUser` of a user's
    /// relays and `maxRoutedRelays` relays in all: beyond that, those with the most values the
    /// ones chosen before lack come first. A user without a relay list in `users` adds only
    /// where their events were seen, and is listed in `Unknown`.
    let readRoutes (users: Map<byte[], UserMetadata>) (authorOf: string -> AuthorId option) (seenOn: Map<string, Uri list>) (filters: SubscriptionFilter list) : ReadRoutes =
        let listOf (author: AuthorId) =
            users |> Map.tryFind (AuthorId.toBytes author) |> Option.filter (fun user -> user.RelaysFrom.IsSome)
        let routes = filters |> List.mapi (fun index filter -> index, routable authorOf seenOn filter)
        let wanted =
            [ for index, route in routes do
                match route with
                | Some (values, _) ->
                    for value, user, select, seen in values do
                        let listed =
                            user
                            |> Option.bind listOf
                            |> Option.map (select >> List.filter RelayPool.isWebSocket >> List.truncate relaysPerUser)
                            |> Option.defaultValue []
                        for uri in listed @ (seen |> List.filter RelayPool.isWebSocket) do
                            RelayPool.relayKey uri, uri, (index, value)
                | None -> () ]
        let candidates =
            wanted
            |> List.groupBy (fun (key, _, _) -> key)
            |> List.map (fun (key, entries) ->
                let _, uri, _ = entries.Head
                key, (uri, entries |> List.map (fun (_, _, value) -> value) |> Set.ofList))
            |> Map.ofList
        // Every relay while they fit: a value's events may be on any of its relays. Beyond
        // `maxRoutedRelays`, the relays with values the others lack come first.
        let rec choose (chosen: string list) (covered: Set<int * string>) (left: Map<string, Uri * Set<int * string>>) =
            let best =
                left
                |> Map.toList
                |> List.sortBy (fun (key, (_, values)) -> -(Set.count (Set.difference values covered)), -values.Count, key)
                |> List.tryHead
            match best with
            | Some (key, _) when chosen.Length < maxRoutedRelays ->
                choose (key :: chosen) (Set.union covered (snd left[key])) (Map.remove key left)
            | _ -> chosen
        let routesByRelay =
            choose [] Set.empty candidates
            |> List.map (fun key ->
                let uri, values = candidates[key]
                let filtersThere =
                    routes
                    |> List.choose (fun (index, route) ->
                        route
                        |> Option.bind (fun (_, restrict) ->
                            let kept = values |> Set.filter (fst >> (=) index) |> Set.map snd
                            if kept.IsEmpty then None else Some (restrict kept)))
                key, { Uri = uri; Values = values; Filters = filtersThere })
            |> Map.ofList
        let unknown =
            [ for _, route in routes do
                match route with
                | Some (values, _) ->
                    for _, user, _, _ in values do
                        match user with
                        | Some author when (listOf author).IsNone -> author
                        | _ -> ()
                | None -> () ]
            |> List.distinctBy AuthorId.toHex
        { Routes = routesByRelay; Unknown = unknown }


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
        /// An event Ndk passed on already, which a relay sent again for a subscription that searches
        /// (NIP-50, see `searches`). Passed on to that subscription only: neither stored nor
        /// recorded again.
        | EventReceivedAgain of Uri * SubscriptionId * Event

        // Subscriptions
        /// Subscribe on the relays the owner's subscriptions go to (see SubscriptionOwner), and on
        /// each one that connects later. The filters are sent as given. A subscription with the
        /// same id is replaced.
        | Subscribe of RelayPool.SubscriptionOwner * SubscriptionId * SubscriptionFilter list
        /// Like Subscribe, and also on these relays, connected for it until it is closed (see
        /// RelayReason.Named). A relay hint of a NIP-19 entity, for example.
        | SubscribeOn of RelayPool.SubscriptionOwner * SubscriptionId * Uri list * SubscriptionFilter list
        /// Like Subscribe, with options (`SubscriptionOptions`): relays it names, the outbox
        /// model, whether what it brings is stored. `seenOn` gives the relays each event its
        /// filters name by id was seen on, by the id's hex, which the outbox model routes to.
        | SubscribeWith of RelayPool.SubscriptionOwner * SubscriptionId * SubscriptionOptions * SubscriptionFilter list * seenOn: Map<string, Uri list>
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

        // Logins (NIP-42)
        /// Log in as this account, with what signs for it, on the relays that refuse its
        /// subscriptions or events for want of a login; None: no longer. The application's
        /// subscriptions log in as the first account Ndk has that it can sign for. Subscriptions
        /// relays ended that way before are sent again once it logged in.
        | SetSigner of AuthorId * Signer option
        /// An account's login on a relay's connection, signed to answer this challenge
        | AuthenticationSigned of Uri * RelayClient * challenge: string * Event
        /// An account's login on a relay's connection could not be signed, and why
        | AuthenticationNotSigned of Uri * RelayClient * AuthorId * reason: string
        /// An account's login on a relay's connection took too long, if it is still where it
        /// was then: waiting for the relay's challenge, or for its answer
        | AuthenticationTimedOut of Uri * RelayClient * AuthorId * AuthStatus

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
        /// Sign an account's login on a relay's connection (NIP-42), answering this challenge, and
        /// dispatch AuthenticationSigned with it
        | SignAuthenticationEffect of Uri * RelayClient * challenge: string * AuthorId * Signer
        /// Send a signed login to a relay (AUTH)
        | AuthenticateOnRelayEffect of RelayClient * Event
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

    /// The subscriptions a connected relay starts or stops getting, or gets other filters of,
    /// when the reasons it is open change from `before` to `after`: a relay routed part of a
    /// subscription by the outbox model gets all of it once its owner's subscriptions go there
    let private subscriptionChanges (uri: Uri) (client: RelayClient) (before: Set<RelayReason>) (after: Set<RelayReason>) (state: LibraryState) =
        [ for KeyValue (subId, subscription) in state.Subscriptions do
            let got = filtersOn subId uri before subscription
            let gets = filtersOn subId uri after subscription
            match got.IsEmpty, gets.IsEmpty with
            | true, false -> SubscribeOnRelayEffect (client, subId, gets)
            | false, true -> UnsubscribeOnRelayEffect (client, subId)
            | false, false when not (obj.ReferenceEquals (got, gets)) -> SubscribeOnRelayEffect (client, subId, gets)
            | _ -> () ]

    /// Closes subscriptions on the connected relays that got them
    let private closeSubscriptions (subscriptions: Map<SubscriptionId, Subscription>) (state: LibraryState) =
        [ for KeyValue (subId, subscription) in subscriptions do
            for relay in state.RelayPool.Relays.Values do
                match relay.Status, relay.Client with
                | Connected, Some client when receivesSubscription subId subscription relay.Reasons ->
                    UnsubscribeOnRelayEffect (client, subId)
                | _ -> () ]

    /// Sends a subscription to the connected relays that get it, each the filters it gets
    /// (`filtersOn`). The relays it names or routes to get it once `reconcile` has connected
    /// them, or given them the reason. A subscription with the same id is replaced: it is closed
    /// on the relays the new one does not go to.
    let private send (subId: SubscriptionId) (subscription: Subscription) (state: LibraryState) =
        let previous = state.Subscriptions |> Map.tryFind subId
        let effects =
            [ for relay in state.RelayPool.Relays.Values do
                match relay.Status, relay.Client with
                | Connected, Some client ->
                    let filters = filtersOn subId relay.Uri relay.Reasons subscription
                    if not filters.IsEmpty then
                        SubscribeOnRelayEffect (client, subId, filters)
                    elif previous |> Option.exists (fun old -> not (filtersOn subId relay.Uri relay.Reasons old).IsEmpty) then
                        UnsubscribeOnRelayEffect (client, subId)
                | _ -> () ]
        // Sent again: what relays said of the one it replaces is forgotten, and so is what waited
        // for a login, which the relays will say again if they still want one
        let forgetLogins (auth: RelayAuthentication) =
            { auth with
                Accounts = auth.Accounts |> Map.map (fun _ login -> { login with WaitingSubscriptions = login.WaitingSubscriptions |> List.filter (fst >> (<>) subId) })
                ResentSubscriptions = Set.remove subId auth.ResentSubscriptions }
        { state with
            Subscriptions = Map.add subId subscription state.Subscriptions
            EoseReceived = Map.remove subId state.EoseReceived
            ClosedByRelay = Map.remove subId state.ClosedByRelay
            Authentication = if Map.isEmpty state.Authentication then state.Authentication else state.Authentication |> Map.map (fun _ auth -> forgetLogins auth) },
        effects

    /// The id of the subscription Ndk asks the application's relays with for the relay lists
    /// (NIP-65) the outbox model needs
    let relayListsSubscription : SubscriptionId = "ndk-relay-lists"

    /// Where the outbox model routes a subscription, from what Ndk holds now. None for one that
    /// does not go by it.
    let private routesOf (subscription: Subscription) (state: LibraryState) =
        subscription.Outbox
        |> Option.map (fun seenOn ->
            let authorOf hex =
                EventId.parse hex
                |> Result.toOption
                |> Option.bind (fun id -> EventIndex.tryFind id state.Events)
                |> Option.map _.PubKey
            Outbox.readRoutes state.Users authorOf seenOn subscription.Filters)

    /// Asks the application's relays for the relay lists of these users that Ndk has not asked
    /// for yet (`relayListsSubscription`, closed once every relay answered it). Asked again
    /// while it is open, it asks for the lists it asked for that have not arrived too.
    let private askRelayLists (users: AuthorId list) (state: LibraryState) =
        let fresh = users |> List.filter (fun user -> not (state.RelayListsAsked.Contains (AuthorId.toBytes user)))
        if fresh.IsEmpty then
            state, []
        else
            let waiting =
                state.Subscriptions
                |> Map.tryFind relayListsSubscription
                |> Option.map (fun subscription -> subscription.Filters |> List.collect _.Authors)
                |> Option.defaultValue []
                |> List.filter (fun user -> (getOrCreateUser user state).RelaysFrom.IsNone)
            let asked = fresh |> List.fold (fun asked user -> Set.add (AuthorId.toBytes user) asked) state.RelayListsAsked
            let filter = Filter.all |> Filter.kinds [ Kind.RelayList ] |> Filter.authors (waiting @ fresh)
            send relayListsSubscription (Subscription.create Application [] [ filter ]) { state with RelayListsAsked = asked }

    /// Closes the request for relay lists once every relay answered it
    let private closeAnsweredRelayLists (state: LibraryState) =
        match state.Subscriptions |> Map.tryFind relayListsSubscription with
        | Some subscription when allRelaysReceivedEose relayListsSubscription state ->
            { state with Subscriptions = Map.remove relayListsSubscription state.Subscriptions },
            closeSubscriptions (Map.ofList [ relayListsSubscription, subscription ]) state
        | _ -> state, []

    /// Subscribes, as `send` does, with these options. One that goes by the outbox model also
    /// goes where `Outbox.readRoutes` says, given the relays each event it names by id was seen
    /// on (`seenOn`, by the id's hex), and Ndk asks for the relay lists that needs and it lacks.
    let private subscribe (owner: SubscriptionOwner) (subId: SubscriptionId) (options: SubscriptionOptions) (seenOn: Map<string, Uri list>) (filters: SubscriptionFilter list) (state: LibraryState) =
        let subscription =
            { Subscription.create owner options.Relays filters with
                Outbox = if options.Outbox then Some seenOn else None
                Stored = options.Stored }
        match routesOf subscription state with
        | Some routes ->
            let sent, effects = send subId { subscription with Routes = routes.Routes } state
            let asked, more = askRelayLists routes.Unknown sent
            asked, effects @ more
        | None ->
            send subId subscription state

    /// Whether an event may change where the outbox model routes a subscription: the relay list
    /// Ndk keeps of its author, or an event such a subscription names in a tag, whose author's
    /// relays have what answers it
    let private mayReroute (event: Event) (state: LibraryState) =
        (event.Kind = Kind.RelayList && holdsUserMetadata event state)
        || (state.Subscriptions
            |> Map.exists (fun _ subscription ->
                subscription.Outbox.IsSome
                && (let id = EventId.toHex event.Id
                    subscription.Filters
                    |> List.exists (fun filter ->
                        Filter.tagConditions filter
                        |> List.exists (fun (name, values) -> (name = "e" || name = "E" || name = "q") && List.contains id values)))))

    /// Routes again the subscriptions that go by the outbox model, from what Ndk holds now. The
    /// connected relays whose part changed get it again (a REQ with the same id replaces it),
    /// those that get none now are closed, and the relays it routes to now get it once
    /// `reconcile` has connected them. What relays answered before stays recorded.
    let private reroute (state: LibraryState) =
        let valuesOf (routes: Map<string, Route>) = routes |> Map.map (fun _ route -> route.Values)
        state.Subscriptions
        |> Map.fold (fun (s: LibraryState, effects) subId subscription ->
            match routesOf subscription s with
            | Some routes when valuesOf routes.Routes <> valuesOf subscription.Routes ->
                let rerouted = { subscription with Routes = routes.Routes }
                let changes =
                    [ for relay in s.RelayPool.Relays.Values do
                        match relay.Status, relay.Client with
                        | Connected, Some client ->
                            let got = filtersOn subId relay.Uri relay.Reasons subscription
                            let gets = filtersOn subId relay.Uri relay.Reasons rerouted
                            match got.IsEmpty, gets.IsEmpty with
                            | false, true -> UnsubscribeOnRelayEffect (client, subId)
                            | _, false when not (obj.ReferenceEquals (got, gets)) -> SubscribeOnRelayEffect (client, subId, gets)
                            | _ -> ()
                        | _ -> () ]
                let asked, more = askRelayLists routes.Unknown { s with Subscriptions = Map.add subId rerouted s.Subscriptions }
                asked, effects @ changes @ more
            | _ -> s, effects) (state, [])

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
        let isKnown = EventIndex.contains event.Id state.Events
        let withEvent, recordEffects =
            if isKnown then state, []
            else
                recordUserMetadata event { state with Events = EventIndex.add event state.Events },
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

    // ---- Logins (NIP-42) ----

    /// How long a login has to wait for the relay's challenge, and then for its answer
    let authTimeout = TimeSpan.FromSeconds 10.0

    /// A relay ended a subscription (CLOSED): it counts as its EOSE
    let private closedBy (uri: Uri) (subId: SubscriptionId) (message: string) (state: LibraryState) =
        let closed = recordEose uri subId state |> recordClosed uri subId message
        closed,
        [ SubscriptionClosed (uri, subId, message)
          if allRelaysReceivedEose subId closed then AllEoseReceived subId ]

    let private signerOf (account: AuthorId) (state: LibraryState) =
        state.Signers |> Map.tryFind (AuthorId.toBytes account)

    /// Who logs in when a relay refuses a subscription for want of a login: the account it is
    /// for, and for the application's, the first account Ndk can sign for
    let private loginFor (subscription: Subscription) (state: LibraryState) =
        match subscription.Owner with
        | Account account -> signerOf account state |> Option.map (fun signer -> account, signer)
        | Application | NamedRelaysOnly ->
            state.Accounts |> List.tryPick (fun account -> signerOf account state |> Option.map (fun signer -> account, signer))

    /// Who logs in when a relay refuses an event for want of a login: its author, or, for an
    /// event Ndk cannot sign for, the first account it can sign for. A gift wrap (NIP-59) is
    /// signed by a key made for it, and relays that want a login before they take one want the
    /// sender's real identity.
    let private loginForEvent (event: Event) (state: LibraryState) =
        match signerOf event.PubKey state with
        | Some signer -> Some (event.PubKey, signer)
        | None ->
            state.Accounts |> List.tryPick (fun account -> signerOf account state |> Option.map (fun signer -> account, signer))

    let private authenticationOf (uri: Uri) (state: LibraryState) =
        state.Authentication |> Map.tryFind (relayKey uri) |> Option.defaultValue RelayAuthentication.empty

    let private withAuthentication (uri: Uri) (auth: RelayAuthentication) (state: LibraryState) =
        { state with Authentication = Map.add (relayKey uri) auth state.Authentication }

    let private loginOf (uri: Uri) (account: AuthorId) (state: LibraryState) =
        (authenticationOf uri state).Accounts |> Map.tryFind (AuthorId.toBytes account)

    let private withLogin (uri: Uri) (login: AccountAuthentication) (state: LibraryState) =
        let auth = authenticationOf uri state
        withAuthentication uri { auth with Accounts = Map.add (AuthorId.toBytes login.Account) login auth.Accounts } state

    /// The relay's connection, while it is connected
    let private connectedClient (uri: Uri) (state: LibraryState) =
        match tryGetRelay uri state.RelayPool with
        | Some { Status = Connected; Client = Some client } -> Some client
        | _ -> None

    /// Whether the relay of this connection is connected and holds it
    let private isCurrent (uri: Uri) (client: RelayClient) (state: LibraryState) =
        match tryGetRelay uri state.RelayPool with
        | Some ({ Status = Connected } as relay) -> holds client relay
        | _ -> false

    /// Whether a connected relay gets this subscription
    let private relayGets (uri: Uri) (subId: SubscriptionId) (state: LibraryState) =
        match tryGetRelay uri state.RelayPool, state.Subscriptions |> Map.tryFind subId with
        | Some relay, Some subscription -> getsNow subId subscription relay
        | _ -> false

    /// The filters a relay gets of a subscription (`filtersOn`): its own part when the outbox
    /// model routes it there
    let private filtersOnRelay (uri: Uri) (subId: SubscriptionId) (state: LibraryState) =
        match tryGetRelay uri state.RelayPool, state.Subscriptions |> Map.tryFind subId with
        | Some relay, Some subscription -> filtersOn subId relay.Uri relay.Reasons subscription
        | _ -> []

    /// What a relay refused for want of a login
    type private Refused =
        | RefusedSubscription of SubscriptionId * string
        | RefusedEvent of Event * string

    /// Signs the account's login, answering this challenge. It has `authTimeout` to be answered.
    let private startLogin (uri: Uri) (client: RelayClient) (challenge: string) (signer: Signer) (login: AccountAuthentication) =
        { login with Status = Authenticating None },
        [ SignAuthenticationEffect (uri, client, challenge, login.Account, signer)
          DispatchAfter (authTimeout, AuthenticationTimedOut (uri, client, login.Account, Authenticating None)) ]

    /// The account logged in: what waited for it is sent again, once
    let private loggedIn (uri: Uri) (client: RelayClient) (login: AccountAuthentication) (state: LibraryState) =
        let subscriptions =
            login.WaitingSubscriptions
            |> List.rev
            |> List.choose (fun (subId, _) ->
                if relayGets uri subId state then Some (subId, filtersOnRelay uri subId state) else None)
        let auth = authenticationOf uri state
        let resent =
            { auth with
                Accounts = Map.add (AuthorId.toBytes login.Account) { login with Status = Authenticated; WaitingSubscriptions = []; WaitingEvents = [] } auth.Accounts
                ResentSubscriptions = subscriptions |> List.fold (fun ids (subId, _) -> Set.add subId ids) auth.ResentSubscriptions
                ResentEvents = login.WaitingEvents |> List.fold (fun ids (event, _) -> Set.add event.Id ids) auth.ResentEvents }
        login.WaitingEvents
        |> List.fold (fun (s, effects) (event, _) ->
            let sent, more = sendOn uri client event s
            sent, effects @ more)
            (withAuthentication uri resent state,
             [ for subId, filters in subscriptions -> SubscribeOnRelayEffect (client, subId, filters) ])

    /// The account could not log in: what waited for it is refused for good, with what the relay
    /// said when it refused it
    let private loginFailed (uri: Uri) (login: AccountAuthentication) (reason: string) (state: LibraryState) =
        let failed = withLogin uri { login with Status = AuthenticationFailed reason; WaitingSubscriptions = []; WaitingEvents = [] } state
        let closed, closeEffects =
            login.WaitingSubscriptions
            |> List.rev
            |> List.fold (fun (s, effects) (subId, message) ->
                if relayGets uri subId s then
                    let closed, more = closedBy uri subId message s
                    closed, effects @ more
                else s, effects) (failed, [])
        closed,
        closeEffects @ [ for event, message in login.WaitingEvents -> NotifyAckListeners (uri, event.Id, false, message, state.Listeners.OnAck) ]

    /// Keeps what a relay refused for want of the account's login until it logs in, and starts
    /// its login if it has not: at once when the relay sent its challenge, else once it does
    let private waitForLogin (uri: Uri) (client: RelayClient) (account: AuthorId) (signer: Signer) (refused: Refused) (state: LibraryState) =
        let login, isNew =
            match loginOf uri account state with
            | Some login -> login, false
            | None -> { Account = account; Status = AwaitingChallenge; WaitingSubscriptions = []; WaitingEvents = [] }, true
        let waiting =
            match refused with
            | RefusedSubscription (subId, message) ->
                { login with WaitingSubscriptions = (subId, message) :: (login.WaitingSubscriptions |> List.filter (fst >> (<>) subId)) }
            | RefusedEvent (event, message) ->
                let others = login.WaitingEvents |> List.filter (fun (waiting, _) -> waiting.Id <> event.Id)
                { login with WaitingEvents = others @ [ event, message ] }
        match isNew, (authenticationOf uri state).Challenge with
        | true, Some challenge ->
            let started, effects = startLogin uri client challenge signer waiting
            withLogin uri started state, effects
        | true, None ->
            withLogin uri waiting state,
            [ DispatchAfter (authTimeout, AuthenticationTimedOut (uri, client, account, AwaitingChallenge)) ]
        | false, _ ->
            withLogin uri waiting state, []

    /// A relay ended a subscription. For want of a login, it waits for the login of the account it
    /// is for, unless that account cannot log in, failed to, or logged in and it was sent again
    /// already. Otherwise it is closed: that counts as its EOSE.
    let private subscriptionClosed (uri: Uri) (subId: SubscriptionId) (message: string) (state: LibraryState) =
        let login =
            match connectedClient uri state, state.Subscriptions |> Map.tryFind subId with
            | Some client, Some subscription when isAuthRequired message && relayGets uri subId state ->
                loginFor subscription state |> Option.map (fun (account, signer) -> client, subscription, account, signer)
            | _ -> None
        match login with
        | Some (client, subscription, account, signer) ->
            let auth = authenticationOf uri state
            match loginOf uri account state |> Option.map _.Status with
            | None | Some AwaitingChallenge | Some (Authenticating _) ->
                waitForLogin uri client account signer (RefusedSubscription (subId, message)) state
            | Some Authenticated when not (auth.ResentSubscriptions.Contains subId) ->
                // Sent before the login, and answered after the relay took it
                withAuthentication uri { auth with ResentSubscriptions = Set.add subId auth.ResentSubscriptions } state,
                [ SubscribeOnRelayEffect (client, subId, filtersOnRelay uri subId state) ]
            | Some Authenticated | Some (AuthenticationFailed _) ->
                closedBy uri subId message state
        | None ->
            closedBy uri subId message state

    /// A relay answered an event published on it. Refused for want of a login, it waits for the
    /// login of its author (`loginForEvent`), as `subscriptionClosed` says for a subscription. The ack listeners
    /// hear only what is final.
    let private eventAnswered (uri: Uri) (eventId: EventId) (accepted: bool) (message: string) (state: LibraryState) =
        let refusal awaited = awaited, [ NotifyAckListeners (uri, eventId, accepted, message, state.Listeners.OnAck) ]
        match stopAwaiting uri eventId state with
        | Some awaited when not accepted && isAuthRequired message ->
            let event = EventIndex.tryFind eventId awaited.Events
            match connectedClient uri awaited, event with
            | Some client, Some event ->
                match loginForEvent event awaited with
                | Some (account, signer) ->
                    let auth = authenticationOf uri awaited
                    match loginOf uri account awaited |> Option.map _.Status with
                    | None | Some AwaitingChallenge | Some (Authenticating _) ->
                        waitForLogin uri client account signer (RefusedEvent (event, message)) awaited
                    | Some Authenticated when not (auth.ResentEvents.Contains eventId) ->
                        // Sent before the login, and answered after the relay took it
                        sendOn uri client event (withAuthentication uri { auth with ResentEvents = Set.add eventId auth.ResentEvents } awaited)
                    | Some Authenticated | Some (AuthenticationFailed _) -> refusal awaited
                | None -> refusal awaited
            | _ -> refusal awaited
        | awaited -> refusal (awaited |> Option.defaultValue state)

    /// The login sent to a relay as this event, if it is one
    let private loginSentAs (uri: Uri) (eventId: EventId) (state: LibraryState) =
        (authenticationOf uri state).Accounts.Values
        |> Seq.tryFind (fun login -> login.Status = Authenticating (Some eventId))

    /// A relay sent its challenge: the accounts that waited for it log in
    let private challengeReceived (uri: Uri) (challenge: string) (state: LibraryState) =
        match connectedClient uri state with
        | Some client ->
            let auth = { authenticationOf uri state with Challenge = Some challenge }
            auth.Accounts.Values
            |> Seq.filter (fun login -> login.Status = AwaitingChallenge)
            |> Seq.fold (fun (s, effects) login ->
                match signerOf login.Account s with
                | Some signer ->
                    let started, more = startLogin uri client challenge signer login
                    withLogin uri started s, effects @ more
                | None ->
                    let failed, more = loginFailed uri login "the app can no longer sign for the account" s
                    failed, effects @ more) (withAuthentication uri auth state, [])
        | None ->
            state, []

    /// The subscriptions relays ended for want of a login before the account could log in, which
    /// it can now: they wait for its login, as if just ended
    let private closedBeforeSigner (account: AuthorId) (state: LibraryState) =
        let key = AuthorId.toBytes account
        [ for KeyValue (subId, relays) in state.ClosedByRelay do
            match state.Subscriptions |> Map.tryFind subId with
            | Some subscription when loginFor subscription state |> Option.exists (fun (login, _) -> AuthorId.toBytes login = key) ->
                for KeyValue (relay, message) in relays do
                    let uri = Uri relay
                    if isAuthRequired message && relayGets uri subId state && (loginOf uri account state).IsNone then
                        relay, uri, subId, message
            | _ -> () ]
        |> List.fold (fun (s: LibraryState, effects) (relay, uri, subId, message) ->
            let reopened =
                { s with
                    EoseReceived = s.EoseReceived |> Map.change subId (Option.map (Set.remove relay))
                    ClosedByRelay = s.ClosedByRelay |> Map.change subId (Option.map (Map.remove relay)) }
            let waiting, more = subscriptionClosed uri subId message reopened
            waiting, effects @ more) (state, [])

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
                    let subscriptionEffects = subscriptionChanges relay.Uri client relay.Reasons reasons state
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

    /// Whether a subscription searches (NIP-50). What a search finds is the search's: the events
    /// its relays send are passed on to it even when another subscription brought them first, as
    /// a search for a note the feed shows must find it. Ndk passes every other event on once.
    let searches (subscription: Subscription) =
        subscription.Filters |> List.exists (fun filter -> filter.Search.IsSome)

    /// Whether a subscription is open and searches: what its relays send is passed on to it again
    let wantsEventsAgain (subId: SubscriptionId) (state: LibraryState) =
        state.Subscriptions |> Map.tryFind subId |> Option.exists searches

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

    /// Whether an event a relay sent for a subscription is written to the store: always, unless
    /// the subscription's are not stored (`SubscriptionOptions.Stored`). Then only an account's,
    /// one that tags an account ("p"), or one of an author the accounts follow: what the feed and
    /// the notifications read from the store.
    let private isStored (subId: SubscriptionId) (event: Event) (state: LibraryState) =
        match state.Subscriptions |> Map.tryFind subId with
        | Some subscription when not subscription.Stored ->
            let author = AuthorId.toBytes event.PubKey
            let accounts = state.Accounts |> List.map AuthorId.toHex
            isAccount event.PubKey state
            || event.Tags |> List.exists (function Tag ("p", key :: _) -> List.contains key accounts | _ -> false)
            || state.Accounts |> List.exists (fun account -> (getOrCreateUser account state).Follows |> List.exists ((=) author))
        | _ -> true

    /// Keeps an event a relay sent, records what it says of its author and passes it on
    let private receive (uri: Uri) (subId: SubscriptionId) (event: Event) (state: LibraryState) =
        let newEvents = EventIndex.add event state.Events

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
        // Only persist events from real relays (not from cache reload), and of a subscription
        // whose events are not stored only what concerns the accounts
        let persistEffect =
            if isWebSocket uri && (isStored subId event state) then Some (PersistEvent event)
            else None
        let effects =
            notifyEffect :: (imageFetchEffect |> Option.toList) @ (persistEffect |> Option.toList)
        // Where the outbox model routes subscriptions may change with it: it is a relay list,
        // or its author has what answers it
        if mayReroute event newState then
            let rerouted, routeEffects = reroute newState
            rerouted, effects @ routeEffects
        else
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
                // No one is logged in on a new connection
                let connected =
                    { state with
                        RelayPool = updateRelayStatus uri Connected (Some client) state.RelayPool
                        Authentication = Map.remove (relayKey uri) state.Authentication }
                // The subscriptions its reasons call for: none when it is open only to publish
                let subscriptionEffects = subscriptionChanges uri client Set.empty relay.Reasons state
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
                // The events it had not answered will not be answered, nor will those that waited
                // for a login be sent again
                let key = relayKey uri
                let unanswered = state.AwaitingOk |> Map.tryFind key |> Option.defaultValue Set.empty
                let waitingForLogin =
                    (authenticationOf uri state).Accounts.Values |> Seq.collect (fun login -> login.WaitingEvents |> List.map (fst >> _.Id))
                let refusals =
                    [ for eventId in Seq.append unanswered waitingForLogin -> NotifyAckListeners (uri, eventId, false, error, state.Listeners.OnAck) ]
                let failed, effects =
                    failRelay uri error { state with AwaitingOk = Map.remove key state.AwaitingOk; Authentication = Map.remove key state.Authentication }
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
                match loginSentAs uri eventId state, connectedClient uri state with
                // The answer to a login: the app did not publish it
                | Some login, Some client when success ->
                    loggedIn uri client login state
                | Some login, _ ->
                    let reason = if String.IsNullOrWhiteSpace message then "the relay refused it" else message
                    loginFailed uri login reason state
                | None, _ ->
                    eventAnswered uri eventId success message state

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
                // Treated as EOSE (some relays send CLOSED instead), unless it waits for a login
                subscriptionClosed uri subId message state

            | RMAuth challenge ->
                challengeReceived uri challenge state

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

        | EventReceivedAgain (uri, subId, event) ->
            // Judged anew: it may have come from the store, judged by an older filter. What the
            // filter refuses now stays where it is: Ndk holds it, and the other subscriptions had it.
            if wantsEventsAgain subId state && judge uri subId event state = SpamFilter.Accept then
                state, [ NotifyEventListeners (uri, subId, event, state.Listeners.OnEvent) ]
            else
                state, []

        // ---- Subscriptions ----
        | Subscribe (owner, subId, filters) ->
            subscribe owner subId SubscriptionOptions.defaults Map.empty filters state

        | SubscribeOn (owner, subId, relays, filters) ->
            subscribe owner subId { SubscriptionOptions.defaults with Relays = relays } Map.empty filters state

        | SubscribeWith (owner, subId, options, filters, seenOn) ->
            subscribe owner subId options seenOn filters state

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

        // ---- Logins ----
        | SetSigner (account, Some signer) ->
            closedBeforeSigner account { state with Signers = Map.add (AuthorId.toBytes account) signer state.Signers }

        | SetSigner (account, None) ->
            { state with Signers = Map.remove (AuthorId.toBytes account) state.Signers }, []

        | AuthenticationSigned (uri, client, challenge, event) ->
            match loginOf uri event.PubKey state, (authenticationOf uri state).Challenge with
            | Some ({ Status = Authenticating None } as login), current when isCurrent uri client state ->
                match current with
                | Some newer when newer <> challenge ->
                    // The relay sent another challenge meanwhile, which the login has to answer
                    match signerOf login.Account state with
                    | Some signer -> state, [ SignAuthenticationEffect (uri, client, newer, login.Account, signer) ]
                    | None -> loginFailed uri login "the app can no longer sign for the account" state
                | _ ->
                    withLogin uri { login with Status = Authenticating (Some event.Id) } state,
                    [ AuthenticateOnRelayEffect (client, event) ]
            | _ ->
                state, []

        | AuthenticationNotSigned (uri, client, account, reason) ->
            match loginOf uri account state with
            | Some ({ Status = Authenticating None } as login) when isCurrent uri client state ->
                loginFailed uri login $"it could not be signed: {reason}" state
            | _ ->
                state, []

        | AuthenticationTimedOut (uri, client, account, waitedFor) ->
            match loginOf uri account state with
            | Some login when isCurrent uri client state ->
                match waitedFor, login.Status with
                | AwaitingChallenge, AwaitingChallenge ->
                    loginFailed uri login "the relay wants a login but sent no challenge" state
                | Authenticating _, Authenticating _ ->
                    loginFailed uri login "timed out: the relay did not answer the login" state
                | _ ->
                    state, []
            | _ ->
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

                subscribe (Account account) "profiles" SubscriptionOptions.defaults Map.empty [metadataFilter] state

        // Phase 2: After user-events EOSE, fetch metadata for authors we don't have yet
        | FetchUnknownAuthorProfiles ->
            // Collect all unique authors from text notes that we don't have
            let unknownAuthors =
                EventIndex.query [ Filter.all |> Filter.notes ] state.Events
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

                subscribe Application "profiles" SubscriptionOptions.defaults Map.empty [metadataFilter] state

        // Phase 3: Fetch replies, referenced events, reposts, and reactions
        | FetchRelatedEvents ->
            let notes = EventIndex.query [ Filter.all |> Filter.notes ] state.Events
            // Collect all note IDs from user's text events
            let noteIds = notes |> List.map (fun e -> e.Id)

            // Collect referenced event IDs from tags, excluding events we already have
            let referencedEventIds =
                notes
                |> List.collect (fun e -> Tag.findEvents e.Tags)
                |> List.filter (fun eid -> not (EventIndex.contains eid state.Events))
                |> List.distinct

            // Collect referenced author IDs from tags (those we don't have metadata for)
            let referencedAuthors =
                notes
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

                subscribe Application "related" SubscriptionOptions.defaults Map.empty filters state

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
    /// with why each relay should be open (once the request for relay lists is closed, when
    /// every relay answered it), and what relays said of the subscriptions they no
    /// longer get is forgotten, as are the logins of the relays no longer connected.
    let update (msg: Msg) (state: LibraryState) : LibraryState * Effect list =
        let newState, effects = step msg state
        let judged, releaseEffects = judgeHiddenAgain state newState
        let answered, closeEffects = closeAnsweredRelayLists judged
        let reconciled, poolEffects = reconcile answered
        reconciled |> forgetClosed |> forgetAuthentication, effects @ releaseEffects @ closeEffects @ poolEffects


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
        // Whether a subscription wants the events Ndk passed on already (`Update.wantsEventsAgain`)
        (wantsEventsAgain: SubscriptionId -> bool)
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
                            // Asked here, so that the agent does not hear of every copy relays send
                            elif wantsEventsAgain subId then
                                dispatch (EventReceivedAgain (uri, subId, event))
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

            | SignAuthenticationEffect (uri, client, challenge, account, signer) ->
                try
                    let login = Event.createAuthentication uri challenge |> signer
                    if AuthorId.equals login.PubKey account then
                        dispatch (AuthenticationSigned (uri, client, challenge, login))
                    else
                        dispatch (AuthenticationNotSigned (uri, client, account, "it was signed for another key"))
                with ex ->
                    dispatch (AuthenticationNotSigned (uri, client, account, ex.Message))

            | AuthenticateOnRelayEffect (client, event) ->
                client.authenticate event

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
                    do! executeEffect seenEvents wantsEventsAgain imageCache eventStore cancellationToken dispatch connector onAllEose onSubscriptionClosed eff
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
        /// Every event Ndk holds, newest first: from its store and from relays, those the spam
        /// filter accepted
        GetEvents: unit -> Event list
        /// The events Ndk holds that match any of these filters, newest first, each filter's
        /// limit applied to what it matches: what relays holding them would send
        /// (`EventIndex.query`, NIP-01; a search, NIP-50, is not judged)
        Query: SubscriptionFilter list -> Event list
        /// The event Ndk holds with this id
        TryGetEvent: EventId -> Event option
        /// The newest version Ndk holds of a replaceable or addressable event, by its kind,
        /// author and "d" ("" for a replaceable kind), as `Event.replaces` judges
        TryGetLatest: Kind -> AuthorId -> string -> Event option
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
        /// Like Subscribe, with options: relays it names, the outbox model (NIP-65), whether what
        /// it brings is stored (see SubscriptionOptions)
        SubscribeWith: SubscriptionOwner -> SubscriptionId -> SubscriptionOptions -> SubscriptionFilter list -> unit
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
        /// Log in as this account (NIP-42), with what signs for it, on the relays that refuse its
        /// subscriptions or events for want of a login, and send them again; None: no longer.
        /// The application's subscriptions log in as the first account Ndk can sign for.
        SetSigner: AuthorId -> Signer option -> unit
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

        // Create initial state with cached events and the user metadata they carry. Events are
        // applied oldest first, so the newest profile, contacts and relay list of each author win.
        let initialState =
            cachedEvents
            |> List.sortBy _.CreatedAt
            |> List.fold (fun state event -> recordUserMetadata event state)
                { State.empty connector with Events = EventIndex.ofList cachedEvents }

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

        // Read from the state as of the last message, as the queries are
        let wantsEventsAgain subId = wantsEventsAgain subId (Volatile.Read(&current.contents))

        let agent = MailboxProcessor<Msg>.Start(fun inbox ->
            let rec loop (state: LibraryState) = async {
                let! msg = inbox.Receive()
                let newState, effects = update msg state
                Volatile.Write(&current.contents, newState)

                for effect in effects do
                    let execution =
                        executeEffect seenEvents wantsEventsAgain imageCache eventStore cancellationToken inbox.Post connector onAllEose onSubscriptionClosed effect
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
            GetEvents = fun () -> EventIndex.toList (getState().Events)
            Query = fun filters -> EventIndex.query filters (getState().Events)
            TryGetEvent = fun eventId -> EventIndex.tryFind eventId (getState().Events)
            TryGetLatest = fun kind author identifier -> EventIndex.tryLatest kind author identifier (getState().Events)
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
            SubscribeWith = fun owner subId options filters ->
                // The relays each event it names by id was seen on, by the id's hex, for the outbox model
                let seenOn =
                    if not options.Outbox then
                        Map.empty
                    else
                        filters
                        |> List.collect (fun filter ->
                            Filter.tagConditions filter
                            |> List.filter (fun (name, _) -> name = "e" || name = "E" || name = "q")
                            |> List.collect snd)
                        |> List.distinct
                        |> List.choose (fun hex ->
                            EventId.parse hex
                            |> Result.toOption
                            |> Option.map (fun id -> hex, SeenEvents.getRelays id seenEvents |> List.filter isWebSocket))
                        |> List.filter (fun (_, relays) -> not relays.IsEmpty)
                        |> Map.ofList
                dispatch (SubscribeWith (owner, subId, options, filters, seenOn))
            Unsubscribe = fun subId -> dispatch (Unsubscribe subId)
            Publish = fun event -> dispatch (Publish event)
            PublishTo = fun uris event -> dispatch (PublishTo (uris, event))
            SetSpamFilter = fun filter -> dispatch (SetSpamFilter filter)
            SetProfilePictureDownloads = fun on -> dispatch (SetProfilePictureDownloads on)
            SetSigner = fun account signer -> dispatch (SetSigner (account, signer))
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
