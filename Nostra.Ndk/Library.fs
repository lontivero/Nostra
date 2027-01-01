namespace Nostra.Ndk

open System
open System.IO
open System.Net.NetworkInformation
open System.Net.WebSockets
open System.Threading
open Nostra
open Nostra.Client
open Nostra.Client.Request
open Nostra.Client.Communication
open Nostra.Client.Response

// ============================================================================
// LIBRARY - The main agent that ties everything together
// ============================================================================
module Library =
    open State
    open Msg
    open Effect
    open Update
    open Receiving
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
        /// or loses its connection (see Connections.retryDelay). A relay that failed is tried again at once.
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
        /// subscription that does not ask for them by id or author (see Receiving.judgeHeld): for the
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
