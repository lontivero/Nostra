namespace Nostra.Ndk

open System
open Nostra
open Nostra.Client
open Nostra.Client.Request
open Nostra.Client.Communication
open Nostra.Client.Response

// ============================================================================
// UPDATE - Pure state transition function
// ============================================================================
module Update =
    open State
    open Msg
    open Effect
    open RelayPool
    open Subscriptions
    open Publishing
    open Connections
    open Logins
    open Receiving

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

    /// Pure function: (State, Msg) -> (State, Effect list). After every message the hidden
    /// events are judged again if what the filter goes by changed, the pool is brought in line
    /// with why each relay should be open (once the request for relay lists is closed, when
    /// every relay answered it), and what relays said of the subscriptions they no
    /// longer get is forgotten, as are the logins of the relays no longer connected.
    let update (msg: Msg) (state: LibraryState) : LibraryState * Effect list =
        let newState, effects = step msg state
        let judged, releaseEffects = judgeHiddenAgain (profileAuthor msg) state newState
        let answered, closeEffects = closeAnsweredRelayLists judged
        let reconciled, poolEffects = reconcile answered
        reconciled |> forgetClosed |> forgetAuthentication, effects @ releaseEffects @ closeEffects @ poolEffects
