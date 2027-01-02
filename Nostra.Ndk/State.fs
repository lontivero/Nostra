namespace Nostra.Ndk

open System
open System.Net.WebSockets
open Nostra
open Nostra.Client
open Nostra.Client.Request
open Nostra.Client.Communication
open Nostra.Client.Response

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
        /// The users, by their key's bytes, whose relay lists its routes need and Ndk did not
        /// hold when they were made (`ReadRoutes.Unknown`): it is not answered while the request
        /// for relay lists asks for one of them (`allRelaysReceivedEose`)
        LacksRelayLists: Set<byte[]>
        /// Whether the events it brings first are written to the store (`SubscriptionOptions.Stored`)
        Stored: bool
    }

    module Subscription =
        /// A subscription that goes where its owner's go, and to these relays
        let create (owner: SubscriptionOwner) (relays: Uri list) (filters: SubscriptionFilter list) =
            { Owner = owner; Filters = filters; Relays = relays; Outbox = None; Routes = Map.empty; LacksRelayLists = Set.empty; Stored = true }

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
        /// key: how long it waits to be tried again (`Connections.retryDelay`). Forgotten once a
        /// connection lasts (`Connections.steadyAfter`), or once nothing needs the relay.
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

    /// The id of the subscription Ndk asks the application's relays with for the relay lists
    /// (NIP-65) the outbox model needs
    let relayListsSubscription : SubscriptionId = "ndk-relay-lists"

    // Whether the request for relay lists, still open, asks for one that the subscription's
    // routes lack: where the outbox model sends it is not known yet
    let private awaitsRelayLists (subscription: Subscription) (state: LibraryState) =
        not subscription.LacksRelayLists.IsEmpty
        && (match state.Subscriptions |> Map.tryFind relayListsSubscription with
            | Some lists ->
                lists.Filters
                |> List.exists (fun filter -> filter.Authors |> List.exists (fun author -> subscription.LacksRelayLists.Contains (AuthorId.toBytes author)))
            | None -> false)

    /// Check if all connected relays that got a subscription have sent EOSE for it. The relays it
    /// names are waited for while they connect too: they get it once connected. A relay connecting
    /// again after it failed is not: it stopped being waited for when it failed. One routed by the
    /// outbox model is not answered while the relay lists it lacks are asked for: the relays
    /// they name get it as they arrive (a one-shot fetch closed at the first EOSEs never reached
    /// the relays of an author whose list Ndk lacked).
    let allRelaysReceivedEose (subId: SubscriptionId) (state: LibraryState) =
        match state.Subscriptions |> Map.tryFind subId with
        | Some subscription when awaitsRelayLists subscription state -> false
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
