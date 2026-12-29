namespace Nostra.Desktop

open System
open System.Collections.Concurrent
open System.Threading
open Nostra
open Nostra.Client
open Nostra.Ndk

/// Adapter between the Desktop app and Nostra.Ndk. Every relay operation of the app goes
/// through this module. Code that works around something Ndk does not offer is marked
/// "Ndk gap".
module NdkClient =

    /// Callbacks the app registers to hear from Ndk. They run on Ndk's threads.
    /// Relay URLs are the strings the app connected with.
    type Handlers = {
        /// An event, with the subscription that brought it and that subscription's account
        /// (None: a subscription for the app, or one the app did not make)
        OnEvent: string -> SubscriptionId -> AuthorId option -> Event -> unit
        OnEose: string -> SubscriptionId -> unit
        OnAllEose: SubscriptionId -> unit
        OnNotice: string -> string -> unit
        /// A relay ended a subscription (CLOSED), with its reason, which may be empty
        OnSubscriptionClosed: string -> SubscriptionId -> string -> unit
        /// A relay's answer to an event published on it: accepted or not, and the relay's message.
        /// Relays that cannot be reached, or do not answer in time, count as refusing it.
        OnPublishResult: string -> EventId -> bool -> string -> unit
    }

    /// The part of Ndk's state the app shows: relay statuses, keyed like Ndk's relay pool,
    /// the number of open subscriptions, the number of events Ndk holds, and the subscriptions
    /// each connected relay gets and the accounts that logged in on it (NIP-42) or tried to,
    /// keyed like the statuses.
    type Snapshot = {
        Relays: Map<string, RelayPool.RelayStatus>
        Subscriptions: int
        StoredEvents: int
        RelaySubscriptions: Map<string, State.RelaySubscription list>
        /// Only the connected relays where an account logged in or tried to: a relay that wanted
        /// no login is not in it
        RelayLogins: Map<string, (AuthorId * State.AuthStatus) list>
    }

    /// A handle to a running Ndk library. Two handles are equal only when they are the same one.
    [<ReferenceEquality>]
    type NdkClient = {
        Library: Library.Library
        Images: ImageCache.ImageCache
        AllEoseHandler: (SubscriptionId -> unit) ref
        SubscriptionClosedHandler: (string -> SubscriptionId -> string -> unit) ref
        /// The account of each subscription the app made, None for the app's own. Kept once the
        /// subscription is closed: relays may still send its events for a while.
        Owners: ConcurrentDictionary<SubscriptionId, AuthorId option>
        /// What goes between the app and its relays, for the relay traffic panel
        Traffic: RelayTraffic.Recorder
    }

    let private tryUri (url: string) =
        match Uri.TryCreate(url, UriKind.Absolute) with
        | true, uri -> Option.ofObj uri
        | _ -> None

    /// Ndk gap: RelayPool.defaultConnector has no connect timeout and waits for the close
    /// handshake on disconnect. The core connector (3 s timeout, aborts on close) is injected.
    let coreConnector: RelayPool.ConnectToRelay = fun uri _ -> Client.connectToRelay uri

    /// What the ids of Search's subscriptions start with (NIP-50 searches)
    let searchPrefix = "search"

    /// One of Search's subscriptions, which look for what notes and profiles say
    let isSearchSubscription (subscriptionId: SubscriptionId) =
        subscriptionId.StartsWith(searchPrefix + "-")

    /// What the ids of a relay's feed start with ("Feed" on a relay's page: the notes the relay
    /// has, whoever posted them). A list of notes, as its "notes-" says.
    let relayFeedPrefix = "notes-relay"

    /// A relay's feed, which shows what the relay sends as it is: the spam filter hides none of it
    let isRelayFeedSubscription (subscriptionId: SubscriptionId) =
        subscriptionId.StartsWith(relayFeedPrefix + "-")

    /// The subscriptions whose events the spam filter does not judge as it judges the others'
    /// (Search's, a relay's feed). Another use of their events, as a notification, judges them
    /// with `accepted`.
    let isUncurated (subscriptionId: SubscriptionId) =
        isSearchSubscription subscriptionId || isRelayFeedSubscription subscriptionId

    /// The app's spam filter. Ndk does not judge the account's events or what a subscription asks
    /// for by id or author (the feed, an author's page). The account and the authors it follows
    /// are trusted. Other notes, and comments (NIP-22, which threads show as replies), are hidden
    /// when they are:
    /// - dated more than 15 minutes ahead (strfry's default limit): they would stay at the top;
    /// - mentioning more than 30 authors: replies deep in a thread mention its people, but rarely
    ///   that many;
    /// - tagged with more than 20 hashtags;
    /// - by an author none of the authors the account follows follows (web of trust): the app
    ///   asks for their follow lists (`NostrService.fetchFollowLists`). A note hidden before
    ///   they arrive shows up when they do.
    ///   Not what Search finds (`isSearchSubscription`): a search is for what anyone said.
    /// A relay's feed (`isRelayFeedSubscription`) is not judged at all: it shows the relay as it is.
    let spamFilter : SpamFilter.SpamFilter =
        let forNotes = SpamFilter.Rule.forKinds [ Kind.Text; Kind.Comment ]
        SpamFilter.ofRules [
            // First, as the first verdict wins
            fun context _ -> if isRelayFeedSubscription context.SubscriptionId then Some SpamFilter.Accept else None
            SpamFilter.Rule.trustFollows
            SpamFilter.Rule.notFromTheFuture (fun () -> DateTime.UtcNow) (TimeSpan.FromMinutes 15.0)
            |> forNotes
            SpamFilter.Rule.maxMentions 30 |> forNotes
            SpamFilter.Rule.maxHashtags 20 |> forNotes
            // What a search finds is from anyone: the web of trust would leave only the authors
            // the account's follows follow. The rules above still apply.
            fun context _ -> if isSearchSubscription context.SubscriptionId then Some SpamFilter.Accept else None
            SpamFilter.Rule.webOfTrust 1 |> forNotes
        ]

    /// A library that keeps its pictures in `cacheDir` and its events in `eventStore`, and
    /// judges what relays send with `spamFilter`. What goes between it and its relays is recorded
    /// (`Traffic`).
    let createWith (connector: RelayPool.ConnectToRelay) (cacheDir: string) (eventStore: EventStore.EventStore) : NdkClient =
        // Library.create takes the all-EOSE and CLOSED handlers up front, before the app can dispatch.
        let allEoseHandler = ref (fun (_: SubscriptionId) -> ())
        let subscriptionClosedHandler = ref (fun (_: string) (_: SubscriptionId) (_: string) -> ())
        let traffic = RelayTraffic.create ()
        let library =
            Library.create
                (RelayTraffic.recording traffic connector)
                cacheDir
                eventStore
                (fun subscriptionId -> allEoseHandler.Value subscriptionId)
                (fun (uri: Uri) subscriptionId reason -> subscriptionClosedHandler.Value uri.OriginalString subscriptionId reason)
                CancellationToken.None
        // Before anything is connected, so that no event comes unjudged
        library.SetSpamFilter spamFilter
        { Library = library
          Images = ImageCache.create cacheDir
          AllEoseHandler = allEoseHandler
          SubscriptionClosedHandler = subscriptionClosedHandler
          Owners = ConcurrentDictionary ()
          Traffic = traffic }

    /// The app's library. Ndk stores every event it receives from relays and reloads them at startup.
    let create () : NdkClient =
        createWith coreConnector Library.defaultCacheDir (EventStore.createFileStore Library.defaultEventsCachePath)

    /// The account a subscription the app made is for (None: the app's own, or not the app's)
    let subscriptionOwner (subscriptionId: SubscriptionId) (ndk: NdkClient) =
        match ndk.Owners.TryGetValue subscriptionId with
        | true, owner -> owner
        | _ -> None

    /// Registers the app's callbacks. Call it once, before connecting or subscribing.
    let attach (handlers: Handlers) (ndk: NdkClient) =
        ndk.AllEoseHandler.Value <- handlers.OnAllEose
        ndk.SubscriptionClosedHandler.Value <- handlers.OnSubscriptionClosed
        ndk.Library.AddEventListener (fun (uri: Uri) subscriptionId event ->
            handlers.OnEvent uri.OriginalString subscriptionId (subscriptionOwner subscriptionId ndk) event)
        |> ignore
        ndk.Library.AddEoseListener (fun (uri: Uri) subscriptionId ->
            handlers.OnEose uri.OriginalString subscriptionId)
        |> ignore
        // Ndk gap: Library has no AddNoticeListener or AddAckListener; the raw Msgs are used.
        ndk.Library.Dispatch (Msg.AddNoticeListener (State.newListenerId (), fun (uri: Uri) notice ->
            handlers.OnNotice uri.OriginalString notice))
        ndk.Library.Dispatch (Msg.AddAckListener (State.newListenerId (), fun (uri: Uri) eventId accepted reason ->
            handlers.OnPublishResult uri.OriginalString eventId accepted reason))

    /// Connects a relay and keeps it connected until `disconnect`: Ndk connects it again when it
    /// fails or loses its connection. A relay that failed is tried again at once.
    let connect (url: string) (ndk: NdkClient) : Result<unit, string> =
        match tryUri url with
        | None -> Error $"Invalid relay URL: {url}"
        | Some uri ->
            ndk.Library.Connect uri
            Ok ()

    /// Undoes `connect`. Ndk keeps the relay connected while an account lists it.
    let disconnect (url: string) (ndk: NdkClient) =
        tryUri url |> Option.iter ndk.Library.Disconnect

    /// Subscribes for an account, or for the app when there is none. The subscription goes to the
    /// relays the app connected, and to the relays of the account's relay list: never to the
    /// relays only other accounts list. Ndk closes an account's subscriptions when it is removed.
    let subscribe (account: AuthorId option) (subscriptionId: SubscriptionId) (filters: SubscriptionFilter list) (ndk: NdkClient) =
        let owner =
            match account with
            | Some account -> RelayPool.Account account
            | None -> RelayPool.Application
        ndk.Owners[subscriptionId] <- account
        ndk.Library.Subscribe owner subscriptionId filters

    /// How many relays a subscription names at most: a pasted code may name any number
    let private maxNamedRelays = 8

    // The relays a subscription names: valid websocket URLs, each once
    let private namedRelays (relays: string list) =
        relays
        |> List.choose tryUri
        |> List.filter (fun uri -> uri.Scheme = "wss" || uri.Scheme = "ws")
        |> List.distinctBy RelayPool.relayKey
        |> List.truncate maxNamedRelays

    /// Like `subscribe`, and also on these relays, which Ndk connects for the subscription while
    /// it is open if nothing else has: the relays a NIP-19 code hints at, for example. Invalid
    /// URLs are skipped.
    let subscribeOn (account: AuthorId option) (subscriptionId: SubscriptionId) (relays: string list) (filters: SubscriptionFilter list) (ndk: NdkClient) =
        let owner =
            match account with
            | Some account -> RelayPool.Account account
            | None -> RelayPool.Application
        ndk.Owners[subscriptionId] <- account
        ndk.Library.SubscribeOn owner subscriptionId (namedRelays relays) filters

    /// Like `subscribe`, with Ndk's options (`State.SubscriptionOptions`): relays it names (valid
    /// websocket URLs among them), the outbox model, whether what it brings is stored
    let subscribeWith (account: AuthorId option) (subscriptionId: SubscriptionId) (options: State.SubscriptionOptions) (filters: SubscriptionFilter list) (ndk: NdkClient) =
        let owner =
            match account with
            | Some account -> RelayPool.Account account
            | None -> RelayPool.Application
        let relays = options.Relays |> List.map string |> namedRelays
        ndk.Owners[subscriptionId] <- account
        ndk.Library.SubscribeWith owner subscriptionId { options with Relays = relays } filters

    /// Like `subscribeOn`, and also where the outbox model (NIP-65) says what it asks for is:
    /// Ndk sends each of those relays its part of the filters (an author's events where they
    /// write, what answers a note where its author reads and where it was seen, what tags a user
    /// where they read), routes it again as relay lists arrive, and asks for those it lacks
    let subscribeByOutbox (account: AuthorId option) (subscriptionId: SubscriptionId) (relays: string list) (filters: SubscriptionFilter list) (ndk: NdkClient) =
        let named = relays |> List.choose tryUri
        subscribeWith account subscriptionId { State.SubscriptionOptions.defaults with Relays = named; Outbox = true } filters ndk

    /// Subscribes on these relays alone, which Ndk connects for the subscription while it is open
    /// if nothing else has: to read the notes one relay has, for example. `account` is who the
    /// app asks for, which the callbacks get; the subscription does not go to its relays.
    let subscribeOnly (account: AuthorId option) (subscriptionId: SubscriptionId) (relays: string list) (filters: SubscriptionFilter list) (ndk: NdkClient) =
        ndk.Owners[subscriptionId] <- account
        ndk.Library.SubscribeOn RelayPool.NamedRelaysOnly subscriptionId (namedRelays relays) filters

    let unsubscribe (subscriptionId: SubscriptionId) (ndk: NdkClient) =
        ndk.Library.Unsubscribe subscriptionId

    /// The key Ndk gives a relay URL: URLs that differ only in form (a trailing slash) share it
    let relayKey (url: string) =
        tryUri url |> Option.map RelayPool.relayKey

    /// Publishes an event on the given relays, connecting the ones Ndk has not connected.
    /// Returns the keys of the relays it goes to, each once; invalid URLs are skipped.
    let publishTo (relays: string list) (event: Event) (ndk: NdkClient) =
        let uris =
            relays
            |> List.choose tryUri
            |> List.filter (fun uri -> uri.Scheme = "wss" || uri.Scheme = "ws")
            |> List.distinctBy RelayPool.relayKey
        if not uris.IsEmpty then
            ndk.Library.PublishTo uris event
        uris |> List.map RelayPool.relayKey

    /// The relays the outbox model (NIP-65) picks for an event, from the relay lists Ndk holds:
    /// its author's write relays and the read relays of the authors it tags.
    let outboxRelays (event: Event) (ndk: NdkClient) =
        Outbox.publishTargets (ndk.Library.GetUsers ()) event
        |> List.map _.OriginalString

    /// Ndk keeps the relays of the account's relay list connected, following its changes
    let addAccount (account: AuthorId) (ndk: NdkClient) =
        ndk.Library.AddAccount account

    /// Undoes `addAccount`: Ndk closes the account's subscriptions, and the relays nothing else needs
    let removeAccount (account: AuthorId) (ndk: NdkClient) =
        ndk.Library.RemoveAccount account

    /// Ndk logs in as the account (NIP-42) with its secret key, on the relays that refuse its
    /// subscriptions or events for want of a login, and sends them again; and as the first of its
    /// accounts it has a key of for the app's subscriptions. None: Ndk no longer logs in as it.
    let setSigner (account: AuthorId) (secret: SecretKey option) (ndk: NdkClient) =
        let signer =
            secret
            |> Option.filter (fun secret -> AuthorId.equals (SecretKey.getPubKey secret) account)
            |> Option.map (fun secret -> (fun event -> Event.sign secret event) : State.Signer)
        ndk.Library.SetSigner account signer

    /// The accounts Ndk has, as of the last message it handled: `addAccount` takes effect a moment later
    let accounts (ndk: NdkClient) = ndk.Library.GetState().Accounts

    /// Waits up to 5 s for Ndk to have the account, after `addAccount`. The spam filter goes by
    /// the accounts and whom they follow: what it judges before is judged without them.
    let awaitAccount (account: AuthorId) (ndk: NdkClient) =
        let rec poll attempt = async {
            if accounts ndk |> List.exists (AuthorId.equals account) then return true
            elif attempt < 100 then
                do! Async.Sleep 50
                return! poll (attempt + 1)
            else return false
        }
        poll 0

    /// What Ndk knows about each author (profile, contacts, relay list), from its event store
    /// and from relays, keyed by public key bytes.
    let users (ndk: NdkClient) = ndk.Library.GetUsers ()

    let tryUser (author: AuthorId) (ndk: NdkClient) =
        users ndk |> Map.tryFind (AuthorId.toBytes author)

    /// The events Ndk holds that match any of these filters, newest first, each filter's limit
    /// applied to what it matches: what relays holding them would send (Ndk's `EventIndex.query`).
    /// Ndk never passes the events it loaded from its store to the event listener (relays
    /// sending them again are ignored as already seen), so the app reads stored data from here
    /// and from `users`. A filter that names no authors (`Filter.authors []`) asks for everyone's.
    let query (filters: SubscriptionFilter list) (ndk: NdkClient) = ndk.Library.Query filters

    /// The events of these that the spam filter accepts now. Ndk holds events that came before
    /// the filter, or before the web of trust it goes by: what the app shows of them unasked for
    /// by id or author (a thread's replies, a hashtag's notes) goes through this.
    let accepted (events: Event list) (ndk: NdkClient) =
        if events.IsEmpty then [] else ndk.Library.Accepted events

    let tryEvent (eventId: EventId) (ndk: NdkClient) = ndk.Library.TryGetEvent eventId

    /// The newest version Ndk holds of a replaceable or addressable event, by its kind, author
    /// and "d" ("" for a replaceable kind: an account's lists, a profile), as `Event.replaces` judges
    let tryLatest (kind: Kind) (author: AuthorId) (identifier: string) (ndk: NdkClient) =
        ndk.Library.TryGetLatest kind author identifier

    /// Whether this profile, follow list or relay list is the newest of its author's that Ndk
    /// received: relays may send older versions, which must not replace it. Ndk publishes its
    /// state before it calls back, so an event it just took is found.
    let isNewestOf (event: Event) (ndk: NdkClient) =
        State.holdsUserMetadata event (ndk.Library.GetState ())

    /// The relays an event was received from, as the URLs the app connected with
    let seenOn (eventId: EventId) (ndk: NdkClient) =
        ndk.Library.SeenOn eventId |> List.map _.OriginalString |> List.sort

    let snapshot (ndk: NdkClient) : Snapshot =
        let state = ndk.Library.GetState ()
        { Relays = state.RelayPool.Relays |> Map.map (fun _ relay -> relay.Status)
          Subscriptions = state.Subscriptions.Count
          StoredEvents = EventIndex.count state.Events
          RelaySubscriptions =
            state.RelayPool.Relays
            |> Map.filter (fun _ relay -> relay.Status = RelayPool.Connected)
            |> Map.map (fun _ relay -> State.subscriptionsOn relay.Uri state)
          RelayLogins =
            state.Authentication
            |> Map.map (fun _ auth -> [ for login in auth.Accounts.Values -> login.Account, login.Status ])
            |> Map.filter (fun _ logins -> not logins.IsEmpty) }

    /// Ndk gap: there is no listener for relay status changes, so Ndk's state is polled and
    /// `onChange` is called whenever it differs from the previous poll.
    let watch (interval: TimeSpan) (onChange: Snapshot -> unit) (ndk: NdkClient) : IDisposable =
        let cts = new CancellationTokenSource ()
        let rec loop previous = async {
            let current = snapshot ndk
            if Some current <> previous then
                onChange current
            do! Async.Sleep interval
            return! loop (Some current)
        }
        Async.Start (loop None, cts.Token)
        { new IDisposable with
            member _.Dispose () = cts.Cancel () }

    /// The app's status for a relay URL among the statuses of a snapshot's `Relays`, or None while
    /// Ndk's pool does not hold the relay: Ndk holds a relay only while something needs it open.
    let statusIn (relays: Map<string, RelayPool.RelayStatus>) (url: string) : RelayStatus option =
        tryUri url
        |> Option.bind (fun uri -> Map.tryFind (RelayPool.relayKey uri) relays)
        |> Option.map (function
            | RelayPool.Connecting -> RelayConnecting
            | RelayPool.Connected -> RelayConnected
            | RelayPool.Failed error -> RelayError error)

    /// The app's status for a relay URL, or None while Ndk's pool does not hold the relay
    let relayStatus (url: string) (snapshot: Snapshot) : RelayStatus option =
        statusIn snapshot.Relays url

    /// The author's picture saved in Ndk's image folder, if it is the one at `pictureUrl`: an
    /// older picture of theirs is not it
    let tryLoadImage (author: AuthorId) (pictureUrl: string) (ndk: NdkClient) =
        ImageCache.tryLoadCurrent (AuthorId.toBytes author) pictureUrl ndk.Images

    /// Ndk downloads the picture of every profile it receives, unless it has it already or was
    /// told not to (`setProfilePictureDownloads`), but does not say when it is done (Ndk gap), so
    /// its image folder is polled for up to 20 s until it holds the picture at `pictureUrl`. Ndk
    /// records a picture's URL once the picture is written whole.
    let awaitImage (author: AuthorId) (pictureUrl: string) (ndk: NdkClient) =
        let rec poll attempt = async {
            match tryLoadImage author pictureUrl ndk with
            | Some bytes -> return Some bytes
            | None when attempt < 40 ->
                do! Async.Sleep 500
                return! poll (attempt + 1)
            | None -> return None
        }
        poll 0

    /// Whether Ndk downloads into its image folder the picture of each profile relays send from
    /// now on: only when profile pictures are cached (Settings > Content)
    let setProfilePictureDownloads (on: bool) (ndk: NdkClient) =
        ndk.Library.SetProfilePictureDownloads on

    /// Downloads a picture into Ndk's image folder, in place of the author's older one, with Ndk's
    /// image cache. Used for profiles the app loads from its own cache: they never pass through
    /// Ndk, so Ndk never fetches them.
    let fetchImage (pictureUrl: string) (author: AuthorId) (ndk: NdkClient) = async {
        match tryLoadImage author pictureUrl ndk with
        | Some bytes -> return Some bytes
        | None ->
            let! fetched, _ = ImageCache.fetchAndCache pictureUrl (AuthorId.toBytes author) ndk.Images
            return if fetched then tryLoadImage author pictureUrl ndk else None
    }
