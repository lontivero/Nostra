namespace Nostra.Desktop

open System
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
        OnEvent: string -> Event -> unit
        OnEose: string -> SubscriptionId -> unit
        OnAllEose: SubscriptionId -> unit
        OnNotice: string -> string -> unit
        /// A relay's answer to an event published on it: accepted or not, and the relay's message.
        /// Relays that cannot be reached, or do not answer in time, count as refusing it.
        OnPublishResult: string -> EventId -> bool -> string -> unit
    }

    /// The part of Ndk's state the app shows: relay statuses, keyed like Ndk's relay pool,
    /// the number of open subscriptions, and the number of events Ndk holds.
    type Snapshot = {
        Relays: Map<string, RelayPool.RelayStatus>
        Subscriptions: int
        StoredEvents: int
    }

    /// A handle to a running Ndk library. Two handles are equal only when they are the same one.
    [<ReferenceEquality>]
    type NdkClient = {
        Library: Library.Library
        Images: ImageCache.ImageCache
        AllEoseHandler: (SubscriptionId -> unit) ref
    }

    let private tryUri (url: string) =
        match Uri.TryCreate(url, UriKind.Absolute) with
        | true, uri -> Option.ofObj uri
        | _ -> None

    let create () : NdkClient =
        // Library.create takes the all-EOSE handler up front, before the app can dispatch.
        let allEoseHandler = ref (fun (_: SubscriptionId) -> ())
        // Ndk gap: RelayPool.defaultConnector has no connect timeout and waits for the close
        // handshake on disconnect. The core connector (3 s timeout, aborts on close) is injected.
        let connector: RelayPool.ConnectToRelay = fun uri _ -> Client.connectToRelay uri
        // Ndk stores every event it receives from relays and reloads them at startup.
        let library =
            Library.create
                connector
                Library.defaultCacheDir
                (EventStore.createFileStore Library.defaultEventsCachePath)
                (fun _ subscriptionId -> allEoseHandler.Value subscriptionId)
                Library.noOpSubscriptionClosedHandler
                CancellationToken.None
        { Library = library
          Images = ImageCache.create Library.defaultCacheDir
          AllEoseHandler = allEoseHandler }

    /// Registers the app's callbacks. Call it once, before connecting or subscribing.
    let attach (handlers: Handlers) (ndk: NdkClient) =
        ndk.AllEoseHandler.Value <- handlers.OnAllEose
        ndk.Library.AddEventListener (fun _ (uri: Uri) _ event ->
            handlers.OnEvent uri.OriginalString event)
        |> ignore
        ndk.Library.AddEoseListener (fun _ (uri: Uri) subscriptionId ->
            handlers.OnEose uri.OriginalString subscriptionId)
        |> ignore
        // Ndk gap: Library has no AddNoticeListener or AddAckListener; the raw Msgs are used.
        ndk.Library.Dispatch (Msg.AddNoticeListener (State.newListenerId (), fun _ (uri: Uri) notice ->
            handlers.OnNotice uri.OriginalString notice))
        ndk.Library.Dispatch (Msg.AddAckListener (State.newListenerId (), fun _ (uri: Uri) eventId accepted reason ->
            handlers.OnPublishResult uri.OriginalString eventId accepted reason))

    let connect (url: string) (ndk: NdkClient) : Result<unit, string> =
        match tryUri url with
        | None -> Error $"Invalid relay URL: {url}"
        | Some uri ->
            async {
                // Ndk gap: ConnectToRelay ignores a relay that is already in the pool, even one
                // that failed or was disconnected. Such a relay is removed first so it is retried.
                match RelayPool.tryGetRelay uri (ndk.Library.GetRelayPool ()) |> Option.map _.Status with
                | Some (RelayPool.Failed _)
                | Some RelayPool.Disconnected ->
                    ndk.Library.Dispatch (Msg.DisconnectFromRelay (State.MainPool, uri))
                | _ -> ()
                ndk.Library.Connect uri
            }
            |> Async.Start
            Ok ()

    /// Ndk gap: Library has no Disconnect; the raw DisconnectFromRelay Msg is used.
    let disconnect (url: string) (ndk: NdkClient) =
        tryUri url
        |> Option.iter (fun uri -> ndk.Library.Dispatch (Msg.DisconnectFromRelay (State.MainPool, uri)))

    /// Ndk gap: Library.Subscribe narrows every filter with `since` = the newest event Ndk has
    /// seen, of any kind, which hides profiles, contact lists and older notes. SubscribeAll sends
    /// the filters as given: to the main pool, and to the outbox pool, which the app never connects.
    let subscribe (subscriptionId: SubscriptionId) (filters: SubscriptionFilter list) (ndk: NdkClient) =
        ndk.Library.SubscribeAll subscriptionId filters

    let unsubscribe (subscriptionId: SubscriptionId) (ndk: NdkClient) =
        ndk.Library.Dispatch (Msg.UnsubscribeAll subscriptionId)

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

    let setCurrentUser (author: AuthorId) (ndk: NdkClient) =
        let user: State.User = { Id = author; Relays = [] }
        ndk.Library.Dispatch (Msg.SetCurrentUser user)

    /// What Ndk knows about each author (profile, contacts, relay list), from its event store
    /// and from relays, keyed by public key bytes.
    let users (ndk: NdkClient) = ndk.Library.GetUsers ()

    let tryUser (author: AuthorId) (ndk: NdkClient) =
        users ndk |> Map.tryFind (AuthorId.toBytes author)

    /// Every event Ndk holds, newest first. Ndk never passes the events it loaded from its
    /// store to the event listener (relays sending them again are ignored as already seen),
    /// so the app reads stored data from here and from `users`.
    let events (ndk: NdkClient) = ndk.Library.GetEvents ()

    let tryEvent (eventId: EventId) (ndk: NdkClient) =
        let wanted = EventId.toBytes eventId
        events ndk |> List.tryFind (fun event -> EventId.toBytes event.Id = wanted)

    let snapshot (ndk: NdkClient) : Snapshot =
        let state = ndk.Library.GetState ()
        { Relays = state.RelayPool.Relays |> Map.map (fun _ relay -> relay.Status)
          Subscriptions = state.Subscriptions.Count
          StoredEvents = state.Events.Length }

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

    /// The app's status for a relay URL, or None while Ndk's pool does not hold the relay.
    let relayStatus (url: string) (snapshot: Snapshot) : RelayStatus option =
        tryUri url
        |> Option.bind (fun uri -> Map.tryFind (RelayPool.relayKey uri) snapshot.Relays)
        |> Option.map (function
            | RelayPool.Disconnected -> RelayDisconnected
            | RelayPool.Connecting -> RelayConnecting
            | RelayPool.Connected -> RelayConnected
            | RelayPool.Failed error -> RelayError error)

    let tryLoadImage (author: AuthorId) (ndk: NdkClient) =
        ImageCache.tryLoad (AuthorId.toBytes author) ndk.Images

    /// Ndk downloads the picture of every profile it receives but does not say when it is done
    /// (Ndk gap), so its image folder is polled for up to 20 s. A file is read only once its size
    /// has stopped changing, so a picture still being written is not picked up.
    let awaitImage (author: AuthorId) (ndk: NdkClient) =
        let rec poll attempt (previousLength: int option) = async {
            match tryLoadImage author ndk with
            | Some bytes when Some bytes.Length = previousLength -> return Some bytes
            | loaded when attempt < 40 ->
                do! Async.Sleep 500
                return! poll (attempt + 1) (loaded |> Option.map _.Length)
            | _ -> return None
        }
        poll 0 None

    /// Downloads a picture into Ndk's image folder with Ndk's image cache. Used for profiles the
    /// app loads from its own cache: they never pass through Ndk, so Ndk never fetches them.
    let fetchImage (pictureUrl: string) (author: AuthorId) (ndk: NdkClient) = async {
        match tryLoadImage author ndk with
        | Some bytes -> return Some bytes
        | None ->
            let! fetched, _ = ImageCache.fetchAndCache pictureUrl (AuthorId.toBytes author) ndk.Images
            return if fetched then tryLoadImage author ndk else None
    }
