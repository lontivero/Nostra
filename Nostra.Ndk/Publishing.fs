namespace Nostra.Ndk

open System
open Nostra
open Nostra.Client
open Nostra.Client.Request
open Nostra.Client.Communication
open Nostra.Client.Response

/// Publishing events on relays, and waiting for their answers
module Publishing =
    open State
    open Msg
    open Effect
    open RelayPool

    /// How long a relay has to answer an event published on it
    let okTimeout = TimeSpan.FromSeconds 10.0

    /// Where the events this library publishes are recorded as seen
    let publishedUri = Uri "local://published"

    /// Sends an event on a connected relay, which then has `okTimeout` to answer it
    let internal sendOn (uri: Uri) (client: RelayClient) (event: Event) (state: LibraryState) =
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
    let internal publishTo (uris: Uri list) (event: Event) (state: LibraryState) =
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
    let internal publishPending (uri: Uri) (client: RelayClient) (state: LibraryState) =
        let key = relayKey uri
        let pending = state.PendingPublishes |> Map.tryFind key |> Option.defaultValue []
        pending
        |> List.fold (fun (s, effects) event ->
            let s', more = sendOn uri client event s
            s', effects @ more) ({ state with PendingPublishes = Map.remove key state.PendingPublishes }, [])

    /// Tells the ack listeners that the events waiting for a relay will not be published on it
    let internal failPending (uri: Uri) (reason: string) (state: LibraryState) =
        let key = relayKey uri
        let pending = state.PendingPublishes |> Map.tryFind key |> Option.defaultValue []
        { state with PendingPublishes = Map.remove key state.PendingPublishes },
        pending |> List.map (fun event -> NotifyAckListeners (uri, event.Id, false, reason, state.Listeners.OnAck))

    /// A relay answered an event, or ran out of time to. None when the relay was not awaiting that event.
    let internal stopAwaiting (uri: Uri) (eventId: EventId) (state: LibraryState) =
        let key = relayKey uri
        match state.AwaitingOk |> Map.tryFind key with
        | Some awaiting when Set.contains eventId awaiting ->
            let remaining = Set.remove eventId awaiting
            let awaitingOk =
                if Set.isEmpty remaining then Map.remove key state.AwaitingOk
                else Map.add key remaining state.AwaitingOk
            Some { state with AwaitingOk = awaitingOk }
        | _ -> None
