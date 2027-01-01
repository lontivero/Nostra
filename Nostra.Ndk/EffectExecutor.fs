namespace Nostra.Ndk

open System
open System.Threading
open Nostra
open Nostra.Client
open Nostra.Client.Request
open Nostra.Client.Communication
open Nostra.Client.Response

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
        // Whether a subscription wants the events Ndk passed on already (`Receiving.wantsEventsAgain`)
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
