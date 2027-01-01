namespace Nostra.Ndk

open System
open Nostra
open Nostra.Client
open Nostra.Client.Request
open Nostra.Client.Communication
open Nostra.Client.Response

/// The relays' connections: failing, trying again, and bringing the pool in line with why each
/// relay should be open
module Connections =
    open State
    open Msg
    open Effect
    open RelayPool
    open Subscriptions

    /// How long a relay waits to be tried again after failing this many times in a row: a
    /// second, doubled at each failure, up to a minute
    let retryDelay (failures: int) =
        TimeSpan.FromSeconds (min 60.0 (2.0 ** float (max 0 (failures - 1))))

    /// How long a connection has to last for its relay's failures to be forgotten. A relay that
    /// takes connections and drops them at once is not tried again every second.
    let steadyAfter = TimeSpan.FromSeconds 30.0

    /// The subscriptions every relay they wait for has answered in `after` and not in `before`:
    /// the relays that failed in between are no longer waited for
    let private newlyAnswered (before: LibraryState) (after: LibraryState) =
        [ for subId in after.Subscriptions.Keys do
            if allRelaysReceivedEose subId after && not (allRelaysReceivedEose subId before) then
                AllEoseReceived subId ]

    /// Marks a relay failed: it could not connect, or lost its connection. The subscriptions that
    /// waited for it have every answer they will get. A relay the application chose or an
    /// account lists (`keepsTrying`) is tried again after `retryDelay`.
    let internal failRelay (uri: Uri) (error: string) (state: LibraryState) =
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
    let internal holds (client: RelayClient) (relay: RelayInfo) =
        relay.Client |> Option.exists (fun held -> obj.ReferenceEquals (held, client))

    /// Brings the pool in line with why each relay should be open (`relayReasons`): connects the
    /// relays that should be open and are not in the pool, closes the ones left without a reason,
    /// and sends or closes the subscriptions of relays that start or stop reading. A relay still
    /// connecting is left to finish: it is closed once it connects if nothing needs it then.
    let internal reconcile (state: LibraryState) : LibraryState * Effect list =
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
