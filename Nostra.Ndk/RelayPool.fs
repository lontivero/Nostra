namespace Nostra.Ndk

open System
open System.IO
open System.Net.WebSockets
open System.Threading
open Nostra
open Nostra.Client
open Nostra.Client.Request
open Nostra.Client.Communication
open Nostra.Client.Response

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
