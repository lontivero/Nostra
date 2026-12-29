namespace Nostra

open System
open System.IO
open System.Net.WebSockets
open System.Text
open System.Threading
open Microsoft.FSharp.Collections
open Microsoft.FSharp.Control
open System.Buffers
open Nostra.ClientContext
open Thoth.Json.Net

module Client =

    type SubscriptionFilter =
        { Ids: EventId list
          Kinds: Kind list
          Authors: AuthorId list
          Tags: Tag list
          Limit: int option
          Since: DateTime option
          Until: DateTime option
          Events: EventId list
          PubKeys: AuthorId list
          /// What to search for (NIP-50), on the relays that support it: they match it against the
          /// events' content as they see fit, and send the best matches first
          Search: string option }

    module Request =
        [<RequireQualifiedAccess>]
        module Filter =

            module Encode =
                let private encodeList field list encoder map : (string * JsonValue) list =
                    match list with
                    | [] -> map
                    | _ -> (field, Encode.list (list |> List.map encoder)) :: map

                let private encodeOption field opt encoder map : (string * JsonValue) list =
                    match opt with
                    | None -> map
                    | Some v -> (field, encoder v) :: map

                let filter (filter: SubscriptionFilter) =
                    []
                    |> encodeList "ids" filter.Ids Encode.eventId
                    |> encodeList "kinds" filter.Kinds Encode.Enum.int
                    |> encodeList "authors" filter.Authors Encode.authorId
                    |> encodeList "#e" filter.Events Encode.eventId
                    |> encodeList "#p" filter.PubKeys Encode.authorId
                    |> fun map -> filter.Tags
                                  |> List.fold (fun m (Tag(name, values)) ->
                                      ("#" + name, Encode.list (List.map Encode.string values)) :: m) map
                    |> encodeOption "limit" filter.Limit Encode.int
                    |> encodeOption "since" filter.Since Encode.unixDateTime
                    |> encodeOption "until" filter.Until Encode.unixDateTime
                    |> encodeOption "search" filter.Search Encode.string
                    |> Encode.object

            let all: SubscriptionFilter =
                { Ids = []
                  Kinds = []
                  Authors = []
                  Tags = []
                  Limit = None
                  Since = None
                  Until = None
                  Events = []
                  PubKeys = []
                  Search = None }

            let kinds kinds filter = { filter with Kinds = kinds }
            let notes = kinds [Kind.Text]
            let metadata = kinds [Kind.Metadata]
            let contacts = kinds [Kind.Contacts]
            let relayList = kinds [Kind.RelayList]
            let encryptedMessages = kinds [Kind.Encrypted]
            let channelCreation channels filter = { filter with Ids = channels }
            let tags tags (filter: SubscriptionFilter) = { filter with Tags = filter.Tags @ tags}

            let ids eventIds filter =
                { filter with
                    Ids = filter.Ids |> List.addUniques eventIds }

            let events evnts filter =
                { filter with
                    Events = filter.Events |> List.addUniques evnts }

            let authors authors (filter : SubscriptionFilter) =
                { filter with
                    Authors = filter.Authors |> List.addUniques authors }

            let referenceAuthor authors (filter : SubscriptionFilter) =
                { filter with
                    PubKeys = filter.PubKeys |> List.addUniques authors }

            let channels channels filter =
                let filter' = events channels filter
                { filter' with
                    Kinds = Kind.ChannelMessage :: filter'.Kinds }

            let since dateTime filter =
                { filter with Since = Some dateTime }

            let until dateTime filter =
                { filter with Until = Some dateTime }

            let limit count filter =
                { filter with Limit = Some count }

            /// Events that match a search (NIP-50). Send it only to relays that support it: the
            /// others ignore the field, and send what the rest of the filter matches.
            let search (text: string) filter =
                { filter with Search = Some text }

            /// The versions of what an address names (`Event.address`, an naddr): events of its
            /// kind by its author, with its "d" tag when the kind is addressable. Relays keep the
            /// newest; with `limit 1`, they send it alone.
            let address (kind: Kind) (author: AuthorId) (identifier: string) filter =
                let filter = filter |> kinds [ kind ] |> authors [ author ]
                if Kind.isAddressable kind then tags [ Tag ("d", [ identifier ]) ] filter else filter

            /// The tags a filter asks for (NIP-01): its "#e" and "#p", then its other tags, each
            /// with the values one of the event's tags of that name must start with
            let tagConditions (filter: SubscriptionFilter) : (string * string list) list =
                [ if not filter.Events.IsEmpty then yield "e", filter.Events |> List.map EventId.toHex
                  if not filter.PubKeys.IsEmpty then yield "p", filter.PubKeys |> List.map AuthorId.toHex
                  for Tag (name, values) in filter.Tags do yield name, values ]

            /// Whether an event matches a filter, as relays judge it (NIP-01): it is one of its
            /// ids, by one of its authors and of one of its kinds, for each of these it names; for
            /// each tag it names, it has a tag of that name whose first value is one of its values;
            /// and it is dated from `since` to `until`, in whole seconds as they are sent. A search
            /// (NIP-50) is each relay's to judge: it is not checked.
            let matches (filter: SubscriptionFilter) : Event -> bool =
                // Read only, by the function it returns: a filter may name thousands of authors
                let setOf (values: string list) = System.Collections.Generic.HashSet<string>(values, StringComparer.Ordinal)
                let ids = filter.Ids |> List.map EventId.toHex |> setOf
                let authors = filter.Authors |> List.map AuthorId.toHex |> setOf
                let kinds = filter.Kinds
                let since = filter.Since |> Option.map Utils.toUnixTime
                let until = filter.Until |> Option.map Utils.toUnixTime
                let tags = tagConditions filter |> List.map (fun (name, values) -> name, setOf values)
                fun event ->
                    (kinds.IsEmpty || List.contains event.Kind kinds)
                    && (since.IsNone && until.IsNone
                        || (let createdAt = Utils.toUnixTime event.CreatedAt
                            since |> Option.forall (fun since -> createdAt >= since)
                            && until |> Option.forall (fun until -> createdAt <= until)))
                    && (authors.Count = 0 || authors.Contains (AuthorId.toHex event.PubKey))
                    && (ids.Count = 0 || ids.Contains (EventId.toHex event.Id))
                    && tags |> List.forall (fun (name, values) ->
                        event.Tags |> List.exists (function
                            | Tag (tagName, value :: _) -> tagName = name && values.Contains value
                            | _ -> false))

        type ClientMessage =
            | CMEvent of Event
            | CMSubscribe of SubscriptionId * SubscriptionFilter list
            | CMUnsubscribe of SubscriptionId
            /// A login (NIP-42): a signed `Event.createAuthentication`, answering the relay's challenge
            | CMAuth of Event

        module Encode =

            let clientMessage =
                function
                | CMEvent event -> Encode.tuple2 Encode.string Event.Encode.event ("EVENT", event)
                | CMUnsubscribe subscriptionId -> Encode.tuple2 Encode.string Encode.string ("CLOSE", subscriptionId)
                | CMAuth event -> Encode.tuple2 Encode.string Event.Encode.event ("AUTH", event)
                | CMSubscribe(subscriptionId, filter) ->
                    Encode.list (
                        [ Encode.string "REQ"; Encode.string subscriptionId ]
                        @ (filter |> List.map Filter.Encode.filter)
                    )

        let serialize (msg: ClientMessage) =
            msg |> Encode.clientMessage |> Encode.toCanonicalForm

    open Request

    module Response =
        type RelayMessage =
            | RMEvent of SubscriptionId * Event
            | RMNotice of string
            | RMACK of EventId * bool * string
            | RMEOSE of string
            | RMCount of SubscriptionId * int
            | RMClosed of SubscriptionId * string
            /// The relay wants clients to log in (NIP-42), with this challenge: valid for the
            /// connection, until the relay sends another. It answers the login with an OK, and
            /// says "auth-required:" when it refuses something for want of one.
            | RMAuth of challenge: string

        // Functions for interoperability with C#
        [<CompiledName("GetEvent")>]
        let getEvent = function
            | RMEvent(sid, evnt) -> sid, evnt
            | _ -> failwith "Not an event relay message"

        [<CompiledName("GetNotice")>]
        let getNotice = function
            | RMNotice str -> str
            | _ -> failwith "Not a notice relay message"

        [<CompiledName("GetAck")>]
        let getAck = function
            | RMACK(eventId, success, str) -> eventId, success, str
            | _ -> failwith "Not an acknowledge relay message"

        [<CompiledName("GetEOSE")>]
        let getEOSE = function
            | RMEOSE str -> str
            | _ -> failwith "Not an end-of-stream relay message"

        [<CompiledName("GetClosed")>]
        let getClosed = function
            | RMClosed(subscriptionId, message) -> subscriptionId, message
            | _ -> failwith "Not a closed relay message"

        module Decode =
            let relayMessage: Decoder<RelayMessage> =
                Decode.index 0 Decode.string
                |> Decode.andThen (function
                    | "EVENT" ->
                        Decode.map2
                            (fun subscriptionId event -> RMEvent(subscriptionId, event))
                            (Decode.index 1 Decode.string)
                            (Decode.index 2 Event.Decode.event)
                    | "NOTICE" ->
                        Decode.map
                            (fun message -> RMNotice message)
                            (Decode.index 1 Decode.string)
                    | "EOSE" ->
                        Decode.map
                            (fun message -> RMEOSE message)
                            (Decode.index 1 Decode.string)
                    | "OK" ->
                        Decode.map3
                            (fun eventId success message -> RMACK(eventId, success, message))
                            (Decode.index 1 Decode.eventId)
                            (Decode.index 2 Decode.bool)
                            (Decode.index 3 Decode.string)
                    | "COUNT" ->
                        Decode.map2
                            (fun subscriptionId count -> RMCount(subscriptionId, count))
                            (Decode.index 1 Decode.string)
                            (Decode.index 2 (Decode.field "count" Decode.int))
                    | "CLOSED" ->
                        Decode.map2
                            (fun subscriptionId message -> RMClosed(subscriptionId, message))
                            (Decode.index 1 Decode.string)
                            (Decode.index 2 Decode.string)
                    | "AUTH" ->
                        Decode.map
                            RMAuth
                            (Decode.index 1 Decode.string)
                    | _ -> Decode.fail "Unknown message from the relay")

        let deserialize (str: string) =
            match Decode.fromString Decode.relayMessage str with
            | Ok msg -> Ok msg
            | Error err -> Error $"{err}\nRaw JSON: {str}"

    open Response

    module Communication =
        [<TailCall>]
        let rec _readMessage (ctx: Context) (mem:MemoryStream) = async {
            let buffer = ArrayPool.Shared.Rent(1024)
            let! result = ctx.WebSocket.read buffer
            match result.MessageKind with
            | WebSocketMessageKind.Close ->
                ArrayPool.Shared.Return buffer
                return None
            | _ ->
                mem.Write (buffer, 0, result.Count)
                ArrayPool.Shared.Return buffer
                if result.EndOfMessage then
                    return Some (mem.ToArray())
                else
                    return! _readMessage ctx mem
        }
        let readWebSocketMessage (ctx: Context) =
            _readMessage ctx (new MemoryStream (4 * 1024))

        let receiveMessage =
            Monad.Reader (fun (ctx: Context) -> async {
                let! payload = (readWebSocketMessage ctx)
                return payload
                |> Option.map (fun p ->
                    p
                    |> Encoding.UTF8.GetString
                    |> deserialize
                    |> Result.bind (fun relayMsg ->
                       match relayMsg with
                       | RMEvent (subscriptionId, event) ->
                            if (Event.verify event) then
                                Ok relayMsg
                            else
                                Error "Invalid message received"
                       | _ -> Ok relayMsg ))
            })

        [<TailCall>]
        let rec startReceiving callback =
            let rec loop (ctx: Context) = async {
                let (Monad.Reader r) = receiveMessage
                let! message = r ctx
                match message with
                | Some msg ->
                    callback msg
                    return! loop ctx
                | None -> ()
            }
            Monad.Reader (fun (ctx: Context) -> loop ctx)

        [<TailCall>]
        let rec processClientMessageLoop ctx (inbox: MailboxProcessor<ClientMessage>) = async {
            let! msg = inbox.Receive()
            let serializedMessage = msg |> Request.serialize
            let payload = serializedMessage |> Encoding.UTF8.GetBytes
            do! ctx.WebSocket.write payload
            return! processClientMessageLoop ctx inbox }

        let sender () =
            let createPusher (ctx: Context) =
                MailboxProcessor<ClientMessage>.Start (processClientMessageLoop ctx)

            Monad.Reader(fun (ctx: Context) ->
                let pusher = createPusher ctx
                pusher.Post)

        let buildContext (ws: WebSocket) (log: TextWriter) = {
                WebSocket = {
                    write =
                        fun arr -> async {
                            let! ct = Async.CancellationToken
                            do! ws.SendAsync( ArraySegment(arr), WebSocketMessageType.Text, true, ct ) |> Async.AwaitTask
                        }
                    read =
                        fun buffer -> async {
                            let! ct = Async.CancellationToken
                            let! result = ws.ReceiveAsync(ArraySegment(buffer), ct) |> Async.AwaitTask
                            let messageKind =
                                match result.MessageType with
                                | WebSocketMessageType.Close -> WebSocketMessageKind.Close
                                | WebSocketMessageType.Binary -> WebSocketMessageKind.Binary
                                | _ -> WebSocketMessageKind.Text
                            return { Count = result.Count; EndOfMessage = result.EndOfMessage; MessageKind = messageKind }
                        }
                }
                Logger = {
                    logInfo = log.WriteLine
                    logWarn = log.WriteLine
                    logDebug = log.WriteLine
                    logError = log.WriteLine
                }
            }

    type RelayClient = {
        publish: Event -> unit
        subscribe: SubscriptionId -> SubscriptionFilter list -> unit
        unsubscribe: SubscriptionId -> unit
        /// Logs in (NIP-42): sends a signed `Event.createAuthentication` in an AUTH message
        authenticate: Event -> unit
        /// Passes on what the relay sends until the connection ends: it returns when the relay
        /// closes it, and fails when it breaks or `disconnect` closes it
        startListening: (Result<RelayMessage,string> -> unit) -> CancellationToken -> Async<unit>
        disconnect: unit -> Async<unit>
    }

    [<CompiledName "Publish">]
    let publish event relay = relay.publish event
    [<CompiledName "Subscribe">]
    let subscribe subscriptionId filterList relay = relay.subscribe subscriptionId filterList
    [<CompiledName "StartListening">]
    let startListening callback ct relay = relay.startListening callback ct |> Async.StartAsTask

    /// How often a connection pings its relay
    let keepAliveInterval = TimeSpan.FromSeconds 20.0

    /// How long a relay has to answer a ping before its connection is given up on. A connection
    /// that died without a word, as one does while a laptop sleeps, ends after at most
    /// `keepAliveInterval` and this, where TCP alone could take a quarter of an hour.
    let keepAliveTimeout = TimeSpan.FromSeconds 10.0

    /// Makes a socket ping its relay, and fail when the relay does not answer
    let keepAlive (ws: ClientWebSocket) =
        ws.Options.KeepAliveInterval <- keepAliveInterval
        ws.Options.KeepAliveTimeout <- keepAliveTimeout

    /// What the app calls itself to relays. Some refuse a connection without a User-Agent, which
    /// ClientWebSocket does not send: nostr.wine answered 403.
    let userAgent = "Nostra/1.0"

    let connectToRelayWithProxy uri (proxy: System.Net.IWebProxy option) =
        let ws = new ClientWebSocket()
        ws.Options.SetRequestHeader("User-Agent", userAgent)
        keepAlive ws
        proxy |> Option.iter (fun p -> ws.Options.Proxy <- p)
        let ctx = Communication.buildContext ws Console.Out
        let pushToRelay = Monad.injectedWith ctx (Communication.sender ())
        let receiveLoop onReceiving ct =
            Async.StartAsTask(Monad.injectedWith ctx (Communication.startReceiving onReceiving), cancellationToken = ct)
            |> Async.AwaitTask
        async {
            use connectCancellationToken = new CancellationTokenSource(TimeSpan.FromSeconds(3.0))
            let cts = CancellationTokenSource.CreateLinkedTokenSource(Async.DefaultCancellationToken, connectCancellationToken.Token)
            do! ws.ConnectAsync (uri, cts.Token) |> Async.AwaitTask

            let subscribe sid filters = pushToRelay (ClientMessage.CMSubscribe (sid, filters))
            let publish event = pushToRelay (ClientMessage.CMEvent event)
            let unsubscribe sid = pushToRelay (ClientMessage.CMUnsubscribe sid)
            let authenticate event = pushToRelay (ClientMessage.CMAuth event)
            let disconnect = fun () -> async {
                if ws.State = WebSocketState.Open || ws.State = WebSocketState.CloseReceived then
                    do! ws.CloseOutputAsync(WebSocketCloseStatus.NormalClosure, "Disconnect", CancellationToken.None) |> Async.AwaitTask
                ws.Abort()
            }

            return {
                publish = publish
                subscribe = subscribe
                unsubscribe = unsubscribe
                authenticate = authenticate
                startListening = receiveLoop
                disconnect = disconnect
            }
        }

    let connectToRelay uri = connectToRelayWithProxy uri None

    [<CompiledName("ConnectToRelayAsync")>]
    let connectToRelayAsync uri =
        connectToRelay uri
        |> Async.StartAsTask

    [<CompiledName("ConnectToRelayWithProxyAsync")>]
    let connectToRelayWithProxyAsync uri proxy =
        connectToRelayWithProxy uri (Some proxy)
        |> Async.StartAsTask

