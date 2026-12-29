namespace Nostra.Desktop

open System
open System.Collections.Generic
open System.Runtime.ExceptionServices
open Nostra
open Nostra.Client
open Nostra.Client.Request
open Nostra.Client.Response
open Nostra.Ndk

/// What goes between the app and its relays, as it goes: the messages the app sends (REQ, CLOSE,
/// EVENT, AUTH), those relays send back, and connections as they open and end. The relay traffic
/// panel shows it. Recorded by a connector that wraps Ndk's (`recording`), so every relay
/// connection is recorded, whoever asks for it.
module RelayTraffic =

    /// The EVENT messages a relay sent for a subscription, one after the other: kept as one entry
    /// while they come (`batchGap`), or a feed's hundreds would bury everything else
    type EventBatch = {
        Count: int
        /// How many of each kind
        Kinds: Map<int, int>
        /// The newest of them, the newest first (at most `batchKept`)
        Latest: Event list
        /// When the last of them came
        Last: DateTime
    }

    /// How long a subscription took to answer on a relay, and the events it sent until then
    type Answer = {
        After: TimeSpan option
        Events: int
    }

    type Message =
        // Sent
        | Req of SubscriptionId * SubscriptionFilter list
        | Close of SubscriptionId
        | Publish of Event
        | Auth of Event
        // Received
        | Events of SubscriptionId * EventBatch
        | Eose of SubscriptionId * Answer
        | Closed of SubscriptionId * reason: string * Answer
        | EventOk of EventId * accepted: bool * message: string
        | Notice of string
        | Challenge of string
        | CountAnswer of SubscriptionId * int
        | Unreadable of string
        // The connection
        | Connecting
        | Connected
        | ConnectFailed of string
        /// The app closes it
        | Disconnecting
        /// The relay closed it (None), or it broke (the error)
        | Ended of string option

    type Direction =
        | Sent
        | Received
        | Connection

    let directionOf = function
        | Req _ | Close _ | Publish _ | Auth _ -> Sent
        | Events _ | Eose _ | Closed _ | EventOk _ | Notice _ | Challenge _ | CountAnswer _ | Unreadable _ -> Received
        | Connecting | Connected | ConnectFailed _ | Disconnecting | Ended _ -> Connection

    /// An entry of the log. `Relay` is the relay's address, `RelayInformation.normalizeUrl`'d.
    type Entry = {
        Id: int64
        At: DateTime
        Relay: string
        Message: Message
    }

    /// How many entries are kept: the oldest go first
    let limit = 3000

    /// The events of a batch that are kept, to be shown
    let batchKept = 20

    /// An EVENT that comes this long after the last of its batch starts another
    let batchGap = TimeSpan.FromSeconds 3.0

    /// The log, written from Ndk's threads and read from the UI's. `Version` changes with each
    /// change, so a reader knows when to read again.
    type Recorder = {
        Lock: obj
        Entries: List<Entry>
        /// Each relay's latest entry, by its id: an EVENT may join it
        LatestOf: Dictionary<string, int64>
        /// When each subscription was sent to each relay, and the events it brought since
        Waiting: Dictionary<string * SubscriptionId, DateTime * int>
        mutable NextId: int64
        mutable Version: int64
    }

    let create () : Recorder =
        { Lock = obj ()
          Entries = List ()
          LatestOf = Dictionary ()
          Waiting = Dictionary ()
          NextId = 1L
          Version = 0L }

    let version (recorder: Recorder) = lock recorder.Lock (fun () -> recorder.Version)

    /// The entries, the oldest first, and the version they are of
    let read (recorder: Recorder) : int64 * Entry[] =
        lock recorder.Lock (fun () -> recorder.Version, recorder.Entries.ToArray())

    /// Forgets the entries recorded so far
    let clear (recorder: Recorder) =
        lock recorder.Lock (fun () ->
            recorder.Entries.Clear()
            recorder.LatestOf.Clear()
            recorder.Version <- recorder.Version + 1L)

    // Under the lock. Ids follow one another, so an entry's index is its distance from the first.
    let private indexOf (id: int64) (recorder: Recorder) =
        if recorder.Entries.Count = 0 then -1
        else
            let index = int (id - recorder.Entries[0].Id)
            if index >= 0 && index < recorder.Entries.Count then index else -1

    let private append (relay: string) (at: DateTime) (message: Message) (recorder: Recorder) =
        let entry = { Id = recorder.NextId; At = at; Relay = relay; Message = message }
        recorder.NextId <- recorder.NextId + 1L
        recorder.Entries.Add entry
        recorder.LatestOf[relay] <- entry.Id
        // A tenth at a time, not one at each entry
        if recorder.Entries.Count > limit + limit / 10 then
            recorder.Entries.RemoveRange(0, recorder.Entries.Count - limit)

    let private event (relay: string) (at: DateTime) (subscriptionId: SubscriptionId) (event: Event) (recorder: Recorder) =
        let joined (batch: EventBatch) =
            { Count = batch.Count + 1
              Kinds = batch.Kinds |> Map.change (int event.Kind) (fun count -> Some (1 + Option.defaultValue 0 count))
              Latest = event :: batch.Latest |> List.truncate batchKept
              Last = at }
        let latest =
            match recorder.LatestOf.TryGetValue relay with
            | true, id -> indexOf id recorder
            | _ -> -1
        match if latest >= 0 then Some recorder.Entries[latest] else None with
        | Some ({ Message = Events (id, batch) } as entry) when id = subscriptionId && at - batch.Last < batchGap ->
            recorder.Entries[latest] <- { entry with Message = Events (id, joined batch) }
        | _ ->
            append relay at (Events (subscriptionId, joined { Count = 0; Kinds = Map.empty; Latest = []; Last = at })) recorder
        match recorder.Waiting.TryGetValue ((relay, subscriptionId)) with
        | true, (since, count) -> recorder.Waiting[(relay, subscriptionId)] <- (since, count + 1)
        | _ -> ()

    // What a subscription did on a relay until it answered, which then stops counting
    let private answered (relay: string) (at: DateTime) (subscriptionId: SubscriptionId) (recorder: Recorder) =
        match recorder.Waiting.TryGetValue ((relay, subscriptionId)) with
        | true, (since, count) ->
            recorder.Waiting.Remove ((relay, subscriptionId)) |> ignore
            { After = Some (at - since); Events = count }
        | _ -> { After = None; Events = 0 }

    /// Records a message to or from a relay, or what happened to its connection
    let record (relay: string) (message: Message) (recorder: Recorder) =
        let at = DateTime.UtcNow
        lock recorder.Lock (fun () ->
            match message with
            | Events (subscriptionId, batch) ->
                for received in List.rev batch.Latest do
                    event relay at subscriptionId received recorder
            | Req (subscriptionId, _) ->
                recorder.Waiting[(relay, subscriptionId)] <- (at, 0)
                append relay at message recorder
            | Close subscriptionId ->
                recorder.Waiting.Remove ((relay, subscriptionId)) |> ignore
                append relay at message recorder
            | Eose (subscriptionId, _) ->
                append relay at (Eose (subscriptionId, answered relay at subscriptionId recorder)) recorder
            | Closed (subscriptionId, reason, _) ->
                append relay at (Closed (subscriptionId, reason, answered relay at subscriptionId recorder)) recorder
            | Ended _ | ConnectFailed _ ->
                // What it was asked is gone with the connection
                for key in recorder.Waiting.Keys |> Seq.filter (fun (waiting, _) -> waiting = relay) |> Seq.toList do
                    recorder.Waiting.Remove key |> ignore
                append relay at message recorder
            | _ -> append relay at message recorder
            recorder.Version <- recorder.Version + 1L)

    /// A message a relay sent, as the log keeps it
    let private received (result: Result<RelayMessage, string>) =
        match result with
        | Ok (RMEvent (subscriptionId, event)) ->
            Events (subscriptionId, { Count = 1; Kinds = Map.empty; Latest = [ event ]; Last = DateTime.UtcNow })
        | Ok (RMEOSE subscriptionId) -> Eose (subscriptionId, { After = None; Events = 0 })
        | Ok (RMClosed (subscriptionId, reason)) -> Closed (subscriptionId, reason, { After = None; Events = 0 })
        | Ok (RMACK (eventId, accepted, message)) -> EventOk (eventId, accepted, message)
        | Ok (RMNotice notice) -> Notice notice
        | Ok (RMAuth challenge) -> Challenge challenge
        | Ok (RMCount (subscriptionId, count)) -> CountAnswer (subscriptionId, count)
        | Error error -> Unreadable error

    // Throws `error` again as it was thrown
    let private rethrow<'a> (error: exn) : 'a =
        ExceptionDispatchInfo.Capture(error).Throw()
        Unchecked.defaultof<'a>

    /// A connector that records the traffic of the connections `connector` makes
    let recording (recorder: Recorder) (connector: RelayPool.ConnectToRelay) : RelayPool.ConnectToRelay =
        fun uri cancellationToken -> async {
            let relay = RelayInformation.normalizeUrl (uri.ToString())
            let note message = record relay message recorder
            note Connecting
            let! connection = connector uri cancellationToken |> Async.Catch
            match connection with
            | Choice2Of2 error ->
                note (ConnectFailed error.Message)
                return rethrow error
            | Choice1Of2 client ->
                note Connected
                // Once the app closes it, its end is no failure
                let closing = ref false
                return {
                    publish = fun event -> note (Publish event); client.publish event
                    subscribe = fun subscriptionId filters -> note (Req (subscriptionId, filters)); client.subscribe subscriptionId filters
                    unsubscribe = fun subscriptionId -> note (Close subscriptionId); client.unsubscribe subscriptionId
                    authenticate = fun event -> note (Auth event); client.authenticate event
                    startListening = fun callback token -> async {
                        let! listened =
                            client.startListening (fun message -> note (received message); callback message) token
                            |> Async.Catch
                        match listened with
                        | Choice1Of2 () ->
                            if not closing.Value then note (Ended None)
                        | Choice2Of2 error ->
                            if not closing.Value then note (Ended (Some error.Message))
                            return rethrow error
                    }
                    disconnect = fun () ->
                        closing.Value <- true
                        note Disconnecting
                        client.disconnect ()
                }
        }
