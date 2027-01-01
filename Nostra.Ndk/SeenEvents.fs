namespace Nostra.Ndk

open System
open System.Collections.Concurrent
open System.Collections.Generic
open System.Threading
open Nostra
open Nostra.Client
open Nostra.Client.Request
open Nostra.Client.Communication
open Nostra.Client.Response

// ============================================================================
// SEEN EVENTS - Thread-safe deduplication of events across relays
// ============================================================================
module SeenEvents =
    type SeenEvents = private SeenEvents of ConcurrentDictionary<EventId, HashSet<Uri>>

    let create () = SeenEvents (ConcurrentDictionary<EventId, HashSet<Uri>>())

    let tryAdd (relayUri: Uri) (eventId: EventId) (SeenEvents seen) =
        let isNew = not (seen.ContainsKey eventId)
        let relays = seen.GetOrAdd(eventId, fun _ -> HashSet<Uri>())
        lock relays (fun () -> relays.Add(relayUri) |> ignore)
        isNew

    let contains (eventId: EventId) (SeenEvents seen) =
        seen.ContainsKey(eventId)

    let getRelays (eventId: EventId) (SeenEvents seen) =
        match seen.TryGetValue(eventId) with
        | true, relays -> lock relays (fun () -> relays |> Seq.toList)
        | false, _ -> []

    let count (SeenEvents seen) = seen.Count

    /// Forget an event, so the next relay that sends it is passed on as if it were the first
    let forget (eventId: EventId) (SeenEvents seen) =
        seen.TryRemove(eventId) |> ignore
