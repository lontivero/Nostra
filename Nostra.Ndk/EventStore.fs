namespace Nostra.Ndk

open System
open System.Collections.Generic
open System.IO
open Nostra
open Nostra.Client
open Nostra.Client.Request
open Nostra.Client.Communication
open Nostra.Client.Response

// ============================================================================
// EVENT STORE - Persist and load events from disk
// ============================================================================
module EventStore =
    type EventStore = {
        /// Load all cached events (called once at startup)
        LoadAll: unit -> Event list
        /// Save a single event (called on each new event)
        Save: Event -> unit
    }

    /// No-op store that doesn't persist anything
    let noOp : EventStore = {
        LoadAll = fun () -> []
        Save = fun _ -> ()
    }

    /// What a replaceable event replaces: its author's event of the same kind
    let private replaceableKey (event: Event) =
        AuthorId.toHex event.PubKey, event.Kind

    /// The file is written again without the events it no longer needs when they take this
    /// share of it or more
    let rewriteShare = 0.1

    /// File store in JSON Lines format: one event per line, in NIP-01 JSON.
    /// Saving appends a line; an event already in the file is not written again, nor is a
    /// replaceable event older than the one of its author and kind the file has.
    /// Loading leaves out what replaceable events replaced, as well as repeated events, and
    /// writes the file again without them once they take `rewriteShare` of it.
    /// Lines that cannot be read (for example one cut short by a crash) are skipped, and kept.
    let createFileStore (path: string) : EventStore =
        let lockObj = obj ()
        // Ids of the events in the file, known once the file has been read
        let storedIds = HashSet<EventId>()
        // The newest replaceable event of each author and kind in the file
        let newest = Dictionary<string * Kind, Event>()
        let loaded = ref false

        let decodeLine (line: string) =
            match Thoth.Json.Net.Decode.fromString Event.Decode.event line with
            | Ok event -> Some event
            | Error error ->
                Console.Error.WriteLine($"Skipping unreadable event in {path}: {error}")
                None

        let isNewest (event: Event) =
            if Event.isReplaceable event then
                match newest.TryGetValue (replaceableKey event) with
                | true, current -> not (Event.replaces current event)
                | _ -> true
            else
                true

        // Written through a temporary file, so a crash leaves the old file whole
        let rewrite (lines: string seq) =
            try
                let temporary = path + ".tmp"
                do
                    use writer = new StreamWriter(temporary)
                    writer.NewLine <- "\n"
                    for line in lines do
                        writer.WriteLine line
                File.Move(temporary, path, true)
            with ex ->
                Console.Error.WriteLine($"Failed to compact the event cache: {ex.Message}")

        let loadEvents () =
            lock lockObj (fun () ->
                try
                    let lines =
                        if File.Exists(path) then
                            File.ReadAllLines(path) |> Array.filter (String.IsNullOrWhiteSpace >> not)
                        else
                            [||]
                    let seen = HashSet<EventId>()
                    let decoded =
                        lines
                        |> Array.map (fun line -> line, decodeLine line)
                        |> Array.filter (function
                            | _, Some event -> seen.Add event.Id
                            | _, None -> true)
                    for _, event in decoded do
                        match event with
                        | Some event when Event.isReplaceable event && isNewest event ->
                            newest[replaceableKey event] <- event
                        | _ -> ()
                    let kept =
                        decoded
                        |> Array.filter (function
                            | _, Some event -> isNewest event
                            | _, None -> true)
                    let size (lines: string seq) = lines |> Seq.sumBy (fun line -> int64 line.Length)
                    let total = size lines
                    if float (total - size (Array.map fst kept)) >= rewriteShare * float total && total > 0L then
                        rewrite (Array.map fst kept)
                    let events = kept |> Array.choose snd |> Array.toList
                    storedIds.UnionWith (events |> List.map _.Id)
                    loaded.Value <- true
                    events
                with ex ->
                    Console.Error.WriteLine($"Failed to load event cache: {ex.Message}")
                    [])

        let saveEvent (event: Event) =
            lock lockObj (fun () ->
                try
                    if not loaded.Value then
                        loadEvents () |> ignore
                    if isNewest event && storedIds.Add event.Id then
                        match Path.GetDirectoryName(path) with
                        | null | "" -> ()
                        | dir -> Directory.CreateDirectory(dir) |> ignore
                        File.AppendAllText(path, Event.serialize event + "\n")
                        if Event.isReplaceable event then
                            newest[replaceableKey event] <- event
                with ex ->
                    storedIds.Remove event.Id |> ignore
                    Console.Error.WriteLine($"Failed to save event to cache: {ex.Message}"))

        {
            LoadAll = loadEvents
            Save = saveEvent
        }
