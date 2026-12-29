namespace Nostra.Desktop

open System
open System.Collections.Generic
open Avalonia.Controls
open Avalonia.FuncUI
open Avalonia.FuncUI.DSL
open Avalonia.FuncUI.Types
open Avalonia.Threading

/// The notes whose cards are on screen, which the app asks the counts of, as Amethyst does: what
/// answers, reposts, reacts to or zaps every note it ever showed would fill the store. A card
/// with buttons holds a `watcher` of its note, which watches it while its controls exist: a list
/// (`VirtualList`) makes them for the rows on screen and one screen above and below, and a page
/// waiting hidden keeps its own. The app hears the notes watched once they settle (`listen`).
/// On the UI thread only.
module WatchedNotes =

    // How many cards watch each note, by its id's hex
    let private watching = Dictionary<string, int>()

    // Who hears the notes watched
    let private listeners = List<Set<string> -> unit>()

    /// How long the notes watched must stay the same before the app hears them: a scroll changes
    /// them at each row, and each change asks the relays again
    let settle = TimeSpan.FromMilliseconds 500.0

    /// The notes watched now, by their ids' hex
    let current () = Set.ofSeq watching.Keys

    let private told =
        lazy (
            let timer = DispatcherTimer(Interval = settle)
            timer.Tick.Add(fun _ ->
                timer.Stop()
                let notes = current ()
                for listener in List.ofSeq listeners do
                    listener notes)
            timer)

    // Starts the wait again
    let private changed () =
        told.Value.Stop()
        told.Value.Start()

    /// One more card shows the note
    let watch (note: string) =
        match watching.TryGetValue note with
        | true, count -> watching[note] <- count + 1
        | false, _ ->
            watching[note] <- 1
            changed ()

    /// One card less shows the note
    let unwatch (note: string) =
        match watching.TryGetValue note with
        | true, 1 ->
            watching.Remove note |> ignore
            changed ()
        | true, count -> watching[note] <- count - 1
        | false, _ -> ()

    /// Hears the notes watched, `settle` after they last changed, until disposed
    let listen (listener: Set<string> -> unit) =
        listeners.Add listener
        { new IDisposable with
            member _.Dispose() = listeners.Remove listener |> ignore }

    /// An empty control that watches a note while it exists: FuncUI's component disposes its
    /// effects when it leaves the tree
    let watcher (note: string) : IView =
        Component.create ($"watch:{note}", fun context ->
            context.useEffect (
                (fun () ->
                    watch note
                    { new IDisposable with
                        member _.Dispose() = unwatch note }),
                [ EffectTrigger.AfterInit ])
            Border.create [ Border.isVisible false ])
