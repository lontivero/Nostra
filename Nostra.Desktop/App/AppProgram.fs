namespace Nostra.Desktop

open System
open Avalonia.Controls
open Avalonia.Threading
open Nostra
open Nostra.Client.Request
open Nostra.Desktop.Domain
open Nostra.Desktop.Infrastructure
open Nostra.Desktop.Store

/// The app's Elmish program, without its host: MainWindow runs it, and so do the scripts that
/// check the app (Nostra.Desktop/Checks/Harness.fsx), with an init and update of their own.
module AppProgram =
    /// What the app hears besides its views: Ndk's events, the notes on screen and the relay traffic
    let subscriptions (model: App.Model) =
        let sub dispatch =
            let wrappedDispatch msg =
                Dispatcher.UIThread.Post(fun () -> dispatch msg)
            let watcher = AppEvents.initializeNostrClient model.Ndk wrappedDispatch
            wrappedDispatch App.StartSession
            watcher
        // The notes on screen, whose counts the app asks for: heard on the UI thread
        let watchedNotes dispatch = WatchedNotes.listen (App.NotesWatched >> dispatch)
        // The relay traffic, read while its panel is open and not paused: the recorder is
        // looked at a few times a second, on the UI thread, and read when it changed
        let relayTraffic dispatch =
            let read = ref -1L
            let readAgain () =
                if RelayTraffic.version model.Ndk.Traffic <> read.Value then
                    let version, entries = RelayTraffic.read model.Ndk.Traffic
                    read.Value <- version
                    dispatch (App.TrafficMsg (TrafficPanel.Read (version, entries)))
            let timer = DispatcherTimer(Interval = TimeSpan.FromMilliseconds 300.0)
            timer.Tick.Add(fun _ -> readAgain ())
            timer.Start()
            // Not while Elmish starts the subscription
            Dispatcher.UIThread.Post(fun () -> if timer.IsEnabled then readAgain ())
            { new IDisposable with
                member _.Dispose () = timer.Stop() }
        [ ["nostr"], sub
          ["watched-notes"], watchedNotes
          if TrafficPanel.isReading model.Traffic then
              ["relay-traffic"], relayTraffic ]

    let make (init: unit -> App.Model * Elmish.Cmd<App.Msg>) (update: App.Msg -> App.Model -> App.Model * Elmish.Cmd<App.Msg>) =
        Elmish.Program.mkProgram init update AppView.view
        |> Elmish.Program.withSubscription subscriptions

type MainWindow() as this =
    inherit Avalonia.FuncUI.Hosts.HostWindow()

    do
        base.Title <- "Nostra - Nostr Client"
        base.Width <- 1200.0
        base.Height <- 800.0
        // Made from Assets/nostra.svg. On Linux the window manager shows it; the packages also
        // install the icon for the desktop file, the Windows executable has it, and so does the
        // macOS bundle
        match typeof<MainWindow>.Assembly.GetManifestResourceStream "nostra.png" with
        | null -> ()
        | stream ->
            use stream = stream
            base.Icon <- WindowIcon(stream)

        AppProgram.make App.init AppUpdate.update
        |> UICmd.withBatchedHost this
        |> Elmish.Program.run
