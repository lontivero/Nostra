# Checking the app with scripts

- Quick checks without the GUI: build, then load the built DLLs into an `.fsx` file and run it
  with `dotnet fsi`. Put the script in the scratchpad, not in the repo.
  `#r "Nostra.Desktop/bin/Debug/net10.0/<X>.dll"` for NBitcoin.Secp256k1, Thoth.Json.Net,
  Avalonia.Base, Avalonia.Controls, Avalonia.FuncUI, Avalonia.FuncUI.Elmish, Elmish, Nostra,
  Nostra.Ndk and Nostra.Desktop. `App.update` can be driven directly with an `NdkClient` made by
  `NdkClient.createWith` in a temp directory, with an offline connector (`fun _ _ -> async { return failwith "offline" }`)
  or `NdkClient.coreConnector`, and `EventStore.createFileStore` there too. Start the model with
  `App.initWith ndk accountsFile`, with the accounts file in a temp directory too: `App.init` reads
  and writes the user's real one, and the settings.json and config.json beside it (a script's
  config.json is written there from the one in the bin folder). Pictures cached on disk go to
  `~/.local/share/nostra` (Ndk's `images`, `PictureCache.defaultFolder`): to keep a script's out
  of it, run the script with `XDG_DATA_HOME` set to a temp directory.
- Visual checks: an `.fsx` file can also show a view and render it to a PNG, which the Read tool
  can display.
  - Add these `#r` lines too: Avalonia.Desktop, Avalonia.Skia, Avalonia.X11 and Avalonia.Themes.Fluent.
  - Start Avalonia with `AppBuilder.Configure<App>().UsePlatformDetect().UseSkia().SetupWithoutStarting()`,
    using an `Application` that adds `FluentTheme` and the dark theme variant.
  - Host the view in a `HostWindow` with `Program.withHost`, then `Show` the window. The window
    appears on the user's screen for a few seconds. `CanResize = false` keeps a tiling window
    manager from resizing it. To show the model of a loop that drives `App.update`, host an Elmish
    program whose messages are the new models (`Program.withSubscription` gives its dispatch).
  - To let a change take effect, call `Dispatcher.UIThread.RunJobs()` and then `window.UpdateLayout()`.
  - To render, call `RenderTargetBitmap.Render window` and then `Save`.
  - To click a button, raise `Button.ClickEvent` on it. To show hover, add `:pointerover` through
    `IPseudoClasses`. Read pixels with SkiaSharp's `SKBitmap.Decode`.
  - Real mouse input (drags): pass `RawPointerEventArgs(new MouseDevice(), timestamp, inputRoot,
    RawPointerEventType.LeftButtonDown, point, RawInputModifiers.None)` to `window.PlatformImpl.Input`.
    Get `inputRoot` from `TopLevel.InputRoot` by reflection. Hit-testing finds nothing until the
    window is drawn: sleep about 50 ms after each `RunJobs`, and after each event sent.
  - Note text is drawn as `Run` inlines, so its `TextBlock.Text` is empty: read the runs.
  - `Program.withTrace` does not see the initial model. To read the model, keep it from the view function.
  - `RunJobs` does not fire `DispatcherTimer`s. To let timers run, run
    `Dispatcher.UIThread.MainLoop` with a `CancellationToken` that cancels after a while.
    `MainLoop` does not return while no window is open: without one, call `RunJobs` and sleep.
  - A relay to talk to can run in the script: an `HttpListener` on localhost accepts websockets
    (`AcceptWebSocketAsync`) and answers http requests with a NIP-11 document. Hand
    `App.initializeNostrClient` a dispatch that queues messages, and run them through `App.update`.
  - The clipboard works: `window.Clipboard.TryGetTextAsync()` reads what a copy button copied.
  - Popups are windows of their own, out of a render of the window: start Avalonia with
    `.With(X11PlatformOptions(OverlayPopups = true))` to draw them in the window.
  - Typing: raise `TextInputEventArgs(RoutedEvent = InputElement.TextInputEvent, Text = ...)` on
    a text box. Keys: raise `KeyEventArgs(RoutedEvent = InputElement.KeyDownEvent, Key = ...)`,
    which goes through the tunnel and bubble phases as a real key does.
  - The mouse wheel: pass `RawMouseWheelEventArgs` the same way. Pictures to load can be served
    from the script with an `HttpListener` on localhost, made with SkiaSharp (in the bin folder).
  - Drops: pass `RawDragEvent(DragDropDevice.Instance, RawDragEventType.DragEnter, inputRoot, point,
    dataTransfer, effects, RawInputModifiers.None)` the same way, with a `DataTransfer` of
    `DataTransferItem.CreateFile` items; its `Effects` then hold the answer. Files come from
    `window.StorageProvider.TryGetFileFromPathAsync`: wait for it while calling `RunJobs`, as
    blocking the UI thread on it never returns. A file dialog can be tested with an
    `IStorageProvider` of the script's own; the window's would open the real one.
  - The Avalonia.Headless package in the NuGet cache is 11.x and does not work with Avalonia 12.
  - Run the script with the libICE/libSM `LD_LIBRARY_PATH` of Running in `Nostra.Desktop/CLAUDE.md`.
  - Videos: add LibVLCSharp to the `#r` lines. `VideoPlayer.view` can be hosted alone, and its
    `VideoPlayerControl` driven with keys (Space, the arrows) and its seek bar's `Value`. Its
    surface draws in a render of the window. A server of videos in a script must answer range
    requests (206 and Content-Range): without them libvlc took no frame.
