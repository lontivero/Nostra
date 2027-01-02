// Helpers for checking the desktop app with .fsx scripts: keys and events, a relay on localhost,
// the app in a folder of its own (with a window or without), finding and driving its controls,
// rendering to PNG. A check loads it and runs with run.sh (see Nostra.Desktop/docs/scripted-checks.md):
//
//   #load "<the repo>/Nostra.Desktop/Checks/Harness.fsx"
//   open Harness
//   let alice, bob = Keys.create (), Keys.create ()
//   let relay = new CheckRelay([ Events.follows alice [ bob ]; Events.note bob 5.0 "hello" ])
//   let app = Running.start { Setup.empty with Accounts = [ Setup.account "Alice" alice ]; Relays = [ relay.Url ] }
//   check "Alice's feed lists Bob's note" (app.Until(fun model -> Model.feedTexts alice model |> List.contains "hello"))
//   Check.finish ()
//
// It uses the DLLs of the last builds of Nostra.Desktop and Nostra.Relay (run.sh builds them first).

#r "../bin/Debug/net10.0/Newtonsoft.Json.dll"
#r "../bin/Debug/net10.0/NBitcoin.Secp256k1.dll"
#r "../bin/Debug/net10.0/BouncyCastle.Cryptography.dll"
#r "../bin/Debug/net10.0/Thoth.Json.Net.dll"
#r "../bin/Debug/net10.0/Avalonia.Base.dll"
#r "../bin/Debug/net10.0/Avalonia.Controls.dll"
#r "../bin/Debug/net10.0/Avalonia.Desktop.dll"
#r "../bin/Debug/net10.0/Avalonia.Skia.dll"
#r "../bin/Debug/net10.0/Avalonia.X11.dll"
#r "../bin/Debug/net10.0/Avalonia.Themes.Fluent.dll"
#r "../bin/Debug/net10.0/Avalonia.FuncUI.dll"
#r "../bin/Debug/net10.0/Avalonia.FuncUI.Elmish.dll"
#r "../bin/Debug/net10.0/AsyncImageLoader.Avalonia.dll"
#r "../bin/Debug/net10.0/Elmish.dll"
#r "../bin/Debug/net10.0/SkiaSharp.dll"
#r "../bin/Debug/net10.0/Nostra.dll"
#r "../bin/Debug/net10.0/Nostra.Ndk.dll"
#r "../bin/Debug/net10.0/Nostra.Desktop.dll"
// The relay the app talks to (CheckRelay)
#r "../../Nostra.Relay/bin/Debug/net10.0/FsToolkit.ErrorHandling.dll"
#r "../../Nostra.Relay/bin/Debug/net10.0/Fumble.dll"
#r "../../Nostra.Relay/bin/Debug/net10.0/Microsoft.Data.Sqlite.dll"
#r "../../Nostra.Relay/bin/Debug/net10.0/SQLitePCLRaw.core.dll"
#r "../../Nostra.Relay/bin/Debug/net10.0/SQLitePCLRaw.batteries_v2.dll"
#r "../../Nostra.Relay/bin/Debug/net10.0/SQLitePCLRaw.provider.e_sqlite3.dll"
#r "../../Nostra.Relay/bin/Debug/net10.0/Suave.dll"
#r "../../Nostra.Relay/bin/Debug/net10.0/Nostra.Relay.dll"

open System
open System.Collections.Concurrent
open System.IO
open System.Net
open System.Text
open System.Threading
open Avalonia
open Avalonia.Controls
open Avalonia.Input
open Avalonia.Input.Platform
open Avalonia.Input.Raw
open Avalonia.Interactivity
open Avalonia.Threading
open Avalonia.VisualTree
open Nostra
open Nostra.Ndk
open Nostra.Desktop

// The app keeps pictures under XDG_DATA_HOME: a check's go to a folder of its own, set before
// anything of the app reads it
let dataHome = Directory.CreateTempSubdirectory("nostra-check-data-").FullName
Environment.SetEnvironmentVariable("XDG_DATA_HOME", dataHome)

/// Where renders go: CHECK_OUTPUT, else the folder of the script that runs
let outputFolder =
    match Environment.GetEnvironmentVariable "CHECK_OUTPUT" with
    | null | "" ->
        match fsi.CommandLineArgs |> Array.tryHead with
        | Some script when script.EndsWith ".fsx" -> Path.GetDirectoryName(Path.GetFullPath script)
        | _ -> Environment.CurrentDirectory
    | folder -> folder

// ---- Results ----

module Check =
    let failures = ResizeArray<string>()

    let that (what: string) (ok: bool) =
        printfn "%s %s" (if ok then "PASS" else "FAIL") what
        if not ok then failures.Add what

    /// Says both values when they differ
    let equal (what: string) (expected: 'a) (actual: 'a) =
        if expected = actual then that what true
        else
            that what false
            printfn "     expected %A\n     got      %A" expected actual

    /// Prints the failures and ends the script: exit code 1 when any failed
    let finish () =
        printfn "\n%d failure(s)" failures.Count
        for failure in failures do printfn "  %s" failure
        exit (if failures.Count = 0 then 0 else 1)

let check = Check.that

// ---- Keys and events ----

type KeyPair =
    { Secret: SecretKey
      Public: AuthorId
      Hex: string }

module Keys =
    let create () =
        let secret = SecretKey.createNewRandom ()
        let pub = SecretKey.getPubKey secret
        { Secret = secret; Public = pub; Hex = AuthorId.toHex pub }

    let npub (key: KeyPair) = Shareable.encodeNpub key.Public

module Events =
    /// Dated `minutesAgo` minutes ago
    let at (minutesAgo: float) (unsigned: Event.UnsignedEvent) =
        { unsigned with CreatedAt = DateTime.UtcNow.AddMinutes(-minutesAgo) }

    let signed (key: KeyPair) (unsigned: Event.UnsignedEvent) = Event.sign key.Secret unsigned

    /// Any event: its kind, tags and content
    let make (key: KeyPair) (minutesAgo: float) (kind: Kind) (tags: Tag list) (content: string) =
        Event.create kind tags content |> at minutesAgo |> signed key

    let note (key: KeyPair) (minutesAgo: float) (text: string) = make key minutesAgo Kind.Text [] text

    /// A note that tags people ("p")
    let mention (key: KeyPair) (minutesAgo: float) (people: KeyPair list) (text: string) =
        make key minutesAgo Kind.Text [ for person in people -> Tag ("p", [ person.Hex ]) ] text

    let reply (key: KeyPair) (minutesAgo: float) (parent: Event) (text: string) =
        Event.createReplyEvent parent "" text |> at minutesAgo |> signed key

    let reaction (key: KeyPair) (minutesAgo: float) (target: Event) (content: string) =
        Event.createReaction target "" content |> at minutesAgo |> signed key

    let repost (key: KeyPair) (minutesAgo: float) (target: Event) =
        Event.createRepost target "" |> at minutesAgo |> signed key

    /// A follow list (kind 3), an hour old
    let follows (key: KeyPair) (followed: KeyPair list) =
        Event.createContactsEvent [ for person in followed -> person.Public ] |> at 60.0 |> signed key

    /// A profile (kind 0) with a name and, if given, a picture, an hour old
    let profile (key: KeyPair) (name: string) (picture: string option) =
        let fields = [ ("name", Thoth.Json.Net.Encode.string name) ] @ (picture |> Option.map (fun url -> "picture", Thoth.Json.Net.Encode.string url) |> Option.toList)
        make key 60.0 Kind.Metadata [] (Thoth.Json.Net.Encode.toString 0 (Thoth.Json.Net.Encode.object fields))

    /// A relay list (NIP-65, kind 10002), an hour old: each relay read and written
    let relayList (key: KeyPair) (relays: string list) =
        make key 60.0 Kind.RelayList [ for relay in relays -> Tag ("r", [ relay ]) ] ""

    let toJson (event: Event) = Thoth.Json.Net.Encode.toString 0 (Event.Encode.event event)

// ---- A relay on localhost ----

/// Nostra.Relay for the app to talk to, run in the script on 127.0.0.1 with its database in
/// memory, holding `events`. Its limits are raised: the app opens more subscriptions, with more
/// filters each, than the relay's defaults allow. `configure` changes its configuration further
/// (its limits, its NIP-11 document). Beside the relay, its server gives pictures (`Picture`).
type CheckRelay(events: Event list, ?configure: Nostra.Relay.Configuration.RelayConfig -> Nostra.Relay.Configuration.RelayConfig) =
    let config =
        let defaults = Nostra.Relay.Configuration.RelayConfig.defaults
        let limitation = { defaults.RelayInfo.Limitation with MaxSubscriptions = 200; MaxFilters = 50 }
        { defaults with
            DatabasePath = $"file:check{Guid.NewGuid():N}?mode=memory&cache=shared"
            RelayInfo = { defaults.RelayInfo with Name = "check relay"; Limitation = limitation } }
        |> defaultArg configure id

    // A database in memory lasts while a connection to it is open
    let keeper = new Microsoft.Data.Sqlite.SqliteConnection($"Data Source={config.DatabasePath}")
    do keeper.Open()

    let context = global.Relay.buildContext config TextWriter.Null
    let store = context.eventStore
    let added = ConcurrentDictionary<string, bool>()
    let received = ConcurrentQueue<Event>()
    let requests = ConcurrentQueue<Nostra.Relay.Request.Filter list>()

    // What clients publish and ask for, as the relay stores and queries it
    let context =
        { context with
            eventStore =
                { store with
                    saveEvent = fun stored ->
                        if not (added.ContainsKey stored.Id) then received.Enqueue stored.Event
                        store.saveEvent stored
                    fetchEvents = fun filters now ->
                        requests.Enqueue filters
                        store.fetchEvents filters now } }

    /// Published as a client publishes it: stored, and sent to the subscriptions it matches
    let add (event: Event) =
        added[EventId.toHex event.Id] <- true
        let client = global.ClientRegistry.ClientId(IPAddress.Loopback, 0us)
        let request = $"""["EVENT",{Events.toJson event}]"""
        match global.MessageProcessing.processRequest context client (global.MessageProcessing.SubscriptionStore()) request |> Async.RunSynchronously with
        | Ok [ Nostra.Relay.Response.RMAck (_, true, _) ] -> ()
        | answer -> failwithf "the relay did not take %s: %A" (EventId.toHex event.Id) answer

    let picture (width: int) (height: int) (color: string) =
        use bitmap = new SkiaSharp.SKBitmap(width, height)
        use canvas = new SkiaSharp.SKCanvas(bitmap)
        canvas.Clear(SkiaSharp.SKColor.Parse color)
        use image = SkiaSharp.SKImage.FromBitmap bitmap
        use data = image.Encode(SkiaSharp.SKEncodedImageFormat.Png, 100)
        data.ToArray()

    let stop = new CancellationTokenSource()

    let port =
        let relay = Nostra.Monad.injectedWith context (global.Relay.webSocketHandler ())
        let answer continuation (http: Suave.Http.HttpContext) =
            match http.request.header "Accept", http.request.header "Upgrade" with
            | Choice1Of2 "application/nostr+json", _ -> global.Relay.relayInformationDocument config.RelayInfo http
            | _, Choice1Of2 "websocket" -> Suave.WebSocket.handShake continuation http
            | _ -> Suave.Successful.OK "Use a Nostr client" http
        // /picture/<width>/<height>/<rrggbb>.png
        let pictures =
            Suave.Filters.pathScan "/picture/%d/%d/%s" (fun (width, height, file) ->
                Suave.Operators.(>=>) (Suave.Successful.ok (picture width height ("#" + file.Replace(".png", "")))) (Suave.Writers.setMimeType "image/png"))
        let server =
            { Suave.Web.defaultConfig with
                cancellationToken = stop.Token
                bindings = [ Suave.Runtime.HttpBinding.createSimple Suave.Runtime.Protocol.HTTP "127.0.0.1" 0 ] }
        let listening, _ = Suave.Web.startWebServerAsync server (Suave.WebPart.choose [ Suave.Operators.(>=>) (Suave.Filters.path "/") (answer relay); pictures ])
        let started = listening |> Async.RunSynchronously
        int started[0].Value.binding.port

    do for event in events do add event

    /// Its address, as the app's relay lists name it
    member _.Url = $"ws://127.0.0.1:{port}"
    /// What NIP-11 asks for, and where its pictures are
    member _.HttpUrl = $"http://127.0.0.1:{port}"
    /// An event it holds from now on, sent to the subscriptions it matches
    member _.Add(event: Event) = add event
    /// The events it holds (the relay's limit of a query at most: 5000)
    member _.Held =
        let everything : Nostra.Relay.Request.Filter =
            { Ids = []; Kinds = []; Authors = []; Limit = Some config.RelayInfo.Limitation.MaxLimit; Since = None; Until = None; Tags = [] }
        match store.fetchEvents [ everything ] DateTime.UtcNow |> Async.RunSynchronously with
        | Ok found -> found |> List.map (Thoth.Json.Net.Decode.unsafeFromString Event.Decode.event)
        | Error error -> failwithf "the relay could not be read: %s" error.Message
    /// The events clients published to it that it stored, in the order they came (not ephemeral
    /// ones, which it does not store)
    member _.Received = List.ofSeq received
    /// The filters of the REQs it answered, in the order they came
    member _.Requests = List.ofSeq requests
    /// The URL of a PNG of a color ("ff0000") it serves
    member this.Picture(width: int, height: int, color: string) = $"{this.HttpUrl}/picture/{width}/{height}/{color}.png"

    interface IDisposable with
        member _.Dispose() =
            stop.Cancel()
            keeper.Dispose()

// ---- Windows and controls ----

type CheckApp() =
    inherit Application()
    override this.Initialize() =
        this.Styles.Add(Avalonia.Themes.Fluent.FluentTheme())
        this.RequestedThemeVariant <- Styling.ThemeVariant.Dark

module Ui =
    let mutable private started = false

    /// Starts Avalonia, once (Running and window do). It must start before anything uses the UI
    /// thread's dispatcher: a dispatcher made before keeps its first timer backend, and the X11
    /// loop is never woken for DispatcherTimers. Popups are drawn in their window, so a render
    /// shows them.
    let start () =
        if not started then
            AppBuilder.Configure<CheckApp>().UsePlatformDetect().UseSkia().With(X11PlatformOptions(OverlayPopups = true)).SetupWithoutStarting() |> ignore
            started <- true

    /// A window of that size, shown (on the user's screen, for the check's time)
    let window (width: int, height: int) =
        start ()
        let window = new Avalonia.FuncUI.Hosts.HostWindow(Width = float width, Height = float height, CanResize = false)
        window.Show()
        window

    /// Runs what waits on the UI thread and lays the window out, a few times: what a message
    /// changed is then drawn
    let settle (window: Window) =
        for _ in 1 .. 8 do
            Dispatcher.UIThread.RunJobs()
            window.UpdateLayout()
            Thread.Sleep 30

    /// Settles the window until the condition holds, or the time is up: whether it held
    let until (window: Window) (timeoutMs: int) (condition: unit -> bool) =
        let watch = Diagnostics.Stopwatch.StartNew()
        let mutable held = condition ()
        while not held && watch.ElapsedMilliseconds < int64 timeoutMs do
            settle window
            held <- condition ()
        held

    /// Runs the UI thread's loop for a while, so that DispatcherTimers fire (RunJobs does not)
    let runFor (milliseconds: int) =
        use cancel = new CancellationTokenSource(milliseconds)
        Dispatcher.UIThread.MainLoop cancel.Token

    /// A view of its own in a window, for a part of the app shown alone
    let show (size: int * int) (view: Avalonia.FuncUI.Types.IView) =
        let window = window size
        (window :> Avalonia.FuncUI.Hosts.IViewHost).Update(Some view)
        settle window
        window

    /// Renders the window to a PNG in the output folder, and gives its path
    let render (window: Window) (name: string) =
        settle window
        let file = Path.Combine(outputFolder, if name.EndsWith ".png" then name else name + ".png")
        let bitmap = new Avalonia.Media.Imaging.RenderTargetBitmap(PixelSize(int window.Width, int window.Height))
        bitmap.Render window
        bitmap.Save(file, Avalonia.Media.Imaging.PngBitmapEncoderOptions())
        printfn "rendered %s" file
        file

    /// A pixel of a rendered PNG
    let pixel (file: string) (x: int, y: int) =
        use bitmap = SkiaSharp.SKBitmap.Decode file
        bitmap.GetPixel(x, y)

    let descendants (root: Visual) : Visual list = root :: List.ofSeq (root.GetVisualDescendants())

    /// The controls of a type under the root that are shown
    let all<'T when 'T :> Control> (root: Visual) =
        descendants root |> List.choose (function :? 'T as control when control.IsEffectivelyVisible -> Some control | _ -> None)

    /// A text block's text: note text is drawn as Run inlines, its Text then empty
    let blockText (block: TextBlock) =
        if not (String.IsNullOrEmpty block.Text) then block.Text
        elif isNull block.Inlines then ""
        else block.Inlines |> Seq.choose (function :? Documents.Run as run -> Some run.Text | _ -> None) |> String.concat ""

    /// The text shown under the root, each text block's joined by spaces
    let textOf (root: Visual) =
        all<TextBlock> root |> List.map blockText |> List.filter (fun text -> text <> "") |> String.concat " "

    let private tipOf (control: Control) =
        match ToolTip.GetTip control with
        | :? string as tip -> tip
        | _ -> ""

    let private labelOf (button: Button) =
        match button.Content with
        | :? string as text -> text
        | _ -> textOf button

    /// The first button shown whose label (its content or text) is the text, or else contains
    /// it, or whose tip starts with it. Fails naming the buttons shown.
    let button (root: Visual) (label: string) =
        let buttons = all<Button> root
        let found =
            buttons |> List.tryFind (fun b -> labelOf b = label)
            |> Option.orElse (buttons |> List.tryFind (fun b -> (labelOf b).Contains label))
            |> Option.orElse (buttons |> List.tryFind (fun b -> (tipOf b).StartsWith label))
        match found with
        | Some button -> button
        | None ->
            let shown = buttons |> List.map (fun b -> match labelOf b, tipOf b with | "", tip -> $"(tip: {tip})" | text, _ -> text) |> List.distinct
            failwithf "no button %A among: %s" label (String.concat " | " shown)

    /// Clicks a button as a click on it does (its Click event)
    let click (button: Button) =
        button.RaiseEvent(RoutedEventArgs(Button.ClickEvent))

    /// The note cards under the root: the borders whose menu starts with "Open here"
    let cards (root: Visual) =
        all<Border> root
        |> List.filter (fun border ->
            match border.ContextMenu with
            | null -> false
            | menu -> menu.Items |> Seq.exists (function :? MenuItem as item -> string item.Header = "Open here" | _ -> false))

    /// The note card whose text contains the text
    let card (root: Visual) (text: string) =
        match cards root |> List.tryFind (fun card -> (textOf card).Contains text) with
        | Some card -> card
        | None -> failwithf "no note card with %A among %d cards" text (cards root).Length

    /// The items of a control's context menu, by header, separators as "----", submenus inside
    let rec private menuItems (items: ItemCollection) : MenuItem list =
        [ for item in items do
            match item with
            | :? MenuItem as menuItem ->
                yield menuItem
                yield! menuItems menuItem.Items
            | _ -> () ]

    let menuHeaders (control: Control) =
        match control.ContextMenu with
        | null -> []
        | menu -> [ for item in menu.Items -> match item with :? MenuItem as i -> string i.Header | :? Separator -> "----" | other -> string other ]

    /// Clicks an item of a control's context menu, or of a submenu in it, by its header
    let clickMenuItem (control: Control) (header: string) =
        match control.ContextMenu with
        | null -> failwith "the control has no context menu"
        | menu ->
            match menuItems menu.Items |> List.tryFind (fun item -> string item.Header = header) with
            | Some item -> item.RaiseEvent(RoutedEventArgs(MenuItem.ClickEvent))
            | None -> failwithf "no menu item %A among %A" header (menuHeaders control)

    /// The middle of a control, in the window's coordinates
    let pointOf (window: Window) (control: Control) =
        control.TranslatePoint(Point(control.Bounds.Width / 2.0, control.Bounds.Height / 2.0), window).Value

    let private inputRoot (window: Window) =
        typeof<TopLevel>.GetProperty("InputRoot", Reflection.BindingFlags.Instance ||| Reflection.BindingFlags.NonPublic ||| Reflection.BindingFlags.Public).GetValue(window) :?> IInputRoot

    let private mouse = new MouseDevice()
    let mutable private time = 1UL

    let private raw (window: Window) (args: RawInputEventArgs) =
        window.PlatformImpl.Input.Invoke args
        // Hit testing finds nothing until the window is drawn
        Thread.Sleep 50
        Dispatcher.UIThread.RunJobs()

    /// A pointer event, as the mouse sends it
    let pointer (window: Window) (kind: RawPointerEventType) (point: Point) =
        time <- time + 10UL
        raw window (RawPointerEventArgs(mouse, time, inputRoot window, kind, point, RawInputModifiers.None))

    let private press (window: Window) (down: RawPointerEventType) (up: RawPointerEventType) (point: Point) =
        pointer window RawPointerEventType.Move point
        pointer window down point
        pointer window up point
        settle window

    let clickAt (window: Window) (point: Point) = press window RawPointerEventType.LeftButtonDown RawPointerEventType.LeftButtonUp point
    let middleClickAt (window: Window) (point: Point) = press window RawPointerEventType.MiddleButtonDown RawPointerEventType.MiddleButtonUp point
    let rightClickAt (window: Window) (point: Point) = press window RawPointerEventType.RightButtonDown RawPointerEventType.RightButtonUp point

    /// Presses, moves in steps and releases: a drag of the mouse
    let drag (window: Window) (from: Point) (target: Point) =
        pointer window RawPointerEventType.Move from
        pointer window RawPointerEventType.LeftButtonDown from
        for step in 1 .. 12 do
            let share = float step / 12.0
            pointer window RawPointerEventType.Move (Point(from.X + (target.X - from.X) * share, from.Y + (target.Y - from.Y) * share))
        pointer window RawPointerEventType.LeftButtonUp target
        settle window

    /// The mouse wheel at a point: a positive y scrolls up
    let wheel (window: Window) (point: Point) (delta: Vector) =
        time <- time + 10UL
        raw window (RawMouseWheelEventArgs(mouse, time, inputRoot window, point, delta, RawInputModifiers.None))
        settle window

    /// Shows a control as under the pointer (its :pointerover pseudo-class)
    let hover (control: Control) =
        (control.Classes :> IPseudoClasses).Add ":pointerover"

    /// Types text in a text box, as the keyboard does
    let typeText (box: TextBox) (text: string) =
        box.Focus() |> ignore
        box.RaiseEvent(TextInputEventArgs(RoutedEvent = InputElement.TextInputEvent, Text = text))

    /// A key pressed on a control: through the tunnel and bubble phases, as a real key goes
    let pressKey (control: Control) (key: Avalonia.Input.Key) (modifiers: KeyModifiers) =
        control.RaiseEvent(KeyEventArgs(RoutedEvent = InputElement.KeyDownEvent, Key = key, KeyModifiers = modifiers))

    /// The text box with that name (`Name`), or else the first shown whose placeholder contains the text
    let textBox (root: Visual) (nameOrPlaceholder: string) =
        let boxes = all<TextBox> root
        match boxes |> List.tryFind (fun box -> box.Name = nameOrPlaceholder) |> Option.orElse (boxes |> List.tryFind (fun box -> (string box.PlaceholderText).Contains nameOrPlaceholder)) with
        | Some box -> box
        | None -> failwithf "no text box %A among: %s" nameOrPlaceholder (boxes |> List.map (fun box -> $"{box.Name}/{box.PlaceholderText}") |> String.concat " | ")

    /// What the clipboard holds, as a copy button left it
    let clipboardText (window: Window) =
        let read = window.Clipboard.TryGetTextAsync()
        while not read.IsCompleted do
            Dispatcher.UIThread.RunJobs()
            Thread.Sleep 10
        read.Result

// ---- The app ----

type AccountSetup =
    { Name: string
      Key: KeyPair
      /// Without it the account is read-only
      WithSecret: bool
      /// A password its secret key is saved encrypted with (NIP-49, at a low cost, so the
      /// check runs fast): it starts locked
      Password: string option }

type Setup =
    { Accounts: AccountSetup list
      /// The shared relays and the search relays of the app's config.json
      Relays: string list
      /// Events in Ndk's store when the app starts
      Stored: Event list
      /// A window of that size, where the app is drawn; None: AppUpdate.update alone, without views
      Window: (int * int) option }

module Setup =
    let empty = { Accounts = []; Relays = []; Stored = []; Window = None }
    let account (name: string) (key: KeyPair) = { Name = name; Key = key; WithSecret = true; Password = None }
    let readOnly (name: string) (key: KeyPair) = { Name = name; Key = key; WithSecret = false; Password = None }
    /// An account whose secret key is saved encrypted with `password`: locked until it is typed
    let locked (name: string) (key: KeyPair) (password: string) = { Name = name; Key = key; WithSecret = true; Password = Some password }

/// The app, running in a folder of its own (accounts, settings, config.json, Ndk's store) as
/// MainWindow runs it: the same program, subscriptions and drawing (`AppProgram`). Its messages
/// are processed on this thread, while it pumps (`Pump`, `Until`, `Settle`).
type Running(setup: Setup) =
    // Before the app uses the dispatcher, even without a window (see Ui.start)
    do Ui.start ()
    let folder = Directory.CreateTempSubdirectory("nostra-check-").FullName
    let accountsFile = Path.Combine(folder, "accounts.json")
    let quoted (items: string list) = items |> List.map (fun item -> "\"" + item + "\"") |> String.concat ", "
    do
        File.WriteAllText(AppConfig.pathNextTo accountsFile, $"""{{ "sharedRelays": [{quoted setup.Relays}], "searchRelays": [{quoted setup.Relays}], "applications": [] }}""")
        let accounts =
            [ for account in setup.Accounts ->
                let encrypted =
                    account.Password
                    |> Option.map (fun password ->
                        match EncryptedSecretKey.encrypt password 8uy KeySecurity.Untracked account.Key.Secret with
                        | Ok encrypted -> encrypted
                        | Error error -> failwithf "could not encrypt the key of %s: %A" account.Name error)
                { Name = account.Name; PublicKey = account.Key.Public; SecretKey = (if account.WithSecret && encrypted.IsNone then Some account.Key.Secret else None)
                  Encrypted = encrypted; Picture = None; Relays = []; Following = [] } : Account ]
        match AccountStore.save accountsFile { Accounts = accounts; Current = accounts |> List.tryHead |> Option.map _.PublicKey } with
        | Ok () -> ()
        | Error error -> failwithf "could not save the accounts: %s" error
        File.WriteAllLines(Path.Combine(folder, "events.jsonl"), setup.Stored |> List.map Events.toJson)
    let ndk = NdkClient.createWith NdkClient.coreConnector (Path.Combine(folder, "ndk")) (EventStore.createFileStore (Path.Combine(folder, "events.jsonl")))
    let window = setup.Window |> Option.map Ui.window
    let mutable model = Unchecked.defaultof<App.Model>
    let mutable dispatch : App.Msg -> unit = ignore
    do
        let init () =
            let initial, cmd = App.initWith ndk accountsFile
            model <- initial
            initial, cmd @ [ fun d -> dispatch <- d ]
        let update msg current =
            let next, cmd = AppUpdate.update msg current
            model <- next
            next, cmd
        let program = AppProgram.make init update
        match window with
        | Some window -> program |> UICmd.withBatchedHost window |> Elmish.Program.run
        | None -> program |> Elmish.Program.withSetState (fun _ _ -> ()) |> Elmish.Program.run

    let pumpOnce () =
        Dispatcher.UIThread.RunJobs()
        window |> Option.iter (fun window -> window.UpdateLayout())
        Thread.Sleep 20

    /// Starts the app and lets it start: until every account has its session and the app sees its
    /// relays connected (it publishes only to those, as Ndk's snapshot of each second says), or 10 s
    static member start (setup: Setup) =
        let running = new Running(setup)
        let ready (model: App.Model) =
            model.Sessions.Count = setup.Accounts.Length
            && model.AppSettings.Relays.Relays |> List.forall (fun relay -> relay.Status = RelayConnected)
        if not (running.Until(ready, 10000)) then printfn "     the app did not get ready: its sessions or relays are missing"
        running

    /// The model as the last message left it
    member _.Model = model
    member _.Ndk = ndk
    /// The folder the app keeps its files in
    member _.Folder = folder
    member _.AccountsFile = accountsFile
    /// The window it is drawn in (fails without one)
    member _.Window = match window with Some window -> window | None -> failwith "the app has no window: give the setup a Window"

    /// Sends a message, as a control does, and lets it settle
    member this.Dispatch(msg: App.Msg) =
        dispatch msg
        this.Settle()

    /// Processes what waits for the UI thread a few times: enough for a message and its drawing
    member _.Settle() =
        match window with
        | Some window -> Ui.settle window
        | None -> for _ in 1 .. 5 do pumpOnce ()

    /// Lets the app run for a while: relays answer, commands come back
    member _.Pump(milliseconds: int) =
        let watch = Diagnostics.Stopwatch.StartNew()
        while watch.ElapsedMilliseconds < int64 milliseconds do pumpOnce ()

    /// Lets the app run until the condition holds of its model, or the time is up (10 s
    /// unless given): whether it held. Prefer it to Pump: it waits only as long as needed.
    member this.Until(condition: App.Model -> bool, ?timeoutMs: int) =
        let timeout = defaultArg timeoutMs 10000
        let watch = Diagnostics.Stopwatch.StartNew()
        let mutable held = condition model
        while not held && watch.ElapsedMilliseconds < int64 timeout do
            pumpOnce ()
            held <- condition model
        if not held then printfn "     (waited %d ms in vain)" timeout
        else this.Settle()
        held

    /// Renders the window to a PNG in the output folder
    member this.Render(name: string) = Ui.render this.Window name

    interface IDisposable with
        member _.Dispose() = window |> Option.iter _.Close()

// ---- Reading the model ----

module Model =
    let private isFeedOf (key: KeyPair) (column: Home.Column) =
        match column.Page with
        | Home.FeedPage (Follows feedOf) -> AuthorId.equals feedOf key.Public
        | _ -> false

    /// The notes of an account's feed (or any author's a column shows), newest first
    let feedNotes (key: KeyPair) (model: App.Model) =
        Feed.feedList (Follows key.Public) model.Home.Feed |> Option.map _.Events |> Option.defaultValue []

    /// The notes of one of an account's tag feeds, by the "d" tag of its set, newest first
    let tagFeedTexts (key: KeyPair) (identifier: string) (model: App.Model) =
        Feed.feedList (Tagged (key.Public, identifier)) model.Home.Feed |> Option.map (_.Events >> List.map _.Content) |> Option.defaultValue []

    let feedTexts (key: KeyPair) (model: App.Model) = feedNotes key model |> List.map _.Content

    /// The column that shows an author's feed
    let feedColumn (key: KeyPair) (model: App.Model) = model.Home.Columns |> List.tryFind (isFeedOf key)

    /// An account's session (its pages' models)
    let session (key: KeyPair) (model: App.Model) = App.sessionOf key.Public model

    /// A note the feed's cache holds, as cards draw it
    let cached (event: Event) (model: App.Model) = model.Home.Feed.EventCache |> Map.tryFind (EventId.toBytes event.Id)

    let private pageName (page: Home.Page) =
        match page with
        | Home.FeedPage (Follows feedOf) -> $"Feed {(AuthorId.toHex feedOf)[..7]}"
        | Home.FeedPage (Tagged (account, identifier)) -> $"Tag feed {identifier} {(AuthorId.toHex account)[..7]}"
        | Home.MenuPage (account, page) -> $"{page} {(AuthorId.toHex account)[..7]}"
        | other -> (string other).Split([| ' '; '\n' |], 2)[0]

    /// The columns, each with its id, page and Back, in a line
    let describeColumns (model: App.Model) =
        model.Home.Columns
        |> List.map (fun column ->
            let back = if column.Back.IsEmpty then "" else " < " + (column.Back |> List.map pageName |> String.concat " < ")
            $"{column.Id}:{pageName column.Page}{back}")
        |> String.concat " | "
