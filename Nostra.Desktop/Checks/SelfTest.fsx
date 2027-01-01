// The harness's own check: every helper, against the app. Run it after changing Harness.fsx:
//   Nostra.Desktop/Checks/run.sh Nostra.Desktop/Checks/SelfTest.fsx
// Its renders go to CHECK_OUTPUT, else beside it: set CHECK_OUTPUT to keep them out of the repo.
#load "Harness.fsx"
open System
open System.IO
open Avalonia
open Avalonia.Controls
open Avalonia.FuncUI.DSL
open Avalonia.Input
open Avalonia.Input.Platform
open Avalonia.Threading
open Nostra
open Nostra.Desktop
open Harness

let alice, bob, carol = Keys.create (), Keys.create (), Keys.create ()
let older = [ for i in 1 .. 30 -> Events.note bob (float (10 + i)) $"older note {i}" ]
let relay =
    new CheckRelay(
        [ Events.follows alice [ bob ]
          Events.profile bob "Bob" None
          Events.note bob 5.0 "hello from Bob"
          Events.note carol 4.0 "hello from Carol"
          Events.mention carol 3.0 [ alice ] "hi Alice" ]
        @ older)

printfn "== Without a window"
check "pictures go to the check's own folder" (PictureCache.defaultFolder.StartsWith dataHome)
let app = Running.start { Setup.empty with Accounts = [ Setup.account "Alice" alice ]; Relays = [ relay.Url ] }
check "the account has a session" (app.Model.Sessions.Count = 1)
check "the feed lists the followed author's note" (app.Until(fun model -> Model.feedTexts alice model |> List.contains "hello from Bob"))
check "and not a stranger's" (not (Model.feedTexts alice app.Model |> List.contains "hello from Carol"))
check "the mention is a notification" (app.Until(fun model -> (Model.session alice model).Value.Notifications.Items.Length >= 1))
check "the relay got REQs" (not relay.Requests.IsEmpty)
let http = new Net.Http.HttpClient()
let png = http.GetByteArrayAsync(relay.Picture(4, 4, "ff0000")).Result
check "the relay's server gives pictures" (png.Length > 8 && Text.Encoding.ASCII.GetString(png, 1, 3) = "PNG")
let infoRequest = new Net.Http.HttpRequestMessage(Net.Http.HttpMethod.Get, relay.HttpUrl)
infoRequest.Headers.Add("Accept", "application/nostr+json")
check "and its NIP-11 document" ((http.Send infoRequest).Content.ReadAsStringAsync().Result.Contains "check relay")
app.Dispatch(App.HomeMsg (Home.ComposeMsg (Compose.OpenComposer alice.Public)))
app.Dispatch(App.HomeMsg (Home.ComposeMsg (Compose.UpdateComposeText "a note from Alice")))
app.Dispatch(App.HomeMsg (Home.ComposeMsg Compose.SendNote))
check "a note sent reaches the relay, signed by the account" (
    app.Until(fun _ -> relay.Received |> List.exists (fun e -> e.Content = "a note from Alice" && AuthorId.equals e.PubKey alice.Public)))
relay.Add(Events.note bob 0.0 "a live note")
check "a note the relay gets later reaches the feed" (app.Until(fun model -> Model.feedTexts alice model |> List.contains "a live note"))
check "the cache holds a note of the feed" ((Model.cached (relay.Held |> List.find (fun e -> e.Content = "hello from Bob")) app.Model).IsSome)
printfn "   columns: %s" (Model.describeColumns app.Model)

printfn "== With a window"
let shown = Running.start { Setup.empty with Accounts = [ Setup.account "Alice" alice ]; Relays = [ relay.Url ]; Window = Some (1200, 800) }
let window = shown.Window
check "the feed is drawn" (Ui.until window 10000 (fun () -> (Ui.textOf window).Contains "hello from Bob"))
let first = shown.Render "selftest-app"
check "the render is a PNG of the window" (File.Exists first && (Ui.pixel first (5, 5)).Alpha = 255uy)
let card = Ui.card window "hello from Bob"
check "a note card's menu starts with the opening items" (Ui.menuHeaders card |> List.take 2 = [ "Open here"; "Open right" ])

// A left click opens the thread in the column, Back shows the feed again
Ui.clickAt window (Ui.pointOf window card)
let isThread (column: Home.Column) = match column.Page with Home.ThreadPage _ -> true | _ -> false
check "a left click on a card opens its thread in place" (shown.Until(fun model -> model.Home.Columns.Length = 1 && isThread model.Home.Columns.Head))
Ui.click (Ui.button window "← Back")
check "Back shows the feed again" (shown.Until(fun model -> not (isThread model.Home.Columns.Head)))

// A middle click opens it right of the feed; dragging its head puts it first
Ui.middleClickAt window (Ui.pointOf window (Ui.card window "hello from Bob"))
check "a middle click opens it in a column on the right" (shown.Until(fun model -> model.Home.Columns.Length = 2 && isThread model.Home.Columns[1]))
let threadTitle = Ui.all<TextBlock> window |> List.find (fun block -> block.Text = "Thread")
let from = Ui.pointOf window threadTitle
Ui.drag window from (Point(from.X - 700.0, from.Y))
check "dragging the thread's head before the feed moves it first" (shown.Until(fun model -> isThread model.Home.Columns.Head))
printfn "   columns: %s" (Model.describeColumns shown.Model)

// The wheel scrolls the feed
let feedText = Ui.all<TextBlock> window |> List.find (fun block -> Ui.blockText block = "older note 1")
let scrolled () = Ui.all<ScrollViewer> window |> List.exists (fun viewer -> viewer.Offset.Y > 0.0)
Ui.wheel window (Ui.pointOf window feedText) (Vector(0.0, -5.0))
check "the wheel scrolls a column" (Ui.until window 2000 scrolled)

// The compose box: the "+" button by its tip, typing, the Send button
Ui.click (Ui.button window "New note")
shown.Settle()
let box = Ui.textBox window "Type your message"
Ui.typeText box "typed in the box"
check "typing reaches the model" (shown.Until(fun model -> model.Home.Compose.Text = "typed in the box"))
Ui.click (Ui.button window "Send")
check "Send publishes it" (shown.Until(fun _ -> relay.Received |> List.exists (fun e -> e.Content = "typed in the box")))
shown.Render "selftest-sent" |> ignore

// Hover, keys, the clipboard, timers, a view alone
let send = Ui.all<Button> window |> List.head
Ui.hover send
check "hover sets :pointerover" (send.Classes.Contains ":pointerover")
let pressed = ref false
box.KeyDown.Add(fun e -> if e.Key = Key.Escape then pressed.Value <- true)
Ui.pressKey box Key.Escape KeyModifiers.None
check "a key reaches the control" pressed.Value
let timerTicks () =
    let ticks = ref 0
    let timer = DispatcherTimer(Interval = TimeSpan.FromMilliseconds 50.0)
    timer.Tick.Add(fun _ -> ticks.Value <- ticks.Value + 1)
    timer.Start()
    Ui.runFor 400
    timer.Stop()
    ticks.Value
check "timers fire while the loop runs" (timerTicks () >= 3)
window.Clipboard.SetTextAsync "copied" |> ignore
check "the clipboard is read" (Ui.clipboardText window = "copied")
let alone = Ui.show (300, 80) (TextBlock.create [ TextBlock.text "a view alone" ])
check "a view shows alone" ((Ui.textOf alone).Contains "a view alone")
alone.Close()

let missing = try Ui.button window "No such button" |> ignore; "" with error -> error.Message
check "a missing button is told with the buttons shown" (missing.StartsWith "no button" && missing.Contains "App settings")

Check.finish ()
