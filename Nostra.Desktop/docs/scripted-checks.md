# Checking the app with scripts

`Checks/Harness.fsx` runs the app as `MainWindow` does (`AppProgram.make`: the same update,
subscriptions and drawing) against Nostra.Relay, in a folder of its own, with a window or without.
A check is an `.fsx` file in the scratchpad that loads it; `Checks/SelfTest.fsx` checks the
harness itself and shows how each part is used:

    Nostra.Desktop/Checks/run.sh <scratchpad>/check.fsx [--no-build]

`run.sh` builds the app and the relay (the harness loads their last builds), adds the native
libraries `dotnet fsi` does not find (libICE, libSM, Skia's, sqlite's, libvlc) and stops the
script after `CHECK_TIMEOUT` seconds (300). Renders go beside the script, or to `CHECK_OUTPUT`.
SelfTest runs in about 14 s.

What the harness gives:

- `check`, `Check.equal`, `Check.finish ()` (prints the failures, sets the exit code).
- `Keys.create ()` and `Events`: notes, mentions, replies, reactions, reposts, follow lists,
  profiles, relay lists, signed and dated in minutes ago.
- `CheckRelay(events)`: Nostra.Relay, run in the script on localhost with its database in memory,
  holding `events`. It sees what clients publish (`Received`) and the filters of their REQs
  (`Requests`); `Add` publishes an event as a client would, to the subscriptions it matches;
  `Held` reads its database. Its limits are raised, as the app opens more subscriptions than its
  defaults allow (a REQ without a limit still gets 50 events at most); a second argument changes
  its configuration. It knows no NIP-50: a search REQ gets what the rest of its filter matches.
  Its server also gives pictures (`Picture (w, h, "rrggbb")`). Suave prints a line as it starts.
- `Running.start setup`: the app with accounts (`Setup.account`, `Setup.readOnly`, and
  `Setup.locked`, its key saved with a password, see Key passwords), relays and
  stored events, in a temp folder (accounts.json, config.json, events.jsonl). It returns once
  every account has its session and the app sees its relays connected. `Dispatch`, `Model`,
  `Until (condition)`, `Pump ms`, `Settle ()`, `Render name`. `Model.*` reads feeds, sessions,
  the cache and the columns.
- `Ui`: find controls (`button` by label or tip, `card`, `textBox`, `all<'T>`, `textOf`), and
  drive them (`click`, `clickAt`, `middleClickAt`, `rightClickAt`, `drag`, `wheel`, `hover`,
  `typeText`, `pressKey`, `clickMenuItem`), `runFor ms` to let timers fire, `show` a view alone,
  `render` to a PNG the Read tool displays, `pixel`.
- Pictures are cached in a temp `XDG_DATA_HOME`, never in the user's `~/.local/share/nostra`.

What it learned, and what it does not cover:

- Avalonia must start (`Ui.start`, which `Running` calls) before anything uses the UI thread's
  dispatcher: a dispatcher made before never wakes the X11 loop for `DispatcherTimer`s.
- The app publishes only to the relays it sees connected, from Ndk's snapshot each second:
  sending before that fails with "no relay to send it to".
- Hit-testing finds nothing until the window is drawn: the pointer helpers settle the window
  after each click and drag.
- Note text is drawn as `Run` inlines, so `TextBlock.Text` is empty: `Ui.blockText` reads them.
- Controls come in the tree's order, not the window's: the unlock prompt, drawn above the
  columns, is its grid's last child, so its "Password" box comes after Settings' (which has the
  same placeholder) and `Ui.button "Unlock"` finds the prompt's first.
- `Pump`, `Until` and `Settle` run the UI thread's jobs, not its timers (`Ui.runFor` does).
  `MainLoop` does not return while no window is open: without one, pump instead.
- Drops: pass `RawDragEvent(DragDropDevice.Instance, RawDragEventType.DragEnter, inputRoot, point,
  dataTransfer, effects, RawInputModifiers.None)` to `window.PlatformImpl.Input` (`inputRoot` from
  `TopLevel.InputRoot` by reflection, as `Ui.pointer` does), with a `DataTransfer` of
  `DataTransferItem.CreateFile` items; its `Effects` then hold the answer. Files come from
  `window.StorageProvider.TryGetFileFromPathAsync`: wait for it while pumping, as blocking the UI
  thread on it never returns. A file dialog can be tested with an `IStorageProvider` of the
  script's own; the window's would open the real one.
- Videos: add `#r` LibVLCSharp. `VideoPlayer.view` can be shown alone, and its
  `VideoPlayerControl` driven with keys (Space, the arrows) and its seek bar's `Value`. Its
  surface draws in a render. A server of videos must answer range requests (206 and
  Content-Range): without them libvlc took no frame.
- The Avalonia.Headless package in the NuGet cache is 11.x and does not work with Avalonia 12.
- `AppUpdate.update` alone, without the harness: `App.initWith ndk accountsFile` with an Ndk from
  `NdkClient.createWith` and an accounts file in a temp folder. `App.init` reads and writes the
  user's real accounts file, and the settings.json and config.json beside it.
