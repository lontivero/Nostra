# Nostra

F# tools for Nostr: a protocol library, a relay, a CLI client, a relay-pool library (Ndk) and an
Avalonia desktop client. Code style is in `CODING_STYLE.md`: functional-first, modules and
records instead of classes, pipelines, Option/Result, companion modules next to their type.

## Projects

| Project | What it is | Depends on |
|---|---|---|
| `Nostra` | Protocol: keys, events, tags, filters, NIP-19 (`Shareable`), relay client | none |
| `Nostra.Ndk` | Relay pool, accounts, subscriptions, dedup, event store. One file: `Library.fs` | Nostra |
| `Nostra.Desktop` | Avalonia + FuncUI Elmish client | Nostra, Nostra.Ndk |
| `Nostra.Relay` | sqlite relay | Nostra |
| `Nostra.Client` | CLI client | Nostra |
| `Nostra.Tests` | xUnit + FsUnit; `NdkTests.fs` tests Ndk's pure `Update.update` | all of the above |

F# compiles files in `.fsproj` order. A new file must be listed after everything it uses.

## Commands

- Build: `dotnet build Nostra.Desktop` (or the whole `Nostra.sln`). NostrService.fs has some
  FS3261 nullness warnings that are already there.
- Test: `dotnet test Nostra.Tests`, filter with `--filter "FullyQualifiedName~Ndk"`.
- Run the desktop app: the devshell's `LD_LIBRARY_PATH` lacks libICE and libSM, which Avalonia
  needs. For a one-off run, add them on the command line without editing `flake.nix`:
  `LD_LIBRARY_PATH="$LD_LIBRARY_PATH:$(ls -d /nix/store/*-libICE-*/lib | grep -v -- -dev/ | head -1):$(ls -d /nix/store/*-libSM-*/lib | grep -v -- -dev/ | head -1)" timeout 25 dotnet run --no-build --project Nostra.Desktop`
- Quick checks without the GUI: build, then load the built DLLs into an `.fsx` file and run it
  with `dotnet fsi`. Put the script in the scratchpad, not in the repo.
  `#r "Nostra.Desktop/bin/Debug/net10.0/<X>.dll"` for NBitcoin.Secp256k1, Thoth.Json.Net,
  Avalonia.Base, Avalonia.Controls, Avalonia.FuncUI, Avalonia.FuncUI.Elmish, Elmish, Nostra,
  Nostra.Ndk and Nostra.Desktop. `App.update` can be driven directly with an `NdkClient` built
  from `Library.create` with an offline connector (`fun _ _ -> async { return failwith "offline" }`)
  and `EventStore.createFileStore` in a temp directory.
- Visual checks: an `.fsx` file can also show a view and render it to a PNG, which the Read tool
  can display.
  - Add these `#r` lines too: Avalonia.Desktop, Avalonia.Skia, Avalonia.X11 and Avalonia.Themes.Fluent.
  - Start Avalonia with `AppBuilder.Configure<App>().UsePlatformDetect().UseSkia().SetupWithoutStarting()`,
    using an `Application` that adds `FluentTheme` and the dark theme variant.
  - Host the view in a `HostWindow` with `Program.withHost`, then `Show` the window. The window
    appears on the user's screen for a few seconds.
  - To let a change take effect, call `Dispatcher.UIThread.RunJobs()` and then `window.UpdateLayout()`.
  - To render, call `RenderTargetBitmap.Render window` and then `Save`.
  - To click a button, raise `Button.ClickEvent` on it. To show hover, add `:pointerover` through
    `IPseudoClasses`. Read pixels with SkiaSharp's `SKBitmap.Decode`.
  - Real mouse input (drags): pass `RawPointerEventArgs(new MouseDevice(), timestamp, inputRoot,
    RawPointerEventType.LeftButtonDown, point, RawInputModifiers.None)` to `window.PlatformImpl.Input`.
    Get `inputRoot` from `TopLevel.InputRoot` by reflection.
  - The Avalonia.Headless package in the NuGet cache is 11.x and does not work with Avalonia 12.
  - Run the script with the libICE/libSM `LD_LIBRARY_PATH` above.
- There is no `python3` in the devshell. Use the Edit tool, sed or `git apply`.
- The pre-commit hook (`Contrib/trailing-spaces.nix`) strips trailing whitespace, refuses empty
  commits and runs `dotnet test` on the staged change.

## Nostra.Ndk (`Nostra.Ndk/Library.fs`)

The file is split into modules, in this order:

- `SeenEvents`: dedup. An event is passed on once, with the subscription id it first came on.
- `EventStore`: a JSONL file of events, loaded at startup.
- `ImageCache`, `RelayPool`, `State`, `Outbox`.
- `Msg` and `Effect`: the commands and the side effects.
- `Update.update`: a pure function from `Msg` and `LibraryState` to the new state and a list of `Effect`s.
- `EffectExecutor`: runs the effects.
- `Library`: a `MailboxProcessor` agent exposed as a record of functions (`Subscribe`, `Publish`,
  `AddAccount`, `GetEvents`, `GetUsers`...).

Concepts:
- **Relay reasons**: a relay stays connected while it has a reason. The reasons are
  `Chosen` (the app connected it), `AccountRelay` (it is in an account's NIP-65 list) and `Publishing`.
- **Subscription owner**: `Application` or `Account of AuthorId`. An account's subscriptions also
  go to its NIP-65 relays. `RemoveAccount` closes them, and drops relays nothing else needs.
- `State.Users`: the latest profile, contacts and relay list of each author, keyed by pubkey bytes.
- The agent is asynchronous: state read right after a dispatch may not include it yet.

## Nostra.Desktop

Elmish MVU. `App.fs` holds the composed `Model` and `Msg`, `update`, the view and the startup
wiring in `MainWindow`. Folders, in compile order:

- `Domain/`: `Profile`, `Note`, cached variants, view models.
- `Infrastructure/Types.fs`: `Account` (with `Account.parseKey` for nsec, npub or hex public key),
  `FeedEvent`, `AppPage` and the relay and stats types.
- `Infrastructure/DomainStore.fs`: central store of profiles, notes, contacts and bookmarks, changed through `StoreMsg`.
- `Infrastructure/NdkClient.fs`: the app's wrapper around Ndk. `Handlers` receives the callbacks.
  `Owners` maps each subscription id to its account. `watch` polls a relay snapshot every second.
- `Infrastructure/NostrService.fs`: filters and subscriptions (`fetchAccountMetadata`,
  `subscribeMetadataOnly`, `subscribeEventsOnly`, `fetchProfiles`, `fetchEvents`), `classifyEvent`,
  signing `Publication`s, NIP-05 and URL previews.
- `Views/`: one module per screen. `Navigation` is the sidebar and owns the account list and `CurrentAccount`.
  `Home` contains `Feed` and the compose box.
  - The compose box is hidden until the round accent-colored "+" button in the feed's bottom-left
    corner opens it (`ComposerOpen`). It then sits at the top of the feed.
  - It opens by itself for a reply or a failed publish (`RestoreDraft`), and closes on send or cancel.
  - The bar along its bottom edge resizes it. During the drag the control's `Height` is set
    directly; on release, `ResizeComposer` stores the height in the model (`ComposerHeight`).

**Child module pattern.** Each view module has `Model`, `Msg`, `ExternalMsg`, `init` and
`update : Msg -> Model -> Model * ExternalMsg`. App wraps child messages (`HomeMsg`, ...) and reacts
to their `ExternalMsg` in `handleXExternal`. Children never issue commands; App does.

**Event flow.**
1. Ndk calls back on its own thread.
2. `App.initializeNostrClient` turns the event into an App `Msg` with `classifyEvent`:
   `NostrEventReceived (owner, note)`, `NostrProfileReceived`, `NostrContactsReceived` or `NostrRelayListReceived`.
3. `MainWindow` posts every dispatch to the UI thread with `Dispatcher.UIThread.Post`.

**Account startup ("metadata first").**
1. `InitializeAccount` adds the hardcoded npub and calls `showAccount`, which runs
   `NdkClient.addAccount` and `fetchAccountMetadata`, then sends the stored profile, contacts and relay list.
2. When the current account's contacts arrive, `NostrContactsReceived` runs `subscribeMetadataOnly`
   for them. The subscription is recorded in `PendingMetadataSubscriptions`.
3. Its EOSE (`MetadataEoseReceived`) starts `subscribeEventsOnly` for the notes.
4. Missing notes and profiles are batched: `QueueNoteFetches` and `QueueProfileFetches`, then the
   `FetchQueued*` messages after 300 ms.

**Multiple accounts.**
- Navigation's `AccountSwitched` makes App call `leaveAccount` on the old account and `showAccount` on the new one.
- `leaveAccount` removes the old account from Ndk and resets its per-account state with each
  module's `forAnotherAccount` or `init`. Caches survive.
- Notes from subscriptions of an account that is no longer current are dropped.
- Accounts without a secret key are read-only. Secret keys live in memory only and are never written to disk.
- Accounts are not saved. Open gaps are listed in `Nostra.Desktop/multi-account-gaps.md`.

**Gotchas.**
- Async commands must dispatch on the UI thread. Use `UICmd.ofAsyncPerform` and `UICmd.ofAsyncEither`,
  not `Cmd.OfAsync.*`. `FetchQueuedNotes` and `FetchQueuedProfiles` in App.fs still use
  `Cmd.OfAsync.perform`, which causes "The calling thread cannot access this object" (known bug).
- `App.Model` is `[<ReferenceEquality>]`, so FuncUI's re-render check is cheap. Don't change it to value equality.
- FuncUI only runs a control's init when the control is created. Use `View.withKey` to force a new
  control, for example for an avatar whose URL changes.
- The feed scrolls to the top when `Feed.Model.ScrollToTopRequests` increases.
- FuncUI matches children by position. A conditional child placed before others shifts them, and
  any whose control type changes is recreated. For the feed, that means its scroll position is lost.
  Put conditional children last, and position them with `Grid.row` (see `Home.view`).
- A `ResourceDictionary` belongs to one control. Sharing one through `Button.resources` throws
  "already has a parent" when the control is recreated. Set per-control resources in `init`.
  For example, override Fluent's `ButtonBackgroundPointerOver` so a colored button keeps its color on hover.
- `Shareable.decodeNsec` and `decodeNpub` can throw on malformed input. Wrap them in try.

## Other docs

- `relay-subscription-system.md`: a spec of a subscription and outbox model (NIP-01/02/10/18/65),
  based on Amethyst. It is long, so read only the section you need.
- `Nostra.Desktop/multi-account-gaps.md`: what multi-account still lacks, in suggested order.
- The working tree often holds the user's uncommitted work. Don't revert or reformat changes you didn't make.
