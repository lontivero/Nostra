# Nostra.Desktop

Elmish MVU. `App/` holds the composed `Model` and `Msg` (`App.fs`), the update, one module per
part of the app (`AppUpdate.update` sends each message to its part), the view (`AppView`) and the
startup wiring (`AppProgram.fs`: the Elmish program with its subscriptions, which checks run too,
and `MainWindow`).

## Files

- `Domain/`: `Profile`, `Note`, cached variants, view models.
- `Infrastructure/`: the types every part shares (`Types.fs`), the files the app keeps, the picture
  cache, Ndk's wrapper (`NdkClient.fs`), filters, subscriptions and publishing (`NostrService.fs`).
  Described in `Infrastructure/CLAUDE.md`.
- `Views/`: one module per screen, and the pieces they share. Described in `Views/CLAUDE.md`.
- `App/`: the app's model, its update by part, its view and its startup. Described in `App/CLAUDE.md`.
- `UICmd.fs`: commands that dispatch on the UI thread, and the host that draws once for a run of
  messages (see Gotchas). `Program.fs`.
- `config.json` (the relays the app uses, the applications events open with) and `spam-rules.cel`
  (the default spam rules), shipped beside the binaries: `AppConfig.fs` and `SpamRulesFile.fs`.
- `docs/`: one doc per feature (below). `multi-account-gaps.md`: what multi-account still lacks,
  in suggested order.
- `Packaging/`: the packages of each system, described in `Packaging/CLAUDE.md`.
- `Checks/`: the harness of `.fsx` checks, its runner and its self-test (see Scripted checks).

## Running

- Run the desktop app: the devshell's `LD_LIBRARY_PATH` lacks libICE and libSM, which Avalonia
  needs. For a one-off run, add them on the command line without editing `flake.nix`:
  `LD_LIBRARY_PATH="$LD_LIBRARY_PATH:$(ls -d /nix/store/*-libICE-*/lib | grep -v -- -dev/ | head -1):$(ls -d /nix/store/*-libSM-*/lib | grep -v -- -dev/ | head -1)" timeout 25 dotnet run --no-build --project Nostra.Desktop`
  Videos need libvlc, which the devshell has. A shell started before it was added lacks it: add
  the lib folder of `nix build --inputs-from . nixpkgs#libvlc --no-link --print-out-paths` too.
- Checks with `.fsx` scripts (the app against Nostra.Relay run in the script, with a window or
  without, input, renders to PNG): `Checks/run.sh <script>`, described in `docs/scripted-checks.md`.

## Features

One doc each in `docs/`: read the doc of the feature a change touches. A "(see X)" in these notes
names the doc of X.

- `accounts.md`: startup ("metadata first"), every account's session at once, what a column or a
  card acts as, the account the compose box writes as, new keys generated, accounts removed.
- `key-passwords.md`: secret keys saved with a password (NIP-49): locked accounts, the prompt
  that unlocks them, Settings > Account's Secret key card, the account form's passwords.
- `columns.md`: Home's columns: their pages and Back, opening here or right of a column,
  placements, maximize, dragging, the strip, the subscriptions each column keeps.
- `note-cards.md`: a note card's header, reposts, content (Markdown, NIP-19 links), Lightning
  invoices and offers, custom emoji, quoted notes and naddr quotes.
- `articles.md`: NIP-23 articles in cards and threads, editing the account's own, and the Articles page.
- `compose.md`: the compose box: preview, proof of work, uploads, mentions, quotes, an article's edit, its height.
- `threads.md`: a note shown alone: replies, comments (NIP-22), zaps, reposts, reactions, relays.
- `reactions.md`: the react button and its picker, publishing and deleting reactions, custom emoji.
- `zaps.md`: zapping notes and profiles, publicly or privately, the amounts (App settings > Zaps),
  the invoice, paid or expired.
- `counts.md`: replies, reposts, reactions and zaps beside a card's buttons, asked for the notes
  on screen (`WatchedNotes`).
- `event-info.md`: Event Info: an event's ids, proof of work, client, relays and JSON.
- `author-page.md`: an author's page and its buttons (Notes, Articles, Feed, Message, Follow).
- `list-pages.md`: the page of a list an author published (follows, relays, media servers).
- `note-lists.md`: lists of notes: an author's, a hashtag's, a relay's; loading older ones.
- `image-viewer.md`, `video-player.md`: what shows over the columns.
- `pictures.md`: the choice for each kind of picture, and where pictures are cached.
- `settings.md`: Settings' tabs and scopes, Settings > Account, proof of work, the client tag.
- `spam-rules-editor.md`: App settings > Spam.
- `open-with.md`: opening events in other apps (App settings > Content).
- `media-servers.md`: the account's Blossom servers, and uploads from the compose box.
- `follows.md`: the follow list, and how Settings' published lists work (`PublishedList`).
- `tag-feeds.md`: tag feeds (NIP-51 interest sets): Settings > Feeds, the sidebar's right click
  that chooses what an account's Home shows, their notes.
- `profile.md`: editing the account's profile.
- `mute-bookmarks.md`: NIP-51 lists with private items, what a mute list hides, the Bookmarks page.
- `relays.md`: the account's relay lists (NIP-65, message relays, search relays), the shared relays.
- `relay-pages.md`: a relay's page: its NIP-11 document, its subscriptions, its notices.
- `relay-traffic.md`: the relay traffic panel.
- `search.md`: Search: codes, NIP-05 addresses, words (NIP-50).
- `notifications.md`: what others did that concerns an account.
- `messages.md`: private messages (NIP-17): rooms, reading, sending.
- `scripted-checks.md`: checks with `.fsx` scripts: the harness in `Checks/`, what it covers and
  what it does not.

## Child module pattern

Each view module has `Model`, `Msg`, `ExternalMsg`, `init` and
`update : Msg -> Model -> Model * ExternalMsg` (`Messages.update` gives a list of them). App wraps child messages (`HomeMsg`, ...) and reacts
to their `ExternalMsg` in `handleXExternal`, in its part of App (`App/AppHome.fs`...). Children
never issue commands; App does. Their updates are pure, and tested in `Nostra.Desktop.Tests` (see
its CLAUDE.md).

## Event flow

1. Ndk calls back on its own thread.
2. `AppEvents.initializeNostrClient` turns the event (with its subscription id and owner) into an App
   `Msg` with `classifyEvent`: `NostrEventReceived (owner, note)`, `NostrProfileReceived`,
   `NostrContactsReceived` and `NostrRelayListReceived` (each with `NostrListReceived`, the whole
   event, for Settings > Follows and Relays; so does an account's own profile, for its editor). Reposts, reactions, deletions, zaps and the notes of a
   thread subscription go straight to the feed's messages. Before that, an event that tells the
   account something also becomes `NotificationReceived` (see Notifications), a gift wrap for an
   account `GiftWrapReceived` and a list of message relays `MessageRelaysReceived` (see Private
   messages). A profile, follow list
   or relay list older than the one Ndk keeps for its author is dropped (`NdkClient.isNewestOf`):
   Ndk passes it on all the same, as a new event.
3. `AppProgram.subscriptions` posts every dispatch to the UI thread with `Dispatcher.UIThread.Post`.

## Gotchas

- Async commands must dispatch on the UI thread. Use `UICmd.ofAsyncPerform` and `UICmd.ofAsyncEither`,
  not `Cmd.OfAsync.*`. A message dispatched from another thread fails to redraw ("The calling thread
  cannot access this object"), and Elmish then drops the model that update returned, so the state
  change is lost.
- `App.Model` is `[<ReferenceEquality>]`, so FuncUI's re-render check is cheap. Don't change it to value equality.
- The view is drawn once for a run of messages (`UICmd.withBatchedHost`, in place of FuncUI's
  `Program.withHost`): Elmish hands every model to the view, and startup's hundreds of messages
  drew it hundreds of times. The first model is drawn at once, later ones by a job posted at
  `Background` priority, after the messages waiting on the UI thread (`Default`) and input. Work
  posted at a higher priority right after a message runs before the view shows it: a control the
  message creates does not exist yet.
- FuncUI keeps a control's event handler from the render that created it: a later render with
  another handler does not replace it. A handler whose meaning changes (a Follow that becomes
  Unfollow, a row's ✕ when the rows shift) needs `SubPatchOptions.OnChangeOf` with what it acts on.
- FuncUI only runs a control's init when the control is created. Use `View.withKey` to force a new
  control, for example for an avatar whose URL changes.
- A FuncUI `Component` keeps the render function it was created with, so values it closes over
  never update. Put the values in its key (see `Common.copyButton`).
- `StatusMessage` is not drawn anywhere yet: errors the user must see need another place.
- The feed scrolls to the top when `Feed.Model.ScrollToTopRequests` increases.
- A feed row is drawn again only when it changes (`FeedRows.sameRow`): what changes with time alone,
  like a note's age, has to update its control itself (see `Common.ageText`).
- `VirtualList` (the feed, threads, lists of notes, and Home's columns themselves: `VirtualList.strip`,
  across) keeps one item per row key, holding the row in
  a FuncUI `State`. A changed row is set on its item, and the item's `Component` draws it again
  over its controls. Replacing the item in the collection made the panel build new controls, and
  their pictures blinked while they loaded again (a thread's note did, each time a relay sent it).
  Moving it (`ObservableCollection.Move`) does too: the strip never moves an item (see Columns).
  `VirtualList.stack` (a column's pages, see Columns) lays its items on each other in a `Panel`,
  the last shown, and does not draw a hidden one again while it stays hidden (`Layer.View` is
  called only for the one shown and the one just hidden).
- FuncUI matches children by position. A conditional child placed before others shifts them, and
  any whose control type changes is recreated. For the feed, that means its scroll position is lost.
  Put conditional children last, and position them with `Grid.row` (see `HomeView.view`).
- A `ResourceDictionary` belongs to one control. Sharing one through `Button.resources` throws
  "already has a parent" when the control is recreated. Set per-control resources in `init`.
  For example, override Fluent's `ButtonBackgroundPointerOver` so a colored button keeps its color on hover.
- FuncUI's `onPointerPressed`/`onPointerReleased` also fire on the tunnel phase, before the control
  under the pointer sees the event. A handler that marks events handled must check
  `e.Route = RoutingStrategies.Bubble`, or the buttons inside its control stop working (see the note
  card's click). Links and pictures inside a card mark their presses handled, so the card ignores them.
- FuncUI's `TextBlock.lineSpacing` sets `LetterSpacing`. Feed has a `lineSpacing` attribute that
  sets the real property.
- A `TextBlock` with a `LineHeight` draws its `InlineUIContainer`s above the line, whatever their
  `BaselineAlignment`. Note text uses `LineSpacing` instead, and pulls inline links and code up by
  twice the spacing (`inLine`), so their lines are as tall as the others.
- `Shareable.decode` (and `decodeNpub`, `decodeNsec`...) returns None for malformed text: it
  used to throw.
- In a list expression, one explicit yield (`yield`, or `for x in xs -> ...`) turns off the
  implicit yields of the other lines, which are then dropped with warning FS3221 only. Write
  `for x in xs do ...` beside other elements.
- A control given the same property twice (`Attrs.caption @ [ TextBlock.foreground Colors.error ]`:
  `caption` and `tinyText` have a foreground) gets the last when it is created, but a later render's
  patch kept the first: a red error turned grey. Give such a line its font size, not the style.
