# Nostra

F# tools for Nostr: a protocol library, a relay, a CLI client, a relay-pool library (Ndk) and an
Avalonia desktop client. Code style is in `CODING_STYLE.md`: functional-first, modules and
records instead of classes, pipelines, Option/Result, companion modules next to their type.

## Projects

| Project | What it is | Depends on |
|---|---|---|
| `Nostra` | Protocol: keys, events, tags, filters, NIP-19 (`Shareable`, naddr included), NIP-13 proof of work (`Event.proofOfWork`), NIP-11 relay information (`RelayInformation`), note content (`Content`, `Markdown`), relay client | none |
| `Nostra.Ndk` | Relay pool, accounts, subscriptions, dedup, event store. One file: `Library.fs` | Nostra |
| `Nostra.Desktop` | Avalonia + FuncUI Elmish client | Nostra, Nostra.Ndk |
| `Nostra.Relay` | sqlite relay | Nostra |
| `Nostra.Client` | CLI client | Nostra |
| `Nostra.Tests` | xUnit + FsUnit; `NdkTests.fs` tests Ndk's pure `Update.update` | Nostra, Nostra.Ndk, Nostra.Relay (not Desktop) |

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
  Nostra.Ndk and Nostra.Desktop. `App.update` can be driven directly with an `NdkClient` made by
  `NdkClient.createWith` in a temp directory, with an offline connector (`fun _ _ -> async { return failwith "offline" }`)
  or `NdkClient.coreConnector`, and `EventStore.createFileStore` there too. Start the model with
  `App.initWith ndk accountsFile`, with the accounts file in a temp directory too: `App.init` reads
  and writes the user's real one.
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
  - The mouse wheel: pass `RawMouseWheelEventArgs` the same way. Pictures to load can be served
    from the script with an `HttpListener` on localhost, made with SkiaSharp (in the bin folder).
  - The Avalonia.Headless package in the NuGet cache is 11.x and does not work with Avalonia 12.
  - Run the script with the libICE/libSM `LD_LIBRARY_PATH` above.
- There is no `python3` in the devshell. Use the Edit tool, sed or `git apply`.
- The pre-commit hook (`Contrib/trailing-spaces.nix`) strips trailing whitespace, refuses empty
  commits and runs `dotnet test` on the staged change.

## Nostra.Ndk (`Nostra.Ndk/Library.fs`)

The file is split into modules, in this order:

- `SeenEvents`: dedup. An event is passed on once, with the subscription id it first came on.
  Every relay that sends it is still recorded: `Library.SeenOn` lists them (events loaded from
  the store or published from here have none until a relay sends them).
- `EventStore`: a JSONL file of events, loaded at startup.
- `ImageCache`, `RelayPool`, `State`, `Outbox`.
- `Msg` and `Effect`: the commands and the side effects.
- `Update.update`: a pure function from `Msg` and `LibraryState` to the new state and a list of `Effect`s.
- `EffectExecutor`: runs the effects.
- `Library`: a `MailboxProcessor` agent exposed as a record of functions (`Subscribe`, `Publish`,
  `AddAccount`, `GetEvents`, `GetUsers`...).

Concepts:
- **Relay reasons**: a relay stays connected while it has a reason. The reasons are
  `Chosen` (the app connected it), `AccountRelay` (it is in an account's NIP-65 list), `Publishing`,
  and `Named` (a subscription made with `SubscribeOn` names it, like a NIP-19 relay hint: it gets
  that subscription only, and closes with it if nothing else needs it).
- **Subscription owner**: `Application`, `Account of AuthorId` or `NamedRelaysOnly` (the relays the
  subscription names, and no others: a relay's notes). An account's subscriptions also
  go to its NIP-65 relays. `RemoveAccount` closes them, and drops relays nothing else needs.
- `State.Users`: the latest profile, contacts and relay list of each author, keyed by pubkey bytes.
- The agent is asynchronous: state read right after a dispatch may not include it yet.
- Callbacks (events, EOSE, all-EOSE, notices, publish answers) go through one queue (`notifier`)
  and arrive in the order the agent produced them: an event a relay sent before its EOSE reaches
  the app before the all-EOSE. Ndk's other effects still run concurrently.

## Nostra.Desktop

Elmish MVU. `App.fs` holds the composed `Model` and `Msg`, `update`, the view and the startup
wiring in `MainWindow`. Folders, in compile order:

- `Domain/`: `Profile`, `Note`, cached variants, view models.
- `Infrastructure/Types.fs`: `Account` (with `Account.parseKey` for nsec, npub or hex public key),
  `FeedEvent`, `AppPage`, `NoteSource` (what a list of notes shows), the relay and stats types, and what others did with a note:
  `Reaction`, `Zap`, `NoteRepost`, collected per note in `NoteInteractions`.
- `Infrastructure/AccountStore.fs`: the accounts file (`~/.local/share/nostra/accounts.json` on
  Linux, next to Ndk's `events.jsonl`): each account's public key and nsec, and the account shown last.
  Names and pictures come from the stored profiles. Written whole through a temporary file created
  with mode 0600; a file that cannot be read is moved aside (`setAside`) rather than overwritten.
- `Infrastructure/DomainStore.fs`: central store of profiles, notes, contacts and bookmarks, changed through `StoreMsg`,
  and of relays' information documents (`relayDocument`, `setRelayDocument`, keyed by
  `RelayInformation.normalizeUrl`: `DocumentLoading`, `DocumentLoaded` with its JSON, `DocumentFailed`),
  and their logs (`relayLog`, `logRelay`: the latest `RelayLog.size` entries of each relay).
- `Infrastructure/NdkClient.fs`: the app's wrapper around Ndk. `Handlers` receives the callbacks.
  `Owners` maps each subscription id to its account. `watch` polls a relay snapshot every second.
  Ndk takes its all-EOSE and CLOSED callbacks when it is created (`createWith`), so they go through
  references (`AllEoseHandler`, `SubscriptionClosedHandler`) that `attach` sets.
  `seenOn` gives the relays a note came from. `subscribeOn` also sends a subscription to the
  relays it names (up to 8), which Ndk connects for it, and `subscribeOnly` sends it to them alone.
- `Infrastructure/NostrService.fs`: filters and subscriptions (`fetchAccountMetadata`,
  `subscribeMetadataOnly`, `subscribeEventsOnly`, `subscribeThread`, `subscribeSeenOn`,
  `subscribeAuthorPage`, `subscribeNoteList`, `subscribeLookup`, `fetchProfiles`, `fetchEvents`; `noteFilter`, `hasHashtag`, and for
  an naddr `addressFilter` and `isAt`),
  `classifyEvent`, NIP-10 `extractReplyTo`/`extractRoot`, reactions, reposts and zap receipts
  (`zapOf`, `bolt11Sats`), signing `Publication`s, NIP-05, relay information documents
  (`fetchRelayDocument`, NIP-11; some relays refuse a request without a User-Agent), URL previews and full-size pictures
  for the image viewer (`downloadPicture`).
  - A link to a post on X (`tweetId`) is read with X's oEmbed API (publish.x.com/oembed): x.com's
    pages have their meta tags only for the crawlers X knows. Its picture is X's media preview
    (jf.x.com/images/media-preview/<id>), asked for only when the post has a pic.x.com link. The
    embed has no profile picture: the card shows the author's initial.
- `Views/`: one module per screen. `Navigation` is the sidebar and owns the account list and `CurrentAccount`.
  `Home` contains `Feed`, the compose box, the thread (`Thread.fs`), an author's page (`Author.fs`) and
  lists of notes (`NoteList.fs`: an author's, or a hashtag's), a relay's page (`RelayPage.fs`) and the image viewer (`ImageViewer.fs`).
  - `Common.fs` has the shared pieces: `copyButton` (copies to the clipboard, then shows a check
    mark for 1.5 s), `copyableBox` (a read-only text box that can be masked, with a copy button
    beside its first line), `copyableField` (a label over a `copyableBox`), `qrCode` (QRCoder's PNG,
    made when the image is created), and for pages of details `infoCard` (a card with a title,
    actions and a description), `sideBySide` and `withQrCode` (a QR code beside fields).
    `opensOnClick` makes a control act on a left click and marks the press handled: every
    profile picture opens its author's page with it (`Feed.ViewAuthor`), except the account switcher's.
    `ageText` is a TextBlock's text saying how old a note is (`age`: now, 1m, 17h, 2d, 3w, 9mo, 1y),
    used in place of `TextBlock.text`: one timer brings every age on screen up to date. `fullDate`
    is the local date and time shown on hover.
    `relayIcon` draws a relay's NIP-11 icon (the first letter of its name on a color of its own while
    it loads or when it has none), and `relayRow` a relay as its icon, name and address, which opens
    its page on a click, with extra controls on its right. Every list of relays uses it.
  - A note card's header has its author, its age, and its proof of work (`FeedEvent.ProofOfWork`,
    a pickaxe and the bits) when it has a "nonce" tag. Reply, Repost and Quote are icons, drawn as paths.
  - Settings > Account shows the current account's npub, nprofile (with up to 3 relays of its
    relay list) and nsec, each in bech32 and hex with a QR code. The hex of the nprofile is its TLV
    data. The nsec is masked until "Show" (`ShowSecretKey`, reset on tab or account change); a
    read-only account gets a box to enter its nsec instead.
  - A note's content is read by `Markdown.parse` (headings, quotes, code, rules, nested list items,
    bold, italic, code, links and HTML entities), and the text in it by `Content.parseContent`
    (mentions, hashtags, links, images, quoted notes). Plain text reads the same. `Feed` caches both
    per note (`contentBlocks`, `contentParts`).
  - Quoted notes are drawn as cards inside the note, two levels deep (`maxQuoteDepth`). The level
    below is a short card with the author and first lines, and so is a quote that has not arrived.
    `Feed.Model.QuotedNotes` maps each quoted note to its depth: a quoted note asks for its own
    quotes one level deeper. Highlights (kind 9802) can be quoted too (`isQuotable`).
  - The compose box is hidden until the round accent-colored "+" button in the feed's bottom-left
    corner opens it (`ComposerOpen`). It then sits at the top of the feed.
  - It opens by itself for a reply, a quote or a failed publish (`RestoreDraft`), and closes on send
    or cancel. What is sent is trimmed.
  - Quote (`Feed.StartQuote`) adds the note's nevent (`Feed.quoteReference`, with its author, kind
    and 2 relays) under the text, after an empty line where the caret starts. Publishing turns each
    note the text quotes into a "q" tag and a "p" tag for its author (`Content.referenceTags`).
  - Under the text, a short card (`Feed.shortQuoteCard`) for each note the text quotes, pasted ones
    too, with an × that takes it out of the text (`RemoveQuote`). Those not loaded are asked for
    (`Feed.QuotesWanted`), as quoted notes: they stay out of the feed.
  - `ComposerHeight` is the height of its text: the box grows around it with the reply banner and
    the quote cards. The bar along its bottom edge resizes the text. During the drag the text's `Height` is set
    directly; on release, `ResizeComposer` stores the height in the model (`ComposerHeight`).

**Threads.** A click on a note's card (or "View Thread" in its menu) shows it alone, in place of
the feed: its counts, then tabs for its replies (a tree, each reply's replies indented under it),
zaps, reposts, reactions and the relays it came from.
- `Feed.OpenThread` makes Home put a `ThreadPage` on top, or, when a thread is on top already, show
  the note in it. The feed stays, hidden, so its scroll position is kept. Back goes to the previous
  note (`Thread.Model.History`), then closes the page.
- App's `ThreadShown` replaces `ThreadSubscription` (`subscribeThread`, ids prefixed "thread-"), and
  first sends what Ndk stored of the thread: Ndk does not pass on stored events when relays resend them.
- Notes from a thread subscription go to `Feed.ThreadNotesReceived`: cached and counted, not shown
  in the feed. Reposts, reactions and zaps from any subscription go to `Feed.Interactions`.
- Comments (NIP-22, `Kind.Comment`, 1111) show as replies: some clients (Ditto) answer notes with
  them. "e" names the parent (`extractReplyTo`), "E" the root (`extractRoot`); relays tell `#E`
  from `#e`, so `subscribeThread` also asks for the comments whose "E" is the thread's root, and
  `threadReferences` reads both tags for what Ndk stored. A comment that answers no event is
  dropped (`classifyEvent`). Comment cards have no Reply, Repost or Quote (`Feed.acceptsActions`):
  a reply to a comment must be a comment, which the app cannot publish yet.
- The thread reuses the feed's cards: `Feed.feedRow` and `Feed.noteCard` (its `bar` replaces the
  buttons). Counts are read-only: there is no zapping or reacting yet.

**Pages over the feed.** Nothing floats over the feed: what a note's menu opens is a page in its
place. `Home.Model.Pages` is a stack, the page on top first: `ThreadPage`, `AuthorPage`,
`NotesPage` (an author's notes or a hashtag's), `ImagePage` (a picture of a note), `RelayPage` (a relay's page) and `InfoPage` (a note's info;
the note is `Feed.EventInfo`, so there is one at most). Each covers the ones opened before it,
which stay hidden where they were, and Back takes it away. A thread can open over an author's notes and an author's page over that thread.
- App keeps one subscription for the topmost thread (`Home.thread`) and one for the topmost author
  page (`Home.author`). Home works out what changed after each update (`watchChanges`) and sends
  `WatchThread`/`UnwatchThread`, `WatchAuthor`/`UnwatchAuthor` and `LoadNotes`/`UnwatchNotes`.
  The pages themselves only say `Close`.
- `ThreadMsg`, `AuthorMsg`, `NotesMsg`, `ImageMsg` and `RelayMsg` go to the topmost page of their kind (`changeTopmost`).
- Hidden pages are drawn too, after the feed and in the order they were opened: FuncUI matches
  children by position, so this keeps their controls, and their scroll positions, when one closes.

**Event Info.** "Info" in a note's menu sets `Feed.Model.EventInfo`, and Home shows
`Feed.eventInfoView`. It draws the note with `Feed.noteCard` (kind and date in
place of its buttons), then cards in the style of Settings > Account (`Common.infoCard`): its ids with the
nevent's QR code, its author, the relays it was seen on and the raw event. Every value can be copied
(`copyableField`, `copyableBox` for each relay). Its relays come from
`NdkClient.seenOn`, like the thread's: App's `EventInfoShown` opens a subscription for the note's id
(`subscribeSeenOn`, ids prefixed "info-", its events dropped) so the relays that have it send it
again, and every relay snapshot adds the new ones through `Feed.EventInfoRelaysSeen`.
`EventInfoClosed` and `leaveAccount` close it.
- A note loaded from the store has no relays: the feed asks only for notes newer than the newest
  stored (`since`), so no relay sends it again unless something asks for it by id.

**Author page** (`Author.fs`). "View Author" in a note's menu, a click on a profile picture
(`Feed.ViewAuthor`) or on a mention in a note (`Feed.ViewMention`, with the relays an nprofile
names: Home sends them as `AuthorRelayHints` before `WatchAuthor`, and App keeps them in
`RelayHints`), then `Feed.OpenAuthor`, makes Home put an `AuthorPage` on top (or show the
author in the one on top, or go back to their page when it is just under the page on top, as under
their notes). It shows the banner, the picture over its lower edge, name, NIP-05, about, whether they
follow the current account, the pictures of the accounts they follow that it follows too (a click
opens that account's page; Back goes back through `History`), their public key, their nprofile
(with up to 3 of the relays they write to, as Settings shows the account's) and their relay list.
- Buttons: "Notes" opens the page of the notes they posted (see below), on the account's own page
  too. "Feed" visits their account (see Multiple accounts): it shows their home feed without adding
  them. It is disabled once the search ends without a follow list (`Author.followsNobody`): that
  feed would be empty. "Subscribe" is the old dialog's: it adds them to `Home.FollowedAuthors`,
  publishing nothing.
- The profile comes from the feed's caches (`Feed.profileOf`). The rest (`Author.Details`) is read
  from Ndk's `tryUser` by `App.authorDetails`: the banner of the latest profile, the relay list and
  the follow list, compared with `currentAccount` and `Home.FollowedAuthors`.
- App's `AuthorShown` opens a subscription for the author's latest profile, follow list and relay
  list (`subscribeAuthorPage`, ids prefixed "author-"). Only its profiles go on to the app: a follow
  list must not be taken for the account's on the account's own page. Every relay snapshot reads the
  details again and sends them when they changed (`Author.Details.same`). `Searching` ends at all-EOSE
  or after 10 s. `AuthorClosed` and `leaveAccount` close it. Missing profiles of shared follows are
  asked for with `Home.RequestProfile`.
- `Nostra.Profile.banner` reads the profile's "banner"; the decoder used to drop it.

**Lists of notes** (`NoteList.fs`). A `NotesPage` lists kind 1 notes, newest first, drawn with the
feed's cards (`Feed.feedRowView`): an author's notes, replies included ("Notes" on their page),
the notes tagged with a hashtag (a click on one in a note: `Feed.ViewHashtag`, then
`Feed.OpenHashtag`), or the notes a relay has, whoever posted them ("Feed" on its page). Its
`NoteSource` says which (`ByAuthor`, `WithHashtag`, `OnRelay`, in `Types.fs`). A click
on a note opens its thread over the page.
- App's `NotesWanted` asks once (`subscribeNoteList`, ids prefixed "notes-", its events only for
  the page) for `NoteList.pageSize` notes from each relay: the relays the app reads, and for an
  author the ones they write to and those a pasted code named. A hashtag is asked for as a "t"
  tag, lowercase and as written: relays do not find a note that only writes it in its text.
  A relay's notes are asked of that relay alone (`NdkClient.subscribeOnly`).
- `NoteList.shown`: the list shows notes only down to the `pageSize`th newest it received until
  the time asked. A relay with more notes than a page can only miss notes older than that, so
  nothing above it is missing; the notes below wait for the next load. "Load older notes" asks
  until the oldest shown (`AskedUntil`). Shown at once, the notes of a quiet relay going back years
  would make the next load skip those of busier ones.
- Ndk does not pass on again what it received for the feed or a thread, so App also sends the
  notes Ndk holds (`storedNotesOf`): when it asks, and again when the relays are done (`NotesLoadEnded`,
  at all-EOSE or after 10 s). The notes go through `Feed.ThreadNotesReceived` too, to be cached.
  A relay's stored notes are those Ndk saw it send (`NdkClient.seenOn`).
- When fewer than a page of notes came until the time asked, the list ends with "No older notes
  were found" (`NoOlder`).
- A hashtag or a mention in a note is an `InlineUIContainer` (`Feed.inlineHashtag`,
  `Feed.inlineMention`), like a Markdown link: a `Run` cannot be clicked.

**Image viewer** (`ImageViewer.fs`). A click on a picture of a note (alone or in a gallery, in any
note card) sends `Feed.ViewImage` with the note's pictures, and Home puts an `ImagePage` on top.
Link preview cards still open the browser.
- App downloads the picture at its full size (`Home.LoadPicture`, `NostrService.downloadPicture`,
  up to 50 MB) and decodes it off the UI thread (`ImageViewer.decode`, at most 8192 pixels on a
  side): the feed's pictures are made smaller to 1024 by `ScaledImageLoader`, too small to read
  text. Pictures loaded stay in the page's model while it is open; ◀ and ▶ go through the note's.
- `ZoomableImage` is a control of its own (a class, as Avalonia needs): the wheel zooms around the
  pointer, a drag moves the picture, a double click fits it or shows it at its own size. It
  starts fitted, never enlarged past its own size, and refits when resized until it is zoomed or
  moved. It draws the zoom level in its bottom right corner.
- The toolbar's −, +, Fit and 1:1 reach the control through `ZoomRequest`, a numbered request
  (like the feed's `ScrollToTopRequests`). The control ignores the request it was created with,
  so a request made for one picture does not apply to the next.

**Relays' pages** (`RelayPage.fs`). A click on a relay, wherever relays are listed (Settings >
Relays, its Info button too, an author's relay list, a thread's Relays tab, a note's Info page),
sends `Feed.ViewRelay`, and Home puts a `RelayPage` on top (Settings' `OpenRelay` first goes to Home).
It shows what the relay's information document (NIP-11) says: its icon, name, description and
badges (paid, login required, restricted writes), with a "Feed" button for the notes it has (see
Lists of notes); its name, owner (their picture and name, which
open their page), contact, software and version; its address, web page and payments page, and how the
app gets on with it when it is one of the app's relays; its NIPs (each opens
its text on GitHub); its limitations, fees and policies; and the document's JSON.
- App asks every relay shown for its document, once (`askRelayDocuments`, which wraps `update` like
  `saveAccounts`): the relays of Settings, and those of Home's pages (`Home.relaysShown`). The answer
  is `RelayDocumentFetched`. Home's `WatchRelay` (`RelayShown`) asks again after a failure, and asks
  for the owner's profile, as does a document that arrives while its page is open.
- `RelayInformation.parse` is lenient: relays send numbers as text, nulls, empty strings and keys
  of their own. A limitation is a `Number`, a `Flag` or `Text`.
- A relay without an icon in its document shows a letter: the site's favicon is not tried.
- At the bottom, "Notices and errors": the latest 20 things the relay told the app or that went
  wrong with it, since the app started (`RelayLogEntry`, in the store's `RelayLogs`): its NOTICEs, the
  subscriptions it ended with a reason (CLOSED; an empty CLOSED answering the app's CLOSE is not
  kept), the notes it refused (OK false, or it could not be reached to take them) and the failed
  connections. The handlers in `App.initializeNostrClient` send `RelayLogged`; a failed connection
  is found in the relay snapshot, when a relay's status turns to `Failed` (`Model.RelayStatuses`
  holds the last snapshot's).

**Search** (`Search.fs`). `Search.parse` reads what is pasted: an npub, nprofile, note, nevent or
naddr (alone, after `nostr:`, or in a link), a hex public key or a NIP-05 address. An nsec is
refused and cleared from the box. Search finds nothing itself: `Find` makes App open the page.
- A profile opens its author page (`Feed.ViewAuthor`), and so does an naddr of kind 0. A NIP-05
  address is resolved first (`Nip05Resolved`).
- A note or an naddr's event opens as a thread (`Feed.ViewThread`), from Ndk's store when it is
  there. Otherwise App's `Lookup` asks once (`subscribeLookup`, ids prefixed "lookup-", its events
  only for the lookup): the relays the app reads, the ones the code names and the author's write
  relays. Found: `LookupEventReceived`. Not found at all-EOSE or after 15 s: `LookupEnded`.
- The relays the code named are kept in App's `RelayHints`, by the hex of the note id or public
  key: `ThreadShown` and `AuthorShown` subscribe on them too.
- Home shows a page Search opened even without an account (`Home.showsPage`).

**Child module pattern.** Each view module has `Model`, `Msg`, `ExternalMsg`, `init` and
`update : Msg -> Model -> Model * ExternalMsg`. App wraps child messages (`HomeMsg`, ...) and reacts
to their `ExternalMsg` in `handleXExternal`. Children never issue commands; App does.

**Event flow.**
1. Ndk calls back on its own thread.
2. `App.initializeNostrClient` turns the event (with its subscription id and owner) into an App
   `Msg` with `classifyEvent`: `NostrEventReceived (owner, note)`, `NostrProfileReceived`,
   `NostrContactsReceived` or `NostrRelayListReceived`. Reposts, reactions, zaps and the notes of a
   thread subscription go straight to the feed's messages.
3. `MainWindow` posts every dispatch to the UI thread with `Dispatcher.UIThread.Post`.

**Account startup ("metadata first").**
0. `App.init` loads the saved accounts into Navigation (`withSavedAccounts`). Without any, Home
   shows a welcome screen instead of the feed, and the switcher starts open.
1. `StartSession` (sent once Ndk is attached) connects the relays, names the other accounts after
   their stored profiles, and calls `showAccount` on the account shown last, which runs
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
- Accounts without a secret key are read-only.
- **Visits.** "View feed" on an author's page shows their feed as if their account were added
  (`Navigation.VisitAccount`): `Navigation.Visit` holds their `Account`, and `CurrentAccount` is
  their key, so the app switches to them as to any account. A visited account is read only, not
  listed in the switcher and not saved: `savedAccounts` saves the account visited from (`ReturnTo`).
  `Navigation.visitBar`, above every page, goes back to it (`EndVisit`); a visit during a visit goes
  back to the same account. Visiting one of the accounts just shows it; adding the visited account
  keeps it shown. Settings refuses its nsec: the key is given by adding the account.
- `App.update` wraps the real update (`updateModel`) with `saveAccounts`: when an update changes
  what is saved (an account added, shown, given or stripped of its key), the file is rewritten.
  Secret keys are saved as nsec without encryption, by the user's choice for now (NIP-49 is the
  likely next step). Open gaps are listed in `Nostra.Desktop/multi-account-gaps.md`.

**Gotchas.**
- Async commands must dispatch on the UI thread. Use `UICmd.ofAsyncPerform` and `UICmd.ofAsyncEither`,
  not `Cmd.OfAsync.*`. A message dispatched from another thread fails to redraw ("The calling thread
  cannot access this object"), and Elmish then drops the model that update returned, so the state
  change is lost.
- `App.Model` is `[<ReferenceEquality>]`, so FuncUI's re-render check is cheap. Don't change it to value equality.
- FuncUI only runs a control's init when the control is created. Use `View.withKey` to force a new
  control, for example for an avatar whose URL changes.
- A FuncUI `Component` keeps the render function it was created with, so values it closes over
  never update. Put the values in its key (see `Common.copyButton`).
- `StatusMessage` is not drawn anywhere yet: errors the user must see need another place.
- The feed scrolls to the top when `Feed.Model.ScrollToTopRequests` increases.
- A feed row is drawn again only when it changes (`Feed.sameRow`): what changes with time alone,
  like a note's age, has to update its control itself (see `Common.ageText`).
- FuncUI matches children by position. A conditional child placed before others shifts them, and
  any whose control type changes is recreated. For the feed, that means its scroll position is lost.
  Put conditional children last, and position them with `Grid.row` (see `Home.view`).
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

## Other docs

- `relay-subscription-system.md`: a spec of a subscription and outbox model (NIP-01/02/10/18/65),
  based on Amethyst. It is long, so read only the section you need.
- `Nostra.Desktop/multi-account-gaps.md`: what multi-account still lacks, in suggested order.
- The working tree often holds the user's uncommitted work. Don't revert or reformat changes you didn't make.
