# Nostra

F# tools for Nostr: a protocol library, a relay, a CLI client, a relay-pool library (Ndk) and an
Avalonia desktop client. Code style is in `CODING_STYLE.md`: functional-first, modules and
records instead of classes, pipelines, Option/Result, companion modules next to their type.

## Projects

| Project | What it is | Depends on |
|---|---|---|
| `Nostra` | Protocol: keys, events, tags, filters (NIP-50 search: `Filter.search`; the versions of what an naddr names: `Filter.address`; `Filter.matches` whether an event matches a filter, as NIP-01 says relays judge it), NIP-19 (`Shareable`, naddr included; `Shareable.codeFor` and `codeOf`, the code other apps know an event by: a profile's npub, a replaceable or addressable event's naddr, else its nevent), NIP-13 proof of work (`Event.proofOfWork`, mined with `Event.withProofOfWork`), NIP-11 relay information (`RelayInformation`; `fetch` asks a relay for its document, with the Accept and User-Agent relays want), NIP-02 follow lists (`FollowList`: who a list follows, and following or unfollowing an author while keeping its other tags), NIP-65 relay lists (`RelayList`: its relays and their use, changing one while keeping the other tags, and `parseUrl` for what a user types), lists of "relay" tags (`RelayTags`, NIP-51: the relays someone receives private messages on, kind 10050, or searches on, kind 10007 `Kind.SearchRelays`), profiles (`Profile`; `Profile.Fields` reads and changes the text fields of a kind 0's content, keeping its other fields as written, and the deprecated `displayName` and `username` with theirs), NIP-51 lists with private items (`Lists.fs`: `PrivateItems` encrypts a list's private tags for its author with NIP-44 and reads them, NIP-04 too; `MuteList`, kind 10000 `Kind.MuteList`, its authors, hashtags, words and threads; `BookmarkList`, kind 10003 `Kind.Bookmarks`, its notes and articles: `BookmarkList.Item`, a note by its id ("e"), an article by its address ("a"), every version), NIP-25 reactions (`Event.createReaction`, with an "a" tag for an event with an address; `Reaction.create` adds a custom emoji's picture; read with `Reaction.reactedEvent`, the last "e", `reactedAuthor`, the last "p", `reactedAddress` and `emojiPicture`), NIP-18 reposts (`Event.createRepost`; generic reposts, `Kind.GenericRepost`, kind 16: of an event other than a text note, such as an article; read with `Repost`: `isKind` 6 or 16, `sharedEvent`, `heldEvent` the event its content holds when it is the one named and its signature holds, `sharedAuthor`, `sharedKind`, `sharedAddress`, the "a" of either kind), NIP-57 zap receipts (`Zap.ofReceipt`: who paid, how much, from the invoice's prefix (`Bolt11.amountMillisats`) or else the amount the request asked, the comment and the event zapped, by its id and its address, `Address`: the receipt's "a" or its request's), NIP-05 addresses (`Nip05`: `parse` what is typed, `lookup` the key a domain gives a name, following no redirection, as NIP-05 says) and NIP-09 deletion requests (`Event.createDeletionRequest`), NIP-22 comments (`Event.createComment`: "A"/"E", "K", "P" name the root, "a" and "e", "k", "p" the parent; a comment on a comment keeps its root), threads (`ThreadTags`, NIP-10 and NIP-22: a note's or comment's `parent`, `root` and `references`, and `rootTag` the root tag a reply copies, which `Event.createReplyEvent` writes), events' addresses (`Event.addressOf`, `Event.address`: "kind:pubkey:d", NIP-01, read with `Event.parseAddress`; `Event.hasAddress` whether an event is a version of one), kinds by their number (`Kind.isReplaceable`, `isAddressable`, `isEphemeral`) and which version of a replaceable or addressable event replaces another (`Event.replaces`: the later, or of one second the lower id, as relays keep them; `Event.newestVersion` of several; `Event.replacementTime` dates a new version in whole seconds, after the one it replaces), NIP-30 custom emoji (`CustomEmoji`: `ofTags` the pictures of an event's "emoji" tags by shortcode, `split` a text where it writes one, `ofReaction`, `tag`), NIP-89 client tags (`ClientTag`: `create` the tag of an app known by its name, `ofTags` what one says, `replace` an event's with another or none), NIP-42 logins (`Event.createAuthentication`, kind 22242, sent with `RelayClient.authenticate` as `CMAuth`; a relay's challenge is `RMAuth`), private messages (see below), note content (`Content`, `Markdown`; `Markdown.withoutHtml`; `Markdown.referenceTags` the tags a note needs for what its Markdown shows), NIP-23 articles (`Article`, kind 30023 `Kind.Article`: `ofTags` its "d" (`Identifier`), title, summary, picture and first publication, `text` its Markdown without HTML, `body` its blocks without the title heading and picture its head shows), relay client (it sends a User-Agent, `Client.userAgent`: nostr.wine refused a websocket without one, with 403), Blossom media servers (`Blossom`, see below), Lightning invoices and offers (`Bolt11`, `Bolt12`, see below) | none |
| `Nostra.Ndk` | Relay pool, accounts, subscriptions, dedup, event store, in `Library.fs`; spam rules written in CEL, in `SpamRules.fs` | Nostra, Cel.* |
| `Nostra.Desktop` | Avalonia + FuncUI Elmish client | Nostra, Nostra.Ndk |
| `Nostra.Relay` | sqlite relay | Nostra |
| `Nostra.Client` | CLI client | Nostra |
| `Nostra.Tests` | xUnit + FsUnit; `NdkTests.fs` tests Ndk's pure `Update.update`, `SpamRulesTests.fs` its CEL rules and the app's default ones | Nostra, Nostra.Ndk, Nostra.Relay (not Desktop) |

F# compiles files in `.fsproj` order. A new file must be listed after everything it uses.

## Commands

- Build: `dotnet build Nostra.Desktop` (or the whole `Nostra.sln`). NostrService.fs has some
  FS3261 nullness warnings that are already there.
- Test: `dotnet test Nostra.Tests`, filter with `--filter "FullyQualifiedName~Ndk"`.
- Run the desktop app: the devshell's `LD_LIBRARY_PATH` lacks libICE and libSM, which Avalonia
  needs. For a one-off run, add them on the command line without editing `flake.nix`:
  `LD_LIBRARY_PATH="$LD_LIBRARY_PATH:$(ls -d /nix/store/*-libICE-*/lib | grep -v -- -dev/ | head -1):$(ls -d /nix/store/*-libSM-*/lib | grep -v -- -dev/ | head -1)" timeout 25 dotnet run --no-build --project Nostra.Desktop`
  Videos need libvlc, which the devshell has. A shell started before it was added lacks it: add
  the lib folder of `nix build --inputs-from . nixpkgs#libvlc --no-link --print-out-paths` too.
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
  - Run the script with the libICE/libSM `LD_LIBRARY_PATH` above.
  - Videos: add LibVLCSharp to the `#r` lines. `VideoPlayer.view` can be hosted alone, and its
    `VideoPlayerControl` driven with keys (Space, the arrows) and its seek bar's `Value`. Its
    surface draws in a render of the window. A server of videos in a script must answer range
    requests (206 and Content-Range): without them libvlc took no frame.
- There is no `python3` in the devshell. Use the Edit tool, sed or `git apply`.
- The pre-commit hook (`Contrib/trailing-spaces.nix`) strips trailing whitespace, refuses empty
  commits and runs `dotnet test` on the staged change.

## Blossom (`Nostra/Blossom.fs`)

Blossom servers keep files ("blobs") by their SHA-256 (specs: github.com/hzrd149/blossom, the BUDs).
- A user's servers are a replaceable event, kind 10063 (`Kind.BlossomServerList`, BUD-03): "server"
  tags in order, the most trusted first. `createServerListEvent`, `serversOf` (`servers` of its tags),
  `withServers` (a list's tags with other servers, its other tags kept). `parseServer` reads
  what a user types (a host alone is https); `serverText` drops the trailing slash.
- No account on the server: each request carries an authorization, a kind 24242 event
  (`createAuthorization`, BUD-11) with a "t" verb, an "expiration" and, for an upload, the blob's "x"
  hash. It goes in `Authorization: Nostr <token>`, the event's JSON in base64url without padding
  (`authorizationHeader`), as the spec and its reference client (blossom-client-sdk) send it.
- `upload` is BUD-02's `PUT /upload` (BUD-13's newer `PUT /<sha256>` is not used yet), with a
  `BlobDescriptor` for an answer. `uploadToFirst` tries a list of servers in order until one takes
  the blob. `UploadError`: `Refused` (status and X-Reason), `Unreachable`, `UnexpectedAnswer`.
- The HTTP exchange runs in a `task`: through `Async.AwaitTask` a refused connection arrives as an
  `AggregateException` and a timeout cancels the computation instead of being caught.
- `imetaTag`: the NIP-92 tag a note gives a file it links to ("url", "m", "x", "size", then the
  server's BUD-08 "nip94" fields such as "dim" and "blurhash").
- Tests: `BlossomTests.fs`, against fake servers on localhost (`HttpListener`).

## Lightning invoices and offers (`Nostra/Bolt11.fs`, `Nostra/Bolt12.fs`)

BOLT11 (github.com/lightning/bolts, 11-payment-encoding.md): a bech32 string, its prefix "ln", the
network ("bc", "tb", "tbs", "bcrt") and the amount with its multiplier ("lnbc21210n": 21,210
nano-bitcoin, 2,121 sats), then its date, tagged fields and the payee's signature.
- `Bolt11.parse` reads one, with "lightning:" before it or not, in either case (not mixed), into an
  `Invoice`: amount in millisats (None: the payer chooses), date, `ExpiresAt` ("x", an hour by
  default), description ("d"; None when empty or only its hash, "h"), payment hash and payee.
  It refuses what a wallet must: a wrong checksum, amount ("p" not whole millisats) or signature
  (checked against "n", low-S, or recovered), not exactly one "p" and one "s", not one "d" or
  "h", fixed-length fields of another length, a description that is not UTF-8. Feature bits
  ("9") are left to the wallet: a list of known features would refuse newer wallets' invoices.
- The prefix's "1" is not the separator: bech32's is the last "1" (`Bech32.decode` takes the first,
  right for NIP-19 only).
- `Bolt11.uri` is what a QR code holds: "LIGHTNING:" and the invoice in uppercase (the alphanumeric
  mode, fewer modules).
- Tests: `Bolt11Tests.fs`, with the spec's vectors (`TestData/bolt11-invoice-test.json`).

BOLT12 offers (`Nostra/Bolt12.fs`, 12-offer-encoding.md): a code to pay any number of times; the
wallet asks the issuer for an invoice of its own each time. "lno1" and a TLV stream in bech32's
letters, without a checksum, which "+" and the spaces after it may split. Invoices and invoice
requests ("lni", "lnr") travel between wallets, not in notes: they are not read.
- `Bolt12.parse` reads an `Offer`: `Amount` (`Millisats`, or `InCurrency` in the currency's smallest
  unit, which the issuer converts), description, issuer, `ExpiresAt` (None: it does not expire),
  `QuantityMax`, network (from its chains; None for one the app does not know). It refuses what a
  wallet must not answer: fields out of order or outside 1-79 and 1000000000-1999999999, unknown
  even fields, fields cut short, text that is not UTF-8, keys that are no points (the issuer's,
  the blinded paths'), an amount of zero or without a description, a currency without an amount,
  no issuer key and no path, empty chains, bech32 padding over 4 bits. Feature bits are left to
  the wallet, as for BOLT11.
- `Bolt12.qrText`: the offer in uppercase, as the spec advises for QR codes, without "lightning:".
- Tests: `Bolt12Tests.fs`, with the spec's vectors (`TestData/bolt12-offers-test.json`,
  `bolt12-format-string-test.json`).

## Private messages (`EncryptedPayload.fs`, `GiftWrap.fs`, `PrivateMessage.fs`)

NIP-17 messages, sealed as NIP-59 says, encrypted as NIP-44 says. Specs: github.com/nostr-protocol/nips.
- `EncryptedPayload` is NIP-44 v2: `conversationKeyOf secret other`, `encryptFor secret recipient
  text` (a random nonce), `decryptFrom secret sender payload`. Texts of 1 to 65535 bytes. `unpad`
  read the length with byte arithmetic, and every text of 256 bytes or more failed: the spec's
  long-message vectors (`encrypt_decrypt_long_msg`) and its invalid payloads are tested now.
- `Rumor` (in `GiftWrap.fs`): an event that is never signed, with its NIP-01 id (`Rumor.create`
  dates it in whole seconds; `Rumor.decoder` computes the id again and ignores a "sig").
- `GiftWrap.create secret recipient now rumor`: the seal (kind 13, no tags, signed by the author,
  the rumor encrypted for the recipient) in a gift wrap (kind 1059, `["p", recipient]`, signed by a
  key made for it alone), both dated up to 2 days back at random (`maxDateShift`). `unwrap` opens
  one and refuses a seal whose signature fails or whose author is not the rumor's: anyone can seal
  a rumor that names someone else.
- `PrivateMessage.create sender receivers createdAt replyTo subject content`: the kind 14 rumor
  ("p" for each receiver, "e" for the message it answers, "subject"). A room is its author and its
  receivers (`members`, `roomKey`: their keys sorted, joined by commas). `wrapForMembers` makes a gift
  wrap for each member, the sender included, whose copy keeps it for its other clients.
- `PrivateMessage.Relays`: the kind 10050 list (`Kind.DirectMessageRelays`) of the relays someone
  receives messages on, as "relay" tags. It reads and writes them with `RelayTags`. NIP-17 sends a gift wrap there and nowhere else, and not at
  all to someone without the list. Kind 15 (`Kind.FileMessage`) is known, not read or written.
- Tests: `PrivateMessageTests.fs`, with the specs' examples (`TestData/nip17-*.json`, `nip59-*.json`).

## Nostra.Ndk (`Nostra.Ndk/Library.fs`)

The file is split into modules, in this order:

- `SeenEvents`: dedup. An event is passed on once, with the subscription id it first came on.
  Every relay that sends it is still recorded: `Library.SeenOn` lists them (events loaded from
  the store or published from here have none until a relay sends them).
  Except to a subscription that searches (NIP-50, `Update.searches`): what its relays send is passed
  on to it even when another subscription brought it first (`EventReceivedAgain`: judged again, not
  stored nor recorded again), or a search would miss what the feed shows. The executor asks the
  published state (`wantsEventsAgain`), so the agent does not hear of every copy relays send.
- `EventStore`: a JSONL file of events, loaded at startup. Of replaceable events (NIP-01: profiles,
  follow lists, relay lists...) it keeps only each author's newest of each kind (`Event.replaces`): an older
  one is not saved, and loading leaves out the ones replaced, writing the file again without them
  once they take a tenth of it (`rewriteShare`). Signatures are checked once, as events arrive from
  relays (`Nostra.Client`'s `receiveMessage`), and not again when the store is loaded.
- `EventIndex`: the events Ndk holds (`State.Events`), newest first, found by id, author, kind and
  single-letter tag, as a relay finds them for a filter. `query` answers NIP-01 filters
  (`Filter.matches`, each filter's limit applied, newest first; a NIP-50 search is not judged) from
  the fewest candidates: its ids, or the smallest of its authors', kinds' and tags' lists (thousands
  of authors are not looked up when another way holds fewer events). `tryFind` by id, `tryLatest`
  the newest version of a replaceable or addressable event (`Event.newestVersion`). It holds an
  event once. Immutable, so each published state holds its own. The tags of follow lists (kind 3)
  are not indexed: 1,813 of them held 1,085,000 of the 1,195,000 tags of a store of 24,700 events,
  and nothing asks for lists by their "p". A filter by tag that does not leave kind 3 out looks
  through the follow lists too. The index of that store took 290 ms to build and 14 MB.
- `ImageCache` (the picture of each profile a relay sends, unless `SetProfilePictureDownloads false`:
  one file per author, with the URL it came from in a `.url` file beside it. A profile whose
  picture URL differs from the saved one gets its new picture, which replaces the old file. A
  profile picture is never removed. Files saved before URLs were recorded have none and count as
  not current), `RelayPool`, `SpamFilter` (see below), `State`, `Outbox` (`publishTargets`: the
  author's write relays, and the read relays of the authors an event tags, except for a profile or
  a list, a replaceable kind: a follow list names hundreds, and a mute list must not reach the muted).
  `Outbox.readRoutes` is the reading side (see Outbox model): where each part of a subscription's
  filters is, by relay.
- `Msg` and `Effect`: the commands and the side effects.
- `Update.update`: a pure function from `Msg` and `LibraryState` to the new state and a list of `Effect`s.
- `EffectExecutor`: runs the effects.
- `Library`: a `MailboxProcessor` agent exposed as a record of functions (`Subscribe`, `SubscribeOn`,
  `SubscribeWith` (with `State.SubscriptionOptions`: relays it names, `Outbox`, `Stored`), `Publish`,
  `AddAccount`, `GetEvents`, `GetUsers`...). Its reads of the events: `Query` (filters), `TryGetEvent`,
  `TryGetLatest` and `GetEvents` (all, newest first).

Concepts:
- **Relay reasons**: a relay stays connected while it has a reason. The reasons are
  `Chosen` (the app connected it), `AccountRelay` (it is in an account's NIP-65 list), `Publishing`,
  and `Named` (a subscription made with `SubscribeOn` names it, like a NIP-19 relay hint: it gets
  that subscription only, and closes with it if nothing else needs it; the relays the outbox model
  routes a subscription to are `Named` for it too).
- **Outbox model (reading, NIP-65)**: a subscription made with `SubscriptionOptions.Outbox` also goes
  where what it asks for is, each relay with its part of the filters only (`Subscription.Routes`, a
  `Route` per relay key: its URI, the values it covers and its filters; `State.filtersOn`, what a
  relay gets): an author's events where they write ("authors"), what names an event where its author
  reads and where it was seen ("e", "E", "q": `SubscribeWith` looks the relays up in `SeenEvents`),
  what names an address where its author reads ("a", "A"), what tags a user where they read ("p").
  - `readRoutes` takes up to `relaysPerUser` (4) relays of each user, then chooses relays greedily
    (the most values not yet covered first) up to `maxRoutedRelays` (20).
  - Ndk asks the application's relays for the relay lists it lacks (`Update.relayListsSubscription`,
    "ndk-relay-lists", each author once per run: `State.RelayListsAsked`), closed once all answered.
  - A relay list that is kept, or an event a subscription names by id, routes it again (`reroute`):
    a relay whose part changed gets the new part, and a relay dropped gets a CLOSE and is
    disconnected when nothing else needs it. `RelaySubscription.Filters` is what a relay got.
  - `AuthorId` (an `ECXOnlyPubKey`) and `SubscriptionFilter` compare by reference: routes are
    compared by their values (`Route.Values`), filters by reference.
- **What is stored**: `SubscriptionOptions.Stored = false` keeps what a subscription brings first out
  of the store (`isStored`), except an account's events, those that tag one ("p") and those of the
  authors they follow. Ndk still holds the rest (`State.Events`) while it runs. Desktop's counts use
  it: 74 of the 85 events that named 7 notes on screen were strangers' reactions and replies.
- **Reconnecting**: listening on a relay (`RelayClient.startListening`) lasts as long as the
  connection, and Ndk hears how it ended (`RelayDisconnected`, ignored for a connection Ndk closed
  or that another replaced). The relay turns `Failed` ("connection lost: ..."), the events it had
  not answered are refused, and the subscriptions waiting for its EOSE stop waiting.
  - A failed relay the app chose or an account lists (`keepsTrying`) is tried again after
    `retryDelay`: 1 s, doubled at each failure in a row, up to a minute. One open only for a
    subscription that names it, or to publish, is not, as before.
  - `State.RelayFailures` holds the count, forgotten once a connection lasts `steadyAfter` (30 s)
    or nothing needs the relay. `RetryRelay` carries the count it was scheduled for, so a stale one
    is ignored.
  - A change of network (`NetworkChange.NetworkAddressChanged`, as when a laptop wakes up) tries
    them all at once (`RetryFailedRelays`). A connection that died silently, as over a sleep, is found
    by the socket's pings (`Client.keepAlive`: every 20 s, 10 s to answer): TCP alone takes ~15 min.
  - A fake `RelayClient` in a test must not return from `startListening` while its connection should
    stay open: Ndk takes that for the relay closing it.
- **Subscription owner**: `Application`, `Account of AuthorId` or `NamedRelaysOnly` (the relays the
  subscription names, and no others: a relay's notes). An account's subscriptions also
  go to its NIP-65 relays. `RemoveAccount` closes them, and drops relays nothing else needs.
- **What a relay did with a subscription**: `State.EoseReceived` records the relays that sent its EOSE,
  `State.ClosedByRelay` those that ended it (CLOSED, which counts as EOSE too) with their reason.
  `subscriptionsOn uri state` lists the subscriptions a connected relay gets (`RelaySubscription`:
  its id, the `Subscription`, whether it goes there only as a relay it names, and its progress:
  `Sending`, `Live`, `AwaitingAuthentication` (see Logins) or `Closed reason`). A CLOSED is
  forgotten once the relay no longer gets the
  subscription (`forgetClosed`, after every message: closed, no longer sent there, or the connection
  lost). A subscription made again with the same id forgets both records for it: the relays answer anew.
- `State.Users`: the latest profile, contacts and relay list of each author, keyed by pubkey bytes.
  Each remembers the event it was read from (`ProfileFrom`, `FollowsFrom`, `RelaysFrom`, a `Stamp`),
  and only an event that replaces it (`Event.replaces`: later, or the lower id in the same
  second) changes it: relays send outdated versions, which used to replace newer ones in any order.
  `holdsUserMetadata` says whether an event is the one kept.
  A follow list is kept as the bytes of its keys (`UserMetadata.Follows`, set with `withFollows`),
  and made into `AuthorId`s only when `Contacts` is read: making one checks it is a point of the
  curve, which is slow, and the web of trust counts the bytes. Read `Contacts` only for the few
  lists that need keys (an account's, an author page's), and compare `AuthorId`s by their bytes.
- **Spam filter** (`SpamFilter`): every event a relay sends is judged by `State.SpamFilter`
  (`FilterContext -> Event -> Verdict`, set with `SetSpamFilter`; `acceptAll` until then). `Accept`
  goes on as before; `Hide` keeps it in `State.Hidden` with the reason (the newest
  `hiddenLimit`, one copy per event, read with `Library.GetHidden`), not passed on nor stored;
  `Drop` forgets it. A filtered event is not left marked seen (`ForgetSeen`), so a later
  subscription asking for it by id hears it. Not judged: the accounts' events, events a
  subscription asks for by id or author, and events not from a relay. A filter that throws hides
  the event. `SpamRules` makes a filter of rules written in CEL (see Spam rules); the Desktop app
  sets the ones of its spam-rules.cel (`NdkClient.setSpamRules`).
  - Web of trust: `State.FollowersAmongFollows` counts, for each author, how many of the authors
    the accounts follow follow them, from the follow lists in `Users` (counted again when the
    accounts or their lists change, kept up to date as the others' lists arrive). The app has to
    ask for those lists. Rules read it as `author.followers`.
  - When the filter, the accounts or the counts change, `update` judges the hidden events again
    (`judgeHiddenAgain`): those accepted now are received as if they had just arrived. A profile
    Ndk keeps (rules read it: `author.name`) judges again its author's hidden events alone
    (`profileAuthor`): profiles arrive by hundreds.
  - Events loaded from the store were judged when they arrived, by the filter of that time if
    any, and relays sending them again are ignored. `judgeHeld` (`Library.Accepted`,
    `NdkClient.accepted`) judges them by the filter as it is now: the app does it for what it
    shows of them unasked for by id or author (a thread's stored replies, a hashtag's or a
    relay's stored notes).
- **Logins** (NIP-42): Ndk logs in on a relay only when the relay refuses something for want of
  a login (CLOSED or OK false starting with "auth-required", `State.isAuthRequired`), so a relay
  learns who the app is only when it asks; nostr-tools does the same. It logs in as the account
  the subscription is for (for `Application` and `NamedRelaysOnly`, the first of `Accounts` it
  can sign for), or for an event as its author, else as the first of `Accounts` it can sign for
  (`loginForEvent`: a gift wrap is signed by a key made for it, and inbox relays may want a login
  to take one), with the `Signer` set by `SetSigner` (Ndk has no keys: without a signer, the
  refusal stands as before).
  - `State.Authentication`, by relay key, is the connection's (`RelayAuthentication`): the relay's
    latest challenge (`RMAuth`), and for each account an `AccountAuthentication`: its `AuthStatus`
    (`AwaitingChallenge`, `Authenticating` with the login's id once signed, `Authenticated`,
    `AuthenticationFailed reason`) and what waits for it (`WaitingSubscriptions`,
    `WaitingEvents`, each with what the relay said). `authenticationsOn uri state` lists them.
    Forgotten when the connection ends (`forgetAuthentication`, after every message; also at
    `RelayConnected` and `RelayDisconnected`).
  - Signing is an effect (`SignAuthenticationEffect`): the login is dated, which `update` cannot
    do. The executor dispatches `AuthenticationSigned`, and `update` sends it
    (`AuthenticateOnRelayEffect`), already knowing its id. A login signed for a challenge the
    relay has replaced is signed again.
  - The relay's OK to a login is not passed to the ack listeners. Taken: the subscriptions are
    sent again (on that connection only) and the events published again. Refused, or no answer
    in `authTimeout` (10 s, which also bounds the wait for a challenge, `AuthenticationTimedOut`
    carrying the status it waited in): the subscriptions are closed with what the relay first
    said (that counts as EOSE) and the events refused to the listeners. Until then, a waiting
    subscription has not answered (no EOSE, no `SubscriptionClosed`) and a waiting event's
    refusal is not heard; such an event keeps its relay open (`Publishing`).
  - An account is tried once per connection. Once logged in, what the relay refuses again for
    want of a login is sent again once (`ResentSubscriptions`, `ResentEvents`): a relay may
    answer, after it took the login, what it got before it. A second refusal stands.
  - `SetSigner` with a signer also tries the subscriptions relays ended for want of a login
    before Ndk could sign for their account (`closedBeforeSigner`). A subscription made again
    with the same id forgets what waited for a login.
  - A fake `RelayClient` in a test has an `authenticate`; `wantingLogin` in `NdkTests.fs` is a
    fake relay that wants a login for everything.
- The agent is asynchronous: state read right after a dispatch may not include it yet. The agent
  publishes its state after each message, and the reads (`GetState`, `Query`, `GetEvents`, `GetUsers`,
  `Accepted`...) return that copy at once, without waiting for the messages queued before them:
  the UI thread used to wait behind hundreds of relay events at startup.
- Callbacks (events, EOSE, all-EOSE, notices, publish answers) go through one queue (`notifier`)
  and arrive in the order the agent produced them: an event a relay sent before its EOSE reaches
  the app before the all-EOSE. Ndk's other effects still run concurrently.

## Spam rules (`Nostra.Ndk/SpamRules.fs`)

A spam filter (`SpamFilter.SpamFilter`) made of rules written in CEL, the Common Expression
Language (github.com/google/cel-spec), through the packages Cel.Core, Cel.Parser, Cel.Checker,
Cel.Runtime and Cel.Extensions (1.0.3, github.com/suhdev/csharp-cel). Cel.Core alone is the AST,
types and values: the parser, checker and evaluator are the others. The library has no
`CelExpression` facade at 1.0.3 (its newer DotnetCel.* packages do): `compile` parses, checks and
makes an `Evaluator` itself.
- A text of rules, in order. A rule starts at the start of a line with its decision (`accept`,
  `hide`, `drop`: `Decision`), a reason in quotes (optional: "the rule at line N" without), a
  colon, then its condition: CEL, true or false, on the rest of the line and the indented lines
  after it. `//` comments anywhere (CEL reads them in a condition). The first rule whose
  condition holds decides; none: Accept. A condition that fails (an error value, an exception)
  hides the event: "the rule at line N failed: ...".
- `language variables` (a `Language`): the variables conditions read, each declared with its CEL
  type (`Variable`: dotted name, type, description, `Read` from the `FilterContext` and the
  event), the strings, sets and math extensions, and `size()` as a method of texts, lists and maps
  (`SizeMethods`: the library has only `size(x)`). `variables clock` are Ndk's: `event.id`,
  `pubkey`, `kind`, `created_at` (a timestamp), `content`, `tags`, `mentions` (the "p" keys, once
  each), `hashtags` (lowercase, once each), `pow`; `author.followed`, `author.followers` (the web
  of trust), `author.name`, `author.picture` (the profile Ndk holds, `FilterContext.ProfileOf`, ""
  without one; a profile is judged by its own); `relay`, `subscription.id`, `now`. An app adds its
  own (the Desktop's `subscription.search`, `subscription.relay_feed`).
- `parse language text`: a `RuleSet`, or every `Problem` (line and column of the text, from 1):
  the rules' form, and what CEL's parser and checker say, at the text's place (a rule's first
  line is compiled with spaces in place of its header). An undeclared name is told whole, with
  the closest variable ("there is no event.knd: event.kind?"), as CEL names only its first part.
  A condition of another type than bool (or dyn) is refused.
- `filter rules`: each event's values are read as conditions first ask for them, once
  (`Values`, an `IActivation`). One evaluation took about 3.6 µs.
- Tests: `SpamRulesTests.fs`, with the Desktop's spam-rules.cel (linked into `TestData`) and its
  two variables declared again.

## Nostra.Desktop

Elmish MVU. `App.fs` holds the composed `Model` and `Msg`, `update`, the view and the startup
wiring in `MainWindow`. Folders, in compile order:

- `Domain/`: `Profile`, `Note`, cached variants, view models.
- `Infrastructure/Types.fs`: `TypedKey`, what is typed where a key is wanted, read the same by every
  box (`TypedKey.read`: an npub, an nprofile with its relays, an nsec or a hex key, after "nostr:" or
  not, in lowercase or uppercase, as QR codes hold bech32; text holding an nsec that does not read
  is a secret too). A box that wants someone's public key refuses a secret key with
  `TypedKey.secretRefusal` and clears it (`holdsSecret`, which also hides it as it is typed in the
  account form). `Account` (with `Account.parseKey` for nsec, npub, nprofile or hex public key, through `TypedKey.read`),
  `FeedEvent` (with `Media`, what its "imeta" tags say of the files it links to: `Content.mediaOf`, and `Emoji`, the pictures of its custom emoji: `CustomEmoji.ofTags`, and `Hashtags` and `Root`, its "t" tags and its thread, which a mute list can hide, and `Article`, what an article's tags say, see Articles, and `ReplyToAddress` and `RootAddress`, the addresses a comment's "a" and "A" tags name, and `RepostedAddress`, the address a repost's "a" tag names; `FeedEvent.address` an article's own, `threadAddress` its thread's, `listKey` what a list shows once), `AppPage`, `NoteSource` (what a list of notes shows), the relay and stats types, `AccountList` (what Settings' lists of the account share: their search `Status`, `isNewer`), and what others did with a note:
  `Reaction`, `Zap`, `NoteRepost` (each names its note by its id, `Note`, its "a" address, `Address`,
  or both: some name an article by its address alone, 3 of 4 reactions to one), collected per note in
  `NoteInteractions` (by the id they name, and by the address when they name one: `ofEvent` gives
  what was done with an article in any of its versions; `reactionsBy` an author,
  `emojiOf` a reaction's content, `contentOf` an emoji, see Reactions); and what the account is
  told of: `Notification` (its `NotificationAction`), and when it last looked (`NotificationsSeen`);
  a private message of the account's (`ChatMessage`, `ChatMessage.ofRumor`) and what it read of
  them (`MessagesRead`); and what the account's mute list hides (`Mutes`: `hides` an event, `hidesNotification`, see Mute list and bookmarks).
- `Infrastructure/AccountStore.fs`: the accounts file (`~/.local/share/nostra/accounts.json` on
  Linux, next to Ndk's `events.jsonl`): each account's public key and nsec, and the account the
  compose box wrote as last (`Current`, Home's `ComposeAs`).
  Names and pictures come from the stored profiles. Written whole through a temporary file created
  with mode 0600; a file that cannot be read is moved aside (`setAside`) rather than overwritten.
- `Infrastructure/SettingsStore.fs`: the settings file, `settings.json` next to the accounts file
  (`pathNextTo`): App settings > Content's choice for each kind of picture, and each account's proof
  of work ("proofOfWork": bits by the hex of its public key, left out at 0) and whether its events
  name the app ("clientTag": false by the hex of its public key, left out when they do). Written
  when a choice changes; a setting it lacks, or a value the app does not know, keeps its default.
- `Infrastructure/AppConfig.fs`: the relays the app uses, which the code never names:
  "sharedRelays" (App settings > Relays' shared relays) and "searchRelays" (what Search looks on while
  the account lists no search relays), and "applications" (what events open with, see Open with).
  The app ships with `Nostra.Desktop/config.json`, copied
  beside its binaries (`shippedPath`, the folder of the assembly: a script's too). The first run
  writes its text to `config.json` next to the accounts file (`pathNextTo`), the copy the app
  reads and the user may change (`load`). A list the copy lacks, or a copy that cannot be read (left
  as it is), is the shipped file's; an address that is not a relay's is left out. App keeps it in
  `Model.Config`. The app writes the applications only (`saveApplications`: the rest of the file
  stays as written, and a file that is not JSON is not replaced). A relay the app uses goes in
  config.json, not in the code (the placeholders of the boxes, `*.example.com`, are no relays).
- `Infrastructure/NotificationsStore.fs`: `notifications.json`, next to the accounts file: when each
  saved account last looked at its notifications (see Notifications). An entry it cannot read is left
  out: that account's notifications count as never seen.
- `Infrastructure/MessagesStore.fs`: `messages.json`, next to the accounts file: what each saved
  account read of its private messages (`MessagesRead`: since when, and each room's time). No
  message is saved there: they are in their gift wraps, in Ndk's store.
- `Infrastructure/PictureCache.fs`: `PictureCache`, the pictures kept on disk, a folder for each
  kind under `~/.local/share/nostra/pictures`, each file named after the SHA-256 of its URL; and
  `PictureSource`, what a picture control is given to load: its URL, or `cachedIn folder url` for
  one kept on disk, or `videoFrame choice url` for a frame of a video (see Video player).
  `ScaledImageLoader` (one for every picture) reads that folder first, and
  writes what it downloads there. A picture asked for again while it loads waits for that load
  (`Shared`): the library's memory cache did not, as the controls ask from the thread pool all at
  once. A file is removed some days after it was downloaded
  (`keptFor`: note pictures, video frames and custom emoji 15 days, the others 7; reading it does not keep it longer) by
  `removeExpired`, which App's `RemoveExpiredPictures` runs at `StartSession` and every hour after.
- `Infrastructure/PictureDecoding.fs`: every picture of a note, a profile or the image viewer is
  decoded by `PictureDecoding.decode` (`Fit`: `Whole`, `Within` a side, `ToWidth`), turned as its
  EXIF orientation says. A phone stores a photo as its sensor took it, and says how to turn it
  (and mirror it, for a selfie): Avalonia decodes with Skia's bitmap decoder (`SKBitmap.Decode`),
  which draws the pixels as stored, and photos from phones showed sideways. A picture with an
  orientation is decoded by Skia's image decoder (`SKImage.FromEncodedData`), which turns it, and
  copied into a `Bitmap`; the others as before. `ScaledImageLoader` downloads and decodes
  pictures itself (`LoadDownloaded`): the library's `LoadAsync` decodes as Avalonia does. The
  "dim" of a note's "imeta" is the size as stored (Primal Android wrote 3264x1836 for a portrait
  selfie): nothing lays a picture out by it.
- `Infrastructure/Vlc.fs`: libvlc (`Vlc.instance`, `Vlc.frameSize`), the memory a player decodes
  frames into (`VideoFrames`) and the frames taken for video cards (`VideoFrame.grab`). See Video player.
- `Infrastructure/ClipboardMedia.fs`: what the compose box uploads (see Media servers): `tryRead` a
  clipboard, `paste` in a text box, `attach` files dropped or chosen, `pick` in a file dialog;
  `pickPicture` one picture, for the profile's picture or banner (see Profile).
- `Infrastructure/DomainStore.fs`: central store of profiles, notes, contacts and bookmarks, changed through `StoreMsg`,
  and of relays' information documents (`relayDocument`, `setRelayDocument`, keyed by
  `RelayInformation.normalizeUrl`: `DocumentLoading`, `DocumentLoaded` with its JSON, `DocumentFailed`),
  and their logs (`relayLog`, `logRelay`: the latest `RelayLog.size` entries of each relay), and
  the subscriptions each connected relay gets (`relaySubscriptions`: None while it is not connected)
  and the accounts that logged in on it or tried to (`relayLogins`, NIP-42), set from every relay
  snapshot.
- `Infrastructure/RelayTraffic.fs`: what goes between the app and its relays, as it goes, for the
  relay traffic panel (see Relay traffic). `recording` wraps Ndk's connector, so every connection
  is recorded: the messages sent (REQ, CLOSE, EVENT, AUTH), those received, and connections as
  they open and end (`Message`). A relay's EVENTs for one subscription make one entry while they
  come (`EventBatch`, within `batchGap`, 3 s, its newest `batchKept` events kept); an EOSE or CLOSED
  says how long the REQ took and how many events it brought (`Answer`). The newest `limit` (3,000)
  entries are kept. Written from Ndk's threads under a lock; `read` copies them, with a `version`.
- `Infrastructure/NdkClient.fs`: the app's wrapper around Ndk. `Handlers` receives the callbacks.
  `Owners` maps each subscription id to its account. `watch` polls a relay snapshot every second
  (`Snapshot`: the relays' statuses, counts, `RelaySubscriptions`, Ndk's `subscriptionsOn` for
  each connected relay, and `RelayLogins`, where an account logged in or tried to).
  `setSigner` gives Ndk an account's secret key to log in with (NIP-42), or takes it back.
  Ndk takes its all-EOSE and CLOSED callbacks when it is created (`createWith`), so they go through
  references (`AllEoseHandler`, `SubscriptionClosedHandler`) that `attach` sets.
  The spam filter is the rules of spam-rules.cel (see Spam rules in Settings), which `App.initWith`
  sets (`setSpamRules`) before anything connects: `createWith` leaves Ndk accepting everything.
  `spamRuleLanguage` is Ndk's variables and the app's (`appRuleVariables`): `subscription.search`,
  what Search finds (`isSearchSubscription`, ids prefixed "search-"), and `subscription.relay_feed`, a
  relay's feed (`isRelayFeedSubscription`, ids prefixed "notes-relay-"). `isUncurated` names both:
  the default rules accept them. Nothing shows hidden notes yet. `seenOn` gives the relays a note came from. `subscribeOn` also sends a subscription to the
  relays it names (up to 8), which Ndk connects for it, and `subscribeOnly` sends it to them alone.
  `subscribeWith` takes Ndk's `SubscriptionOptions`; `subscribeByOutbox` is `subscribeOn` with the
  outbox model (see Nostra.Ndk), which the thread subscription uses.
  What Ndk holds is read with `query` (filters, as relays are asked: a stored read asks Ndk what
  its subscription asks relays), `tryEvent` and `tryLatest` (an account's list, an naddr's newest
  version). `Filter.authors []` and `Filter.ids []` name nothing, so they match everyone's events:
  a read of an empty list of authors or ids must not ask.
  `Traffic` is the `RelayTraffic.Recorder` of its connections (`createWith` wraps the connector).
- `Infrastructure/SpamRulesFile.fs`: `spam-rules.cel`, next to the accounts file (`pathNextTo`): the
  spam rules, in CEL. The app ships with its default rules, `Nostra.Desktop/spam-rules.cel`, copied
  beside its binaries and its config.json (`shippedPath`); the first run, or one after the user
  removed the file, writes their text there (`load`). `ofText` gives what applies (`Loaded`,
  `Applied`): the file's rules when they have no problems, else the shipped ones, else none
  (everything accepted). `save` writes through a file beside it.
- `Infrastructure/NostrService.fs`: filters and subscriptions (`fetchAccountMetadata`,
  `subscribeMetadataOnly`, `subscribeEventsOnly`, `subscribeThread` (with `threadFilters`), `subscribeCounts` (with `countsFilters`), `subscribeSeenOn`,
  `subscribeAuthorPage`, `subscribeNoteList`, `subscribeFollowedArticles`, `subscribeLookup`, `subscribeSearch`, `fetchProfiles`, `fetchEvents`, `fetchFollowLists`,
  `subscribeNotifications`, `subscribeOwnReactions`, `fetchNotifiedNotes`, `fetchBookmarkedNotes`, `fetchQuotedArticles`, `subscribeMessages`,
  `fetchMessageRelays`; `noteFilter`, `hasHashtag`, and for an naddr `addressFilter`, over `Filter.address`),
  private messages (`messageRelaysOf`, `isGiftWrapFor`, `openGiftWraps`), reposts (read with Nostra's `Repost`;
  `heldByRepost`, the event a repost holds as a feed item, its signature checked),
  `subscriptionPurpose` (what one of the app's subscriptions is for, in words, by its id's prefix:
  a new kind of subscription needs a line there),
  `classifyEvent` (a follow list read with `FollowList.follows`, a relay list with `RelayList.relays`), `notificationOf` (with `mayNotify`, its cheap check), reactions, reposts and zap receipts
  (`zapOf`, from `Zap.ofReceipt`), signing `Publication`s (with proof of work), NIP-05 (`lookupNip05`, `Nip05.lookup` with a client of its own), relay information documents
  (`fetchRelayDocument`, NIP-11: `RelayInformation.fetch`, its JSON indented), URL previews and full-size pictures
  for the image viewer (`downloadPicture`), uploads to the account's media servers (`uploadMedia`),
  and the NIP-19 code other apps know an event of the feed by (`codeOf`, see Open with).
  - A link to a post on X (`tweetId`) is read with X's oEmbed API (publish.x.com/oembed): x.com's
    pages have their meta tags only for the crawlers X knows. Its picture is X's media preview
    (jf.x.com/images/media-preview/<id>), asked for only when the post has a pic.x.com link. The
    embed has no profile picture: the card shows the author's initial.
- `Views/`: one module per screen. `Navigation` is the sidebar and owns the account list (see
  Multiple accounts). It lists every account (`accountRow`: picture, name, "Read only" without
  its key, and while collapsed its new notifications and unread messages in one count), each
  with a line in its color on its left (`Colors.accountColorAt`) while there are several. A click
  on an account opens its feed (`Choose (account, HomePage)`), its chevron shows or hides its
  pages under it (`ToggleExpanded`, `Expanded`; the first account starts expanded): Articles,
  Notifications, Messages, Bookmarks, Search and Settings, its own (`accountPages`). "+ Add
  account" shows the form to add one (`addAccountForm`). At the bottom, "App settings"
  (`ChooseAppSettings`, see Settings), then the summary of the relays (events, relays,
  subscriptions), a button that opens and closes the relay traffic panel (`ToggleRelayTraffic`),
  lit while it is open.
  While Home shows more than two columns (`Home.wantsRoom`: not while one is maximized), the
  sidebar is compact (`Navigation.view`'s `compact`, from App's view), so the columns get its room:
  `Dimensions.compactSidebarWidth` (64) wide, each account as its picture and its pages' icons
  alone, their names in their tips and a count over the icon's corner, the relays' summary as the
  relays connected (the rest in its tip).
  Every page of the sidebar is a column of Home's (see Columns), at most one each: an account's
  Home is its feed's (`FeedPage`, or `WelcomePage` without an account), its other pages a
  `Home.MenuPage (account, page)` column each, and App settings an `AppSettingsPage`. A page
  chosen is `Choose` (`PageChosen (account, page)`): its column opens after the others, or
  scrolls into view when it is open (`Home.OpenPage`). The items of the pages whose columns are
  open are lit (`Navigation.view`'s `isOpen account page`, `Home.showsPage`), an account's Home
  too. There is no current page, history or Back between pages.
  Its menu's icons are emoji, except the notifications bell and the messages envelope, paths
  (`bellIcon`, `envelopeIcon`) so that they take a color.
  Every column has a head (`Common.columnHeader`: its title, its actions, whose buttons it makes
  as tall as its ✕, and at its right the maximize button and the ✕, see Columns), and a Back
  while the column can go back to the page it showed before (`ColumnFrame.CanGoBack`, see
  Columns). Messages' goes back from a chat to the list first (`columnHeaderWithBack`: the page's
  own Back, else the column's). The picture and video
  over them have a Back (`Common.pageHeader`: Back, a title as large as a column's and its
  actions). Every "← Back" is `Common.backButton`, drawn by `pageHeader` and `columnHeader`
  (a column's is as tall as its ✕).
  Tabs are `Common.tab`s in a `Common.tabBar` (Settings, Search, Messages, a thread): rectangles
  on the cards' color, the one shown in the accent color, which it keeps under the pointer, with a
  red count (`Common.countBadge`, as the sidebar's bell and envelope have) when something in it is new.
  `Home` contains the compose box and its columns (see Columns): the feed's (`Feed`), the pages of the
  sidebar's menu (`MenuPage`, drawn by App's `menuPageView`), threads
  (`Thread.fs`), authors' pages (`Author.fs`), lists of notes (`NoteList.fs`: an author's, or a
  hashtag's), relays' pages (`RelayPage.fs`), lists' pages (`ListPage.fs`) and Event Info
  (`EventInfo.fs`); and over them the image viewer (`ImageViewer.fs`) and the video player
  (`VideoPlayer.fs`).
  - `Common.fs` has the shared pieces: `copyButton` (copies to the clipboard, then shows a check
    mark for 1.5 s), `copyableBox` (a read-only text box that can be masked, with a copy button
    beside its first line), `copyableField` (a label over a `copyableBox`), `qrCode` (QRCoder's PNG,
    made when the image is created), and for pages of details `infoCard` (a card with a title,
    actions and a description), `sideBySide`, `withQrCode` (a QR code beside fields) and
    `besideFields` (another picture there, such as the hidden secret key's placeholder).
    `emojiFont` and `emojiShown` draw an emoji alone in color (see Reactions). `note` is a line of
    small text in a color, hidden (not left out) when there is none.
    `blockedBy` (and `blockedUntil`, for an action that also waits for a text or an upload) is how
    every action that cannot be done now looks: shown, disabled, with the reason on hover
    (`ShowOnDisabled`); a control given it takes no other `isEnabled` or tip. `iconButton` fades
    a disabled icon button (Fluent gave it a box that looked pressed). `noSecretKey action` is the
    reason of everything that needs the secret key ("This account has no secret key here: it
    cannot ..."), and `needsSecretKey canPublish action` gives it only without the key.
    What opens a page does it where the click says (`Opening`, in `Types.fs`): a left click in
    place of what its column shows (`Here`), a middle click in a new column right of it
    (`Right`), and a right click shows a menu that starts with "Open here" and "Open right"
    (`openingItems`, `openingMenu`; `openingOf` reads the button pressed). `opensPage key opens`
    gives a control the three (the press marked handled), `buttonOpens key opens` a button:
    every profile picture (`Feed.ViewAuthor`, except the sidebar's accounts'), hashtag, mention,
    NIP-19 link, relay row, follow row, list's Info, an author page's buttons, a thread's parent
    and its Infos. A note card's menu starts with them too (`Feed.eventContextMenu`), and
    `Feed.openingMenu` puts them before "Open with". `opensOnClick` makes a control act on a left
    click and marks the press handled, for what opens no page (a picture, a video, a NIP's text,
    an emoji chip).
    `ageText` is a TextBlock's text saying how old a note is (`age`: now, 1m, 17h, 2d, 3w, 9mo, 1y),
    used in place of `TextBlock.text`: one timer brings every age on screen up to date. `fullDate`
    is the local date and time shown on hover.
    `siteIcon` draws a site's icon, the first letter of its name on a color of its own while it
    loads or when it has none. `relayIcon` passes it a relay's NIP-11 icon; a media server's row
    passes its favicon. `relayRow` draws a relay as its icon, name and address, which opens
    its page on a click, with extra controls on its right. Every list of relays uses it.
  - `EventLists.fs` draws the lists an author publishes as events (`isList`: follow lists, relay
    lists, lists of media servers) the same wherever they show: Settings and a list's own page
    (`ListPage.fs`, see Lists' pages). A follow list's rows (`followRows`, `followRowsView`, a
    `VirtualList`, with `followFilter`), a relay list's (`relayRow`: status dot where the app keeps
    the relay connected, then Read and Write, lit or not) and a list of media servers'
    (`serverRow`: Default on the first); a list of "relay" tags' (`listedRelayRow`, kinds 10050 and 10007: no use
    to show). Each takes its buttons (Unfollow, Read/Write toggles, ✕,
    Make default) only where the list can change; elsewhere it shows the same row without them. A
    follow row of someone else's list says "You follow" when the column's account follows them too.
    `infoButton` is the Info of every list, and `settingsHeader` the title row of Settings' lists.
    `avatar` is the round profile picture. A follow row leaves `rowRoom` on its right for the
    scroll bar; its list's ScrollViewer reaches that far past the controls above it, so the rows
    end where they do.
  - Every profile picture is drawn by `Feed.profilePicture` (from a profile as shown, `profileOf`)
    or `Feed.profilePictureOf` (from a name and the picture's bytes or URL, as the sidebar's
    accounts have them): round, the picture over the author's own color (`Colors.avatarFromBytes`),
    which shows while it loads or if it fails, or without one the first letter of the name (a text
    element: a name that starts with an emoji shows it whole), "?" without a name. The image is
    keyed by its source: seven copies drew it before, and five kept the old picture when a
    profile's picture changed while shown. Callers add a click (`Common.opensOnClick`) and the badge.
  - Every profile picture of an author the column's account follows has a badge (`Common.followBadge`,
    as Amethyst marks them): a shield in the accent color, `Colors.primaryButton`, with a white
    check, 13 across on a picture of 40 (never under 8), just past the picture's top right edge.
    `Common.withFollowBadge followed size picture` puts a picture in a panel of its size with the
    badge last; `EventLists.avatar` takes whether it is followed. `Feed.follows feed author` says
    it (never for the account itself), from the `Followed` of the account the cards act as
    (`Feed.AccountView`, from its `Account.Following`; see Acting as an account). Rows of a
    `VirtualList` carry it and compare it: `FeedRow.Followed`
    (the authors of a card's notes), `EventLists.FollowRow.Followed` (apart from `FollowedByYou`,
    the "You follow" of someone else's list), the muted list's people, the thread's zaps, reposts
    and reactions, the notifications' `FromFollowed`.
  - A note card's header has its author and its age. Its proof of work shows on its Event Info page
    (see Event Info). Reply, Repost, Quote and React are icons, drawn as paths (React shows the
  account's emoji once it reacted, see Reactions), with what was done with the note beside them (see
  Counts), and so is the bookmark at its bottom right
  (`Feed.bookmarkButton`, filled once bookmarked; also on the right of a thread's counts row; see
  Mute list and bookmarks).
  - A repost (kind 6, or a generic repost of an article, kind 16: `Repost.isKind`) is one
    card with the note it shares (`Feed.repostedNote`), as Amethyst
    draws a boost, not a card around a quote. The reposter's picture has the note author's,
    smaller, over its bottom right corner, in a ring of `Colors.contentBackground`
    (`repostPictures`). The column stays as wide as a note's, so the text lines up. The header has
    two lines: the reposter's name, "reposted" in green and the repost's age, then the author's
    name and the note's age. Then come the note's content and buttons. Its menu, a click and
    its reaction and counts (`Feed.yourReactionTo`, `countsFor`) are the note's. Until the note arrives, the reposter's line says it is
    on its way. The note a repost holds in its content (NIP-18: a kind 6 does as a rule), when
    it is the one the repost names and its signature holds (`NostrService.heldByRepost`), is
    cached by the feed as the repost arrives (`Feed.withHeldNote`, from `EventReceived` and
    `ThreadNotesReceived`, so in every list), and not asked of relays: a post a bridge (Mostr)
    brought from the fediverse is on the bridge's relays only. The card is keyed by the note it shows (`View.withKey`): it kept the handlers of
    its first render, and a click opened the repost's thread.
  - Settings' tabs (`Settings.SettingsTab`, declared in their order) are shared by two scopes
    (`Settings.Scope`, `Scope.tabs`; `Settings.view scope`). An account's Settings
    (`AccountSettings`, "Settings of X", in its session) has Account, which it opens on, Relays
    (its lists: Your relays, Message relays, Search relays), Follows, Muted (see Mute list and
    bookmarks), Media and Publishing (its proof of work and client tag). App settings
    (`AppSettings`, App's `Model.AppSettings`, a column of its own) have Relays (the shared
    relays), Spam (see Spam rules in Settings), Content (pictures, Open with) and Appearance
    (empty yet). A tab the scope lacks shows its first. `Settings.Model` still holds both parts:
    App reads the app's (pictures, shared relays, spam rules, applications) from
    `Model.AppSettings` only.
  - Settings > Account is the account's own author page (`Author.content`, see Author page): its
    banner, name, follows, public key, nprofile, relays and events, with a "Secret key" card after
    the nprofile, its nsec in bech32 and hex with a QR code. The nsec is masked until "Show"
    (`ShowSecretKey`, reset on tab or account change); a read-only account gets a box to enter its
    nsec instead. `Settings.Model.Profile` is its `Author.Model`, set as its session opens; App reads its
    details again at each relay snapshot while the tab is shown (Settings' column open), and as its column
    opens (`accountPageDetails`), and ends its search with the account's lists (`accountListsSearched`).
    What it opens goes in Settings' column or right of it (see Columns) (`Settings.Open`, `Settings.Inspect`, `Settings.ShowList`): the
    account's notes for "Notes" (`Feed.ViewNotes`), and for an Info of its Events a list's page or
    Event Info, as on an author's page. "Edit profile" and "Broadcast" follow "Notes" and
    "Articles" (see Profile).
  - A note's content is read by `Markdown.parse` (headings, quotes, code, rules, nested list items,
    bold, italic, code, links and HTML entities), and the text in it by `Content.parseContent`
    (mentions, hashtags, links, images, videos, quoted notes, Lightning invoices and offers:
    `InvoicePart`, `OfferPart`, those `Bolt11.parse` and `Bolt12.parse` read; another stays text).
    Plain text reads the same. `Feed`
    caches both per note (`contentBlocks`, `contentParts`). A NIP-19 code (npub, nprofile, note,
    nevent, naddr) is read with "nostr:" before it (NIP-27) or bare, as many write it; in a link it stays
    part of the link. A bare one gives a published note its tags too (`Markdown.referenceTags`).
  - A Markdown link to a NIP-19 code (`[↗](nostr:nevent1...)`, or the code bare) is a link, not a
    mention nor a quote (`Markdown.NostrLink`): articles cite their sources so, and one weekly
    digest had 223 such arrows to 212 notes by 109 authors (embedded, as habla.coracle.social
    does, the notes buried the text). `Feed.inlineNostrLink` draws its label as a Markdown link
    is drawn. A click (`Feed.LinkOpened`) opens a profile's page, a note's or an article's
    thread, and another event's author's page. The note is asked for as the pointer comes over
    it (`LinkHovered`, as a quote at the short cards' depth), so the click opens it at once;
    clicked before it is loaded, it opens as it arrives (`LinkOpening`, within `linkWait`, 20 s,
    `OpenLinked`: Home opens it where the click said, from the column the link was in,
    `LinkPlacement`). Nothing is asked for as the note that
    links shows. Its tip says what it names: the note's first words or the article's title
    once loaded (a row's `Events` carry them: `contentLinks`, `Markdown.linked`). Published, a
    link to a profile gives a "p" tag and a link to a note nothing (`Markdown.referenceTags`,
    which reads the note as Markdown: code tags nothing either). The compose box's quote cards
    leave links out too.
    A link or picture may have a title after its address (`![alt](url "title")`, not shown) or its
    address in angle brackets; a picture inside a link (`[![alt](picture)](link)`) is the picture.
    A link whose whole text is bold or italic (`[*site*](url)`) is drawn so. A space written as an
    entity (`&#x20;`) is no space to emphasis, as CommonMark reads it (a stand-in until emphasis
    is read: `withSpaces`), so `*More:&#x20;*` is italic. Headings of the first three levels (#,
    ##, ###) are drawn in their own color (`Colors.heading`, `Feed.headingStyle`): njump.me's
    pink, lighter on the app's grey. In white they did not stand out from an article's text.
    The others are bold in the text's color.
  - Articles (NIP-23, kind 30023): `FeedEvent.Article` holds what the tags say (`Article.ofTags`),
    and an article's `Content` is its Markdown without HTML (`Article.text`, `Markdown.withoutHtml`:
    tags out, their text kept, `<br>` and block tags a line break, `<img>` a Markdown picture,
    comments, scripts and styles out whole, code untouched; NIP-23 allows no HTML, and 50 of 511
    articles from three relays had some, mostly `<br>`). Its card (`Feed.articleHead`, from
    `renderContent`) starts with the title at 28, the summary, then the picture (`Feed.coverImage`;
    a click opens it in the image viewer, first of the article's pictures). The picture is a
    `CoverPicture` (an `Image` that sizes itself, `CoverPicture.Frame`): as wide as the text and as
    tall as its shape makes it, as njump.me draws it, in a frame no taller than 3/4 of its width
    nor than 600. A taller one is cut equally at top and bottom (`UniformToFill`), by up to 30% of
    its height; one still too tall is narrower, centered, cut by 30%. In a 720 column a 4:3
    picture is whole, a square one loses 25% of its height, a 9:16 one is 434 wide. The card
    leaves out of the text a first heading that reads the title and the picture (`Article.body`):
    65 of 505 articles repeated the title, 14 of 224 the picture. An article is read in full only
    where it is shown alone, with a bar of the page's in place of its buttons (a thread's note,
    Event Info: `noteCard`'s `bar`); in a list or a quote it shows its head alone, its picture at
    most 300 high, as a note's, and a click opens its thread. Articles reach the app through
    Search (an nevent or naddr opens as a thread), an author's "Articles" (see Lists of notes),
    the Articles page (see below) and quotes, by nevent (`isQuotable`) or naddr (see Quoted notes):
    the feed does not ask for them, and `classifyEvent` passes them on as notes. They take a comment (the Reply button, called
    Comment: `Feed.replyName`), a reaction and a bookmark, by its address (see Mute list and
    bookmarks), but no Repost or Quote (`acceptsReposts`).
    An article is edited by publishing a new version with the same "d" tag: comments and
    reactions name its address ("a") besides the version's id, and count for every version (see
    Threads). Event Info draws them as a note.
  - A Lightning invoice (`Content.InvoicePart`) is a card (`LightningInvoice.card`, a `Component`
    keyed by the invoice): "Lightning Invoice" (and its network when not Bitcoin's), the amount in
    sats ("Any amount" when the payer chooses), its description, and until when it can be paid.
    "Pay" shows its QR code (`Bolt11.uri`) and a copy button, and turns to "Hide". The app pays
    nothing itself. Expired, it says so in the error color and Pay is disabled with the reason; a
    timer (`DispatcherTimer.RunOnce`, set as the card is made) turns it so as it expires on
    screen, hiding the QR code. A press on the card is its own: it opens no thread. Plain text
    says "[lightning invoice: 2,121 sats]". Zap receipts' amounts are read from the prefix
    alone (`Bolt11.amountMillisats`, by `Zap.ofReceipt`): a receipt names an invoice paid already.
    A Lightning offer (`Content.OfferPart`) has the same card (`LightningInvoice.offerCard`, both
    made by its private `view`): "Lightning Offer", its amount ("each" when one payment buys
    several; in another currency, "100.00 USD" with a line saying the wallet converts it), its
    description, "From" its issuer, and its expiry only when it has one. Its QR code holds
    `Bolt12.qrText`, and the hint says the wallet must pay BOLT12 offers: not every one does.
  - Custom emoji (NIP-30): a ":shortcode:" the note's "emoji" tags name is drawn as its picture,
    20 high, in the line (`Feed.inlineEmoji`, cut out of the text runs by `CustomEmoji.split` as
    they are drawn, not parsed: the parse is cached by content alone). Notes, comments, quotes and
    private messages (`ChatMessage.Emoji`, given to `Feed.contentView`) draw them. They follow the
    note pictures' choice (folder `PictureCache.emoji`): not displayed, a shortcode stays text.
    `Common.customEmoji` draws one: its shortcode as text when its picture cannot be read (an SVG,
    a dead link: the loader's `IsLoading` ends without a picture). In the line it is lifted 3 px
    (a render transform, which changes no layout): on the text's bottom it sat under the letters.
    Profiles' custom emoji (names, about) are not drawn yet.
  - Quoted notes are drawn as cards inside the note, two levels deep (`maxQuoteDepth`). The level
    below is a short card with the author and first lines, and so is a quote that has not arrived.
    `Feed.Model.QuotedNotes` maps each quoted note to its depth: a quoted note asks for its own
    quotes one level deeper. A repost's note is drawn at the repost's level, so its depth is 0
    (`quotesBelow`), and a row (`Feed.feedRow`) counts the levels of what it carries from there
    too: counted from the repost, the cards two levels under a repost's note had no counts.
    Highlights (kind 9802) and articles can be quoted too (`isQuotable`).
  - An naddr quotes an event by its address (`Content.AddressPart`): the newest of its versions.
    The feed's cache keeps each article under its address too (`Feed.addressKey`: the address's
    text in UTF-8, longer than an id), in the newest version it holds (`withCached`), so a quote
    shows an edited article as it is now. `Feed.quoteKey` is where the feed keeps what a part
    quotes, by id or by address (`EventCache`, `QuotedNotes`, a row's `Events`). An article quoted
    so is asked for by its author and "d" (`Feed.RequestArticles`, App's `cacheArticles`:
    Ndk's newest version, else `fetchQuotedArticles`, ids prefixed "quoted-", for the cache only,
    on the relays the naddr names and those its author writes to). An naddr of another kind (a
    relay list, a live event...) is not asked for: its short card names the kind and its author.
    Publishing gives it a "q" tag of the address with its relay, and a "p" tag of its author
    (`Markdown.referenceTags`, as NIP-18 allows). A note that quotes the account's article so
    notifies it as a mention: `quotedNoteOf` reads a "q" tag's event id only.
  - The compose box is hidden until the round accent-colored "+" button in Home's bottom-left
    corner (over whichever column is there) opens it (`OpenComposer`, `ComposerOpen`). It then
    sits above the columns. It writes as `Home.Model.ComposeAs` (see Acting as an account), its
    border in that account's color while there are several. When no account has its secret key
    the button is disabled, and so are Attach and Send.
  - It opens by itself for a reply, a quote or a failed publish (`RestoreDraft`), and closes on send
    or cancel. What is sent is trimmed.
  - A picture or video pasted in it, dropped on it or chosen with "Attach" is uploaded to the
    media servers of the account it writes as (see Media servers).
  - "PoW", right of "Preview", is the note's proof of work in bits: the account's (see Proof of
    work) until changed for this note (`ComposerProofOfWork`, reset on send or cancel).
  - "Preview" (`ToggleComposerPreview`, `ComposerPreview`, kept for the next note) shows over
    the buttons how the note will look, as it is typed: `Feed.noteCard` draws the trimmed text as
    a note of the account it writes as (`composePreview`, a `FeedEvent` with a zero id), with a bar in
    place of its buttons, at most 360 high (it scrolls). It takes no clicks (a click on a card
    opens its thread). Mentions show the names of the store's profiles too. Its link cards are
    asked for (`Feed.PreviewsWanted`, the links `Feed.previewUrlsOf` gives) once something
    follows the link, so a link being typed is not fetched at each letter, and all of them when
    the preview opens.
  - Mentions (`Mentions.fs`): an "@" that starts the text or follows a space lists, in a popup
    under it, up to 8 authors whose profile the app has (the store's and the feed's,
    `Feed.knownProfiles`) and whose display name, name or NIP-05 address (whole, or its name
    alone; the domain for "_@") matches what follows: names starting with it, then a word of a
    name, then anywhere (lowercase, without accents); the followed
    first. The arrows move the choice, Tab or Enter (or a click) put the author's
    `nostr:nprofile` (with 2 of their write relays, from App's `writeRelaysOf`) in place of the
    "@word", Escape closes the list for that "@". Publishing makes a "p" tag of each mention
    (`Markdown.referenceTags`).
  - `Mentions.watch` follows the text, the caret and the focus, and sends `Home.MentionTyped`
    when the "@word" at the caret changes; it places the popup by the "@" (`PlacementRect`,
    from the `TextPresenter`'s layout): under it when the list fits there or there is more room
    there than above, else above, and no taller than that room (the list scrolls).
  - The popup is drawn in the window (`ShouldUseOverlayLayer`). A popup window of its own is
    placed by screen coordinates, which XWayland reports wrong: Avalonia squeezed the list to a
    few pixels to fit the screen it thought the window was on. In the window, Avalonia's
    positioner does not shorten a popup (it flips one only when it fits whole): Mentions places it.
  - The list's keys are handled on the tunnel phase, before
    the box would move the caret or add a line, from the `Mentions.Menu` the view keeps in the
    box's `Tag`. The items are not focusable and act on the press, so the box keeps the focus.
  - Quote (`Feed.StartQuote`) adds the note's nevent (`Feed.quoteReference`, with its author, kind
    and 2 relays) under the text, after an empty line where the caret starts. Publishing turns each
    note the text quotes into a "q" tag and a "p" tag for its author (`Markdown.referenceTags`).
  - Under the text, a short card (`Feed.shortQuoteCard`; an article's title) for each note the text
    quotes, or article by naddr, pasted ones too, with an × that takes it out of the text (`RemoveQuote`). Those not loaded are asked for
    (`Feed.QuotesWanted`), as quoted notes: they stay out of the feed.
  - `ComposerHeight` is the height of its text: the box grows around it with the reply banner and
    the quote cards. The bar along its bottom edge resizes the text. During the drag the text's `Height` is set
    directly; on release, `ResizeComposer` stores the height in the model (`ComposerHeight`).

**Threads.** A click on a note's card shows it alone, in its column or right of it (see Columns:
a middle click, or "Open right" in its menu): its
counts, then tabs for its replies (a tree, each reply's replies indented under it), zaps,
reposts, reactions and the relays it came from.
Each zap, repost and reaction has an Info button (`Feed.InspectEvent`, see Event Info).
- `Feed.OpenThread` makes Home show a `ThreadPage` (`Home.openThread`). A note opened in a
  thread (a reply, a quote, a link) shows there as any page does: in the thread's column, whose
  Back shows the note before, or right of it. App subscribes to the note shown in place of the
  one before (`watchChanges` sends `UnwatchThread` and `WatchThread` for the column), and again
  to a thread its Back shows.
- App's `ThreadShown` (by column) opens a subscription for each thread (`ThreadSubscriptions`, by
  column id; `subscribeThread`, ids prefixed "thread-", by the
  outbox model too: where the note's author reads, as replies go there, and where it was seen), and
  first sends what Ndk stored of the thread, read with the same filters (`threadFilters`): Ndk does
  not pass on stored events when relays resend them. `ThreadClosed` (the column closed) closes it.
- Notes from a thread subscription go to `Feed.ThreadNotesReceived`: cached and counted, not shown
  in the feed. Reposts, reactions and zaps from any subscription go to `Feed.Interactions`.
- Comments (NIP-22, `Kind.Comment`, 1111) show as replies: some clients (Ditto) answer notes with
  them. "e" names the parent (`ThreadTags.parent`), "E" the root (`ThreadTags.root`); relays tell
  `#E` from `#e`, so `subscribeThread` also asks for the comments whose "E" is the thread's root, and
  `ThreadTags.references` reads both tags. A comment that answers no event (a web
  page) is dropped (`classifyEvent`).
- Comments on an article name it by its address: "A" the root (`FeedEvent.RootAddress`), "a" the
  parent (`ReplyToAddress`), with "e" the version commented on. A thread that starts with an article
  also asks for the comments whose "A" is its address and, for the article, what names it in an
  "a" (comments, replies, reactions to any version); App's `ThreadShown` sends what Ndk stored of
  them too. Replies and reactions are counted under the address too (`NoteInteractions.addReply`,
  `addReaction`), and the thread shows the article's from every version (`ofEvent`): the edited
  article keeps its comments. Its replies tab is "Comments".
- Comment and article cards have Reply (Comment, on an article) and React; Repost and Quote are
  hidden (`Feed.acceptsActions`, `acceptsReposts`), and so is a comment's bookmark
  (`acceptsBookmark`). Replying to anything but a text
  note publishes a comment (`Publication.Reply`, `Event.createComment`), named so in the compose
  box ("Commenting on X's article", "Send comment"). `publishEvent` hands it to the feed at once,
  as a reply.
- The thread reuses the feed's cards: `Feed.feedRow` and `Feed.noteCard` (its `bar` replaces the
  buttons). Its counts row has the replies and reposts beside the feed's icons for them
  (`Feed.replyIcon`, `Feed.repostIcon`), which act as its buttons, the feed's Quote (no count:
  quotes are not counted), the react button, and a click on
  an emoji's chip reacts with it (see Reactions). There is no
  zapping yet.

**Columns.** Home is the whole content area: its columns side by side, the feed's, the pages of
the sidebar's menu that are open and as many others as are open. They share Home's width (from
three on, the sidebar shows its icons alone and leaves them its room, see `Views/`): one takes all
of it, two half each, three a third (less the gaps), but none takes less than
`Home.columnMinShare` (30%) of it, so from the fourth on they scroll sideways (shift and the wheel,
or the scroll bar). Each column scrolls itself. What a note opens (its thread, its author's page, a
hashtag's notes, a relay's page, a list's page, its Event Info) shows in the column the note is
in, whose Back then shows what it showed before, or in a new column right of it, the columns
after it moving right (`Opening`: a left click, or a middle click; the right click's menu has
both, see `Common.opensPage`). A page of the sidebar opens after the others when chosen there.
Each column acts as an account (see Acting as an account). Each column closes with the ✕ of its header, its Back pages too
(`Common.columnHeader`), a feed's too: an account's is a page of the sidebar like the others,
which a click on the account opens again. With no column open, a line in their place says how to open one. A column is dragged
by its header to another place, and its maximize button (left of the ✕) shows it alone in the
whole width. A picture or a video covers the columns instead.
- `Home.Model.Columns` is the columns in their order, each a `Column`: an `Id` that stays while it is
  open, wherever it is dragged (`NextColumnId`), its `Page` and `Back`, the pages it showed
  before (the latest first, at most `backLimit`, 50, closed until Back shows them again: their
  subscriptions end, see `watchChanges`; a feed stays open, see below), and `Acting`, the
  `Feed.Actor` it acts as. A column is drawn as a stack (`VirtualList.stack`): its page over the
  pages of its Back, which keep their controls, hidden and not drawn again while hidden, so Back
  shows them as they were, scrolled where they were (before columns, Home kept its pages so). The pages:
  `FeedPage feedOf` (the notes of `feedOf` and whom they follow: an account's own, or any
  author's, "Feed" on their page), `WelcomePage` (the welcome screen, the column while there is no
  account), `MenuPage (account, page)` (an account's page of the sidebar other than Home, one
  column each: its model is the account's session in App, which draws it with the column's feed,
  `Home.view`'s `menuPage`), `AppSettingsPage` (App settings, drawn by App, `appSettings`),
  `ThreadPage`, `AuthorPage`, `NotesPage` (an author's notes or articles, a hashtag's, a relay's),
  `RelayPage`, `ListPage` (a list an author published) and `InfoPage` (Event Info; the note is
  `Feed.EventInfo`, so there is one at most: another note's info takes its place, and its ✕ is
  `Feed.CloseEventInfo`). `Viewer` is the picture (`PictureViewer`) or video (`VideoViewer`) over
  them, whose Back takes it away.
- A page shown once at most (a feed, a page of the sidebar, Event Info: `singleKey`) leaves the Backs
  of the other columns when it shows in one (`withColumns`); a column showing Event Info when
  another column opens it goes back, or closes without a Back. `pageKey` names what a page shows
  (a thread's note, an author, a source of notes, a relay...): `watchChanges` compares it, and
  each layer of a column's stack is keyed by it (and how many times the stack held it below),
  so another page gets controls of its own.
- At startup the first account's feed has a column. An account added turns the welcome screen
  into its feed, in a Back too (`Home.withNewAccount`; the columns acting as no account act as
  it), and opens its feed. "Feed" on an author's page opens their feed where the click says,
  acting as the column it came from.
- Each column's head takes a `Common.ColumnFrame` (`Home.frameOf`): the account it acts as
  (`Account`, a `Common.ColumnAccount`: while there are several, its picture before the title and
  a line in its color under the head), its ✕ (`OnClose`) and its
  maximize button (`CanMaximize` while there are other columns, `Maximized`, `OnMaximize`), and
  its Back (`CanGoBack`, `OnBack`: Home's `GoBack`). The maximize button and Back are always
  there, hidden when they do not apply, as FuncUI keeps the handler a button is made with. The
  maximize button is a square, two when maximized (`Common.maximizeButton`).
- `Maximized` is the column shown alone (`ToggleMaximized`): the strip gives it its whole width and
  hides the others, keeping their controls (`StripState.Maximized`, `StripPanel`'s `Shown`; it sets
  the other containers' `IsVisible` as it measures, and starts no drag). Its button again shows
  them all, scrolled to it. Opening or showing another column (`reveal`) and closing it show them
  all too; a page opened in place of a maximized column's, or Back, keeps it alone. Shown alone, it counts as one column
  for the sidebar (`Home.wantsRoom`), which is whole then.
- Each column's cards send the feed's messages as `ColumnFeedMsg (id, msg)`, so Home knows where
  what they open goes (`afterFeed`, a `Home.Placement`): `InColumn` of that column, or, for a
  message wrapped in `Feed.OpenRight` (`Feed.placed opening msg`), `RightOf` it, wherever it is
  (`placeFor`). In its column, a page that shows the same (`showSame`, by `pageKey`) scrolls into
  view; to the right, so does the column it came from or the one right of where it would go, in
  place of a copy opening (`openColumn`). `FeedMsg` (from App) opens at the end (`AtEnd`), and so
  does what a column waiting on App asks when its column closed meanwhile. The pages' own
  messages carry their column and the `Opening` too (`ThreadMsg (id, msg)`, `Author.ShowNotes
  (source, opening)`...: `placementOf column opening`). A round trip to App carries the placement
  (`InspectEvent`, `ShowList`: `feedMsgAt`), and a link waiting for its note
  remembers it (`LinkPlacement`). A column opened from another acts as that one's account
  (`openColumn`); one opened from the sidebar, as the account it was chosen under (`openColumnAs`).
- What an account's page of the sidebar opens (a notification's thread, a note Search found, a
  relay of Settings) goes through App's `openFrom account page`: `Home.PageFeedMsg (account, page,
  feedMsg)`, in the page's column or right of it (`Home.columnOfPage account page`; at the end
  when it is not open), and another of its pages it opens (Settings from Search's "Search
  relays…", Messages from an author's Message) through `showPage account from opening`. What
  Search finds for a code or an address opens right of it,
  as Search stays to search again. The relay traffic panel, not a column, opens at the end
  (`FeedMsg`). A reply or a quote opens the compose box.
- `Revealed` (a count and a column id) scrolls the strip to the column last opened or found open:
  its frame's `revealed` attribute calls `BringIntoView` once it is laid out.
- The strip is `VirtualList.strip`, a keyed `ItemsControl` that makes every column: a column opened,
  closed or moved leaves the others' controls, and their scroll positions, as they were (FuncUI
  matches children by position and would rebuild those after it), and its own when it moves.
  - Its panel, `VirtualList.StripPanel`, lays the columns out in the rows' order, which its
    ItemsControl keeps in its `Tag` (`StripState.Order`): the collection keeps the order they came
    in, new ones last, as `ObservableCollection.Move` makes the ItemsControl build the moved item's
    controls anew (tested). It sizes them from the ScrollViewer's width (`StripLayout`: `Gap`,
    28, and `MinShare`), measured again when that width changes, and draws the lines in the gaps
    (`StripLines`, a control under them: a `Panel`'s `Render` is sealed).
  - Dragging: a press on a control of the handle's class (`Common.columnHandle`, which
    `columnHeader` has, on a transparent background so that its empty parts take the press) and
    a move of 6 px start it; buttons mark their presses handled and never start one. The column
    follows the pointer over the others (`ZIndex`, a shadow), which make room where it would land;
    near the strip's edges a timer scrolls it. On release the panel puts it there at once and
    calls `moved` (Home's `MoveColumn`, the index among all the columns), whose order the next
    render brings again.
- App keeps a subscription for each thread, author page and list of notes, by column id
  (`ThreadSubscriptions`, `AuthorSubscriptions`, `NotesLoads`), for the account the column acts
  as (`columnAccount`); each account's Articles page has its own (its session's `ArticlesLoad`).
  Home works out what changed after each update (`watchChanges`, by column id)
  and sends `WatchThread`/`UnwatchThread`, `WatchAuthor`/`UnwatchAuthor`, `LoadNotes`/`UnwatchNotes`
  and `WatchRelay`, each with its column. Every relay snapshot reads the details of each author page
  and the relays of each thread (`Home.threads`, `Home.authors`).
- What a feed or an account's page does as its column opens or closes, App's `followPages` does
  (it wraps `update` like `saveAccounts`, from `Home.feedsShown` and `Home.pagesShown`, by
  (account hex, page), before and after): a feed started as the first column showing it opens
  (`openFeed`, `startFeed`: Ndk's stored notes of `feedOf` and whom they follow, then its
  subscriptions, metadata first, in `Model.Feeds` by `feedOf`) and stopped as the last closes
  (`stopFeed`), and for each account, its notifications seen, its Messages' room read
  (`PageShown`, `PageLeft`), its Bookmarks' notes asked for (`Opened`, `Left`), its Articles'
  newest asked for, its Settings > Account's details read. The feeds the columns show at startup
  are opened by `StartSession`. Elsewhere, App asks whether a page is open with
  `Home.showsPage account page` (an account's count of notifications is 0 while its
  Notifications is open).
- The feed keeps a list for each feed a column shows (`Feed.Model.Lists`, a `FeedList` by
  `feedOf`'s hex, which Home sets after each update, `withFeedShown`, `Feed.withFeeds`): closed,
  it drops its notes, and a note arriving is only cached, as the other columns draw it. Opened
  again, App fills it again from Ndk's store and the relays. A note goes to every list whose
  `Authors` (`feedOf` and whom they follow, `Feed.FeedAuthors`, set by `startFeed`) hold its
  author (`Feed.listsAuthor`), whatever subscription brought it: Ndk passes an event on once.
  A feed in a column's Back is open (`Home.feedsShown`): a page shown in its place covers it,
  and it keeps its notes and its subscriptions, so Back shows it scrolled where it was. Closed,
  it dropped its notes and Back drew it anew, at its top.
- A list holds back the notes that arrive while it is scrolled down (`FeedList.HeldEvents`), so
  the cards do not move under the reader: they join it at its top, or by its banner ("↑ 3 new
  notes", `ShowNewNotes`). The banner counts only those Show puts above the note at its top
  (`Feed.newNotes`: not older than it). The others are no new notes: a relay that answers late
  sends its newest notes since the feed asked, mostly older than the top, and Counts brings the
  reposts of the notes coming on screen. Against the shipped relays, 7 of 8 notes held while
  scrolling were 2 to 5 hours older than the top, and the banner counted all 8.
- The page views (`Notifications.view`, `Messages.view`, `NoteList.articlesView`, `Bookmarks.view`,
  `Search.view`, `Settings.view`) take the `ColumnFrame` for their head and have no margin, as the
  other columns. In a column of 30% they are narrow: their rows wrap (Settings' tabs, Spam's
  buttons), and Messages has its box above its tabs.
- Without an account, Home's column holds the welcome screen (`WelcomePage`, drawing `Home.view`'s
  `welcome`), and what Search opens goes beside it.


**Reactions** (NIP-25). The react button (`Feed.reactButton`), after Quote on every note card a
reply can be made to (`acceptsActions`) and in a thread's counts row, is a face, or the account's
emoji once it reacted. A click opens a picker under it (a `Popup` drawn in the window, as the
mentions list): 👍 (published as "+"), 👎 ("-"), ten common emoji (`reactionEmoji`), a box for any
emoji (`typedReaction`: one text element, not a letter, digit or mark) and, once it reacted,
"Remove". A click on an emoji's chip in a thread does the same with that emoji. Cards show no counts.
- `Feed.ReactRequested`: the account's own emoji again takes its reaction back (`Feed.Unreact`); another
  emoji replaces it (`Feed.React` with the reactions it replaces). NIP-25 allows several reactions
  to a note; the app keeps one, and deletes all the earlier ones (`NoteInteractions.reactionsBy`).
- App's `Home.React` publishes `Reaction` (e, p and k tags, the note's first relay as the hint;
  for an article an "a" tag too, so the reaction counts for every version)
  with the account's proof of work, also to the relays the note was seen on; `Home.Unreact` and a
  replacement publish a `Deletion` (NIP-09, kind 5, "e" and "k" tags), also to the relays that sent
  the reactions. `publishEvent` hands both to the feed at once: Ndk does not pass on what is published from here.
- `Feed.Model.ReactionsById` finds a reaction's note when it is deleted; `DeletedReactions` keeps
  the ids each author asked to delete, so a reaction that arrives after its deletion does not count.
  Only the reaction's author can delete it.
- Each account's reactions and deletions: `openSession` sends the ones Ndk stored, and
  `subscribeOwnReactions` (ids prefixed "reactions-", 500 of each, kept until Ndk removes the
  account) brings the rest, those made in other clients too. A deletion from any subscription goes
  to the feed (`DeletionEvent`, `Feed.ReactionsDeleted`).
- A row acts as its column's account, or the one its card is set to (see Acting as an account):
  `Feed.Model.Accounts` holds each account's view, set after every update (App's
  `withAccounts`). A row carries `YourReactions` (that account's, by note: its own and those it quotes) and
  `CanPublish`; without the key the react button is disabled with the reason, as are Reply,
  Repost and Quote (buttons and menu items), the thread's counts and its emoji chips, and
  `Feed.update` ignores them.
- Emoji alone (the button, the picker, the chips) use `Common.emojiFont`, the color emoji fonts
  first: DejaVu Sans holds the smileys and drew them in monochrome. A character followed by U+FE0F
  (❤️) is drawn without the selector (`emojiShown`): with it, Avalonia drew a white heart. What is
  published keeps it.
- A custom emoji reaction (NIP-30: ":shortcode:" and its "emoji" tag) has its picture in
  `Reaction.EmojiPicture` (`CustomEmoji.ofReaction`), drawn by `Common.reactionGlyph` in the react
  button, the thread's chips (grouped by emoji and picture) and Reactions tab, and notifications
  (`Reacted`). A click on its chip reacts with it: `ReactRequested` carries the picture, and
  `NostrService.Reaction` adds the "emoji" tag. The picker has no custom emoji.
- `Tag.findEvents` reads an "e" tag's first value only. It read them all, and a reaction naming
  the note's author after the relay hint (as NIP-25 says) was filed under that key, as a note id.

**Counts.** A note card with buttons shows, beside them, its replies (beside Reply), reposts
(beside Repost), reactions (after React) and the sats it was zapped (`⚡ 2,100`), each hidden at zero
(`FeedRow.Counts`, by the id of each note the row draws, as a quoted note has buttons of its own:
`Feed.countsFor`; `Feed.countsOf`: the same counts as its thread's, replies at every depth,
`Feed.replyTree`, muted ones left out). A repost's card counts its note. An article, which takes no
Repost here, shows its reposts beside the repost icon, without a button, as its thread does. Asked only for the notes on
screen, as Amethyst does: asking for every note shown would cost about 11 KB a note, and fill the store.
- `WatchedNotes` (UI thread only): each card's buttons hold a `watcher` of its note, an empty
  component that watches it while its controls exist (its effect is disposed when it leaves the
  tree). A `VirtualList` makes controls for the rows on screen and a screen above and below (7 notes
  in a window of 1000), and a page waiting hidden keeps its own. `listen` hears the notes watched
  `settle` (500 ms) after they last changed; MainWindow's Elmish subscription sends `NotesWatched`.
- App's `Counts`: one subscription (`subscribeCounts`, ids prefixed "counts-", the account's), made
  again with the same id as the notes change, so the relays still routed stay connected. Its filters
  (`countsFilters`): what names the notes by "e" (replies, comments, reposts, reactions, zaps), the
  comments under them by "E", and an article's by "a" and "A". By the outbox model
  (`SubscriptionOptions.Outbox`: their authors' read relays, where it was seen) and not stored
  (`Stored = false`).
- `CompleteUntil`: once every relay answered (`CountsAnswered`), a note it asked for is complete until
  it stops being asked for, and is then asked only for what came after (`since`, less `margin`, 2
  min), as Amethyst does. Only notes whose author's relay list Ndk held: the read relays the outbox
  model adds later must be asked for everything.
- What Ndk holds of the notes just shown is read from it with the same filters, as for a thread
  (Ndk does not pass on again what relays resend), and goes through the spam filter again.
- What it brings (`CountsEventReceived`): notes to `Feed.ThreadNotesReceived`, reposts, reactions and
  zaps to the feed's interactions. Ndk passes an event on once, with the first subscription that
  brought it: a text note or a repost (kind 6) by the account or an author it follows goes to the
  feed (`NostrEventReceived`) as its own subscription would have sent it.
- Live, 7 notes on screen: the subscription went to the shared and account relays and to 13 relays
  the outbox model chose (the authors' inboxes among them); 74 of the 85 events naming the notes
  were strangers', held and not stored.

**Event Info** (`EventInfo.fs`). "Info" in a note's menu sets `Feed.Model.EventInfo`, and Home shows
`EventInfo.view` in the note's column or right of it (one at most, see Columns). It draws a note (the kinds a note card draws: notes, reposts, comments, articles,
highlights) with `Feed.noteCard` (kind and date in place of its buttons), and another event with a
card of what it says (`contentsCard`), except a list (`EventLists.isList`): the page it was opened
from, Settings or the list's own page, shows it as it reads. Then cards in the style of an author's page
(`Common.infoCard`): its ids with a QR code (for a replaceable or addressable event its naddr first,
which names its newest version, from `Event.addressOf`, with the QR code of the naddr; its nevent;
its note id for a note), its proof of work
in bits when it has a NIP-13 "nonce" tag (`FeedEvent.ProofOfWork`), and the app it was
published with when its NIP-89 "client" tag says (`clientOf`, read with `ClientTag.ofTags`: the
name, also after the date under a note, and the app's kind 31990 handler as an naddr when the tag
gives its address), its author, the
relays it was seen on and the signed event (its content when it has one, and its JSON; a repost's
real content, not the link its `FeedEvent` holds). Every value can be copied
(`copyableField`, `copyableBox` for each relay). Its relays come from
`NdkClient.seenOn`, like the thread's: App's `EventInfoShown` opens a subscription for the note's id
(`subscribeSeenOn`, ids prefixed "info-", its events dropped) so the relays that have it send it
again, and every relay snapshot adds the new ones through `Feed.EventInfoRelaysSeen`.
It is closed once every relay answered (`isOneShot`): a relay that answered will not send that
event again, and an open subscription takes one of the few each relay allows. `EventInfoClosed`
closes it sooner.
- Any event Ndk holds can be shown: `Feed.InspectEvent` (an event id) goes up to App as Home's
  `InspectEvent`, which finds it with `NdkClient.tryEvent` and sends `Feed.ViewEventInfo`. Nothing
  happens for an event Ndk does not hold. Ndk holds every event a relay sent that the spam filter
  accepted, whatever its kind. The thread's zaps, reposts and reactions and the author page's Events
  card use it.
- From a page of the menu (Settings, Bookmarks), App's `inspectInHome` (`showInHome` with `Feed.ViewEventInfo`)
  finds the event and opens Event Info with `openFrom`, in the page's column or right of it. Every
  list is an event and has an Info that opens it here: Settings' lists (`InspectList`: App shows
  the newest of that kind Ndk holds of the account, published from here or sent by a relay) and a
  list's own page.
- `contentsCard` says, by kind: a profile's fields; a reaction and the note it is for; a zap's
  amount, who paid, its comment and its note; what a deletion deletes; the relays of a list of
  message relays (kind 10050); how many public items a mute list or bookmarks hold, and whether
  they hold private ones; that a gift wrap is sealed. Other kinds say only that
  the app does not show them. `Feed.kindName` names kinds in words. The `Event` is read again from
  the `FeedEvent`'s JSON, once (`signedEvent`, a `ConditionalWeakTable` by the JSON string), which
  `ListPage` uses too.
- A note loaded from the store has no relays: the feed asks only for notes newer than the newest
  stored (`since`), so no relay sends it again unless something asks for it by id.

**Author page** (`Author.fs`). "View Author" in a note's menu, a click on a profile picture
(`Feed.ViewAuthor`) or on a mention in a note (`Feed.ViewMention`, with the relays an nprofile
names: Home sends them as `AuthorRelayHints` before `WatchAuthor`, and App keeps them in
`RelayHints`), then `Feed.OpenAuthor`, makes Home open an `AuthorPage` column (see Columns). It
shows the banner, the picture over its lower edge, name, NIP-05, about, whether they follow the
column's account, and under them its buttons, which wrap in a narrow column; the pictures of the
accounts they follow that it follows too (a click opens that account's page in its column or right
of it: `Author.OpenAuthor`), their public key, their nprofile
(with up to 3 of the relays they write to) and their relay list. At the bottom, "Events": their
profile and lists (replaceable events: kinds 0, 3 and 10000-19999), the latest Ndk holds of each
kind (`Author.PublishedEvent`), each with an Info: a follow list, relay list or list of media
servers (`EventLists.isList`) opens its own page (`Feed.ShowList`, see Lists' pages), the others
Event Info (`Feed.InspectEvent`).
- `Author.content` is the page without its title or ScrollViewer, with cards to put after the
  nprofile: Settings > Account shows the account's own with its secret key. The cards say "you"
  there (`Details.IsYou`). It also takes an `Author.Own`, what Settings adds to the account's page:
  buttons after "Notes" and "Articles", lines under the about and, while the profile is edited
  (`Author.Editing`), the form in place of the about and the profile as it will be, which the page
  draws.
- Buttons: "Notes" opens the list of the notes they posted (see below) in its column or right of it, and "Articles" that of
  their articles (NIP-23), on the account's own page too. "Feed" opens their home feed (`FeedPage`
  of them, `Author.ShowFeedOf`) where the click says, acting as the page's column, without adding
  them. It is disabled once the search ends without a follow list (`Author.followsNobody`): that
  feed would be empty. "Message" opens Messages in its column or right of it, on the account's room with them
  (`Author.MessageTo`, Home's `MessageTo`, App's `WriteTo`; see Private messages), and is
  disabled without the secret key. "Follow" or
  "Unfollow" changes the column's account's follow list (see Follows), and is disabled, with the reason
  (`Follows.whyNotEditable`), while it cannot change. Feed and Message are not on the account's own page.
- The profile comes from the feed's caches (`Feed.profileOf`). The rest (`Author.Details`) is read
  from Ndk's `tryUser` by `App.authorDetails`: the banner of the latest profile, the relay list and
  the follow list, compared with the column's account and whom it follows (its `Feed.AccountView`), and the events of the
  Events card, from `NdkClient.query` (the newest version of each kind, `Event.newestVersion`).
- App's `AuthorShown` (by column) opens a subscription for the author's latest profile, follow list, relay list
  and media server list (`subscribeAuthorPage`, ids prefixed "author-"). Only its profiles go on to
  the app: a follow list must not be taken for the account's on the account's own page. Every relay
  snapshot reads the details again and sends them when they changed (`Author.Details.same`).
  `Searching` ends at all-EOSE or after 10 s. `AuthorClosed` (the column closed) closes it. Missing
  profiles of shared follows are asked for with `Home.RequestProfile`.
- `Nostra.Profile.banner` reads the profile's "banner"; the decoder used to drop it.

**Lists' pages** (`ListPage.fs`). A list an author published, shown as it reads, in a column of its
own (`ListPage`): the accounts a follow list follows (newest first, with a filter, the ones the
column's account follows too marked "You follow"; a click opens their page), the relays of a relay
list with their use (a click opens the relay's page) or the servers of a list of media servers.
Its rows are Settings' (`EventLists`) without their buttons. Its title row has the kind of
list, an Info that opens Event Info for the event (`Feed.ViewEventInfo`) and its ✕, and under it whose
list it is (a click opens their page) and when they published it.
- Info on a list in an author page's Events sends `Feed.ShowList` (an event id), which goes up to
  App as Home's `ShowList`; App finds the event (`NdkClient.tryEvent`) and sends `Feed.ViewList`,
  which makes Home open it in the page's column or right of it (`Feed.OpenList`). From Settings > Account it goes through
  `Settings.ShowList` and App's `showInHome`, from Settings' column.
- The page shows the event it was opened with: a newer version that arrives later does not replace
  it. `followsOf`, `relaysOf` and `serversOf` read the event (a follow list once: reading keys is
  slow). Opening it asks for the profiles of the newest `ListPage.profilesWanted` (200) follows
  (`Feed.ProfilesWanted`): the others show their npub. Home asks a relay list's relays for their
  documents (`relaysShown`).
- Settings' lists are not opened here: Settings shows them, and their Info opens Event Info.

**Lists of notes** (`NoteList.fs`). A `NotesPage` column lists notes, newest first, drawn with the
feed's cards (`Feed.feedRowView`): an author's notes, replies and reposts included ("Notes" on their
page; `NostrService.noteListKinds`: kinds 1 and 6 for an author, 1 for the others), an author's
articles ("Articles" on their page, kind 30023), the notes tagged with a hashtag (a click on one
in a note: `Feed.ViewHashtag`, then `Feed.OpenHashtag`), or the notes a relay has, whoever posted
them ("Feed" on its page). Its `NoteSource` says which (`ByAuthor`, `ArticlesBy`, `WithHashtag`,
`OnRelay`, in `Types.fs`). A click on a note opens its thread in the list's column or right of it.
- An article is addressable (NIP-01): a newer version with the same "d" tag replaces it, and
  relays may keep the older ones. The list keeps each article (author and `Article.Identifier`)
  in its newest version. An article's card in the list is its head (see Articles).
- App's `NotesWanted` (by column, `NotesLoads`; `NotesClosed` closes it) asks once (`subscribeNoteList`, ids prefixed "notes-", its events only for
  the page) for `NoteList.pageSize` notes from each relay: the relays the app reads, and for an
  author (notes or articles) the ones they write to and those a pasted code named. A hashtag is asked for as a "t"
  tag, lowercase and as written: relays do not find a note that only writes it in its text.
  A relay's notes are asked of that relay alone (`NdkClient.subscribeOnly`), and shown as the relay
  sends them: the default spam rules accept what its subscription brings
  (`subscription.relay_feed`, ids prefixed "notes-relay-", `NdkClient.relayFeedPrefix`), and its
  stored notes are not judged again. The mute list still applies. An author's reposts
  go to the page as its notes do, and count for the note they share (`Feed.RepostReceived`).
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

**Articles page** (`ArticlesPage`, "Articles" in the sidebar, after Home; `NoteList.articlesView`).
The articles (NIP-23) the authors the account follows published, and those they reposted, newest
first: a list of notes (`NoteList.Model`, the account's session's `Articles`) of the source `FollowedArticles`,
in a column of Home's (see Columns). What its cards open goes in its column or right of it, through `FromArticles`.
- Asked of the relays the home feed reads (`subscribeFollowedArticles`, ids prefixed "notes-", by
  the authors of the account's follow list, `Account.Following`): their articles, and their generic
  reposts (NIP-18, kind 16) with a "k" tag of 30023, a page of each. Clients repost an article so
  (kind 6 is for text notes): 29 of 29 on nos.lol and relay.primal.net had "e", "p" and "k", 28
  an "a", and 23 held the article in their content.
- A generic repost is drawn as a repost (`Repost.isKind`): "X reposted", then the article's
  head. The article it holds, when its signature holds, goes to the feed's cache with the repost
  (`Feed.withHeldNote`, as for any repost); otherwise it is asked for by id, as a quote.
- Each article once (`FeedEvent.listKey`: its address, or the address its repost names): the
  newest of its versions and its reposts, so an article reposted after it was published shows as
  the repost. A repost without an "a" tag is told apart by its id.
- The page has a load of its own (`ArticlesLoad`, besides Home's `NotesLoad`); `toNoteList` gives a
  list's messages to the page that shows its source. It asks for the newest as its column opens
  (`followPages`) and each time it is chosen in the sidebar, keeping the older ones loaded, and again when the account's follow
  list arrives while it is open (at startup). Its stored
  notes (`storedNotesOf`) are the followed authors' articles and reposts of articles.
- Generic reposts are read nowhere else: the feed and threads ask for kind 6 only.

**Image viewer** (`ImageViewer.fs`). A click on a picture of a note (alone or in a gallery, in any
note card) sends `Feed.ViewImage` with the note's pictures, and Home shows it over the columns (`Viewer`).
Link preview cards still open the browser.
- App downloads the picture at its full size (`Home.LoadPicture`, `loadViewerPicture`,
  `NostrService.downloadPicture`, up to 50 MB) and decodes it off the UI thread (`ImageViewer.decode`,
  at most 8192 pixels on a side): the feed's pictures are made smaller to 1024 by
  `ScaledImageLoader`, too small to read text. With full-size pictures not displayed (see Pictures),
  it shows the loader's copy, the note's. Pictures loaded stay in the page's model while it is
  open; ◀ and ▶ go through the note's.
- `ZoomableImage` is a control of its own (a class, as Avalonia needs): the wheel zooms around the
  pointer, a drag moves the picture, a double click fits it or shows it at its own size. It
  starts fitted, never enlarged past its own size, and refits when resized until it is zoomed or
  moved. It draws the zoom level in its bottom right corner.
- The toolbar's −, +, Fit and 1:1 reach the control through `ZoomRequest`, a numbered request
  (like the feed's `ScrollToTopRequests`). The control ignores the request it was created with,
  so a request made for one picture does not apply to the next.

**Video player** (`VideoPlayer.fs`). A link to a video file (by its extension, `Content.isVideoUrl`:
.mp4, .webm, .mov, .m4v, .mkv, .ogv) is a `Content.VideoPart`, which a note draws as a card 200
high with a picture of it, a play button, the site and the file's name (`Feed.videoCard`). A click
sends `Feed.ViewVideo`, and Home shows it over the columns (`Viewer`). The video starts at once.
- The card's picture (`Feed.videoPicture`) follows the note pictures' choice in App settings > Content.
  It is the one the note's "imeta" names (`Content.previewOf`: its "image", else its "thumb"),
  or else a frame of the video (`PictureSource.videoFrame`, in the picture cache's `video-frames`
  folder). Few notes name one: 1 of 12 video notes in a sample of 1,100 notes from three relays.
  Not displayed, the card is dark and nothing is downloaded. The picture is drawn whole
  (`Stretch.Uniform`), between bars.
- `ScaledImageLoader` makes a frame (`VideoFrame.grab`) where it would download a picture
  (`LoadDataFromExternalAsync`), so frames are cached in memory and on disk as pictures are.
  `grab` opens the video in libvlc without its sound, two videos at a time, at most 640 on a side,
  and keeps the first frame whose mean brightness is 24 of 255 or more (a fade from black is
  darker), or else the brightest of the next 2 s; it gives up after 20 s. JPEG, about 12 KB. It
  downloads the start of the video, through range requests: a server that does not answer them
  gave no frame in a test.
- Played by libvlc through LibVLCSharp, its core package only: `LibVLCSharp.Avalonia` is built for
  Avalonia 11, and its `VideoView` is a native window that nothing can be drawn over and that does
  not clip. libvlc ships with the app on Windows (`VideoLAN.LibVLC.Windows`) and macOS
  (`VideoLAN.LibVLC.Mac`), referenced in the fsproj by the OS or runtime identifier; on Linux it is
  the system's. `Vlc.instance` loads it the first time a video plays, off the UI thread; without it
  the page says to install VLC.
- `VideoSurface` gets the frames through libvlc's video callbacks: libvlc decodes each frame (RV32)
  into memory of the app's, the display callback copies it aside, and one copy at a time is posted
  to the UI thread, into a `WriteableBitmap` the control draws fitted on black. The frames are asked
  at the video track's size (with its pixel aspect ratio, turned as libvlc's suggested size is, at
  most 1920 on a side): libvlc's suggestion alone can be off (a 320×176 video came as 320×194).
  The control keeps the callbacks alive while libvlc may call them.
- `VideoPlayerControl` (a class, like `ZoomableImage`) builds its own controls: the surface, a
  notice (loading, buffering, failure) and a bar (play/pause, time, seek bar, sound, volume). Its
  state stays out of the Elmish model, as its time changes four times a second: `VideoPlayer.Model`
  is the URL. It plays when attached and stops when detached; stopping and releasing the player run
  off the UI thread (`playerOps`), and the frames are freed after. Space, the arrows (5 s) and M
  work while it has the focus, which it takes when shown; the bar takes no focus.
- Never call libvlc from its event handlers: they post to the UI thread, and are dropped once the
  player is replaced (`IsCurrent`). Once a video ended, libvlc must open it again: playing or
  seeking then makes a new `Media` (with `:start-time=` to seek).
- The volume and whether the sound is off are kept for the next video, until the app closes.

**Pictures** (App settings > Content). Each kind of picture (`PictureKind`: profile pictures with
authors' banners, note pictures with custom emoji, link preview pictures with X posts' pictures, full-size pictures)
has a `PictureChoice`: `DoNotDisplay`, `Display` (downloaded each run, kept in memory) or
`DisplayAndCache` (kept on disk too). Profile pictures default to cached, the others to `Display`.
They are saved in settings.json (`SettingsStore`).
- `Settings.Model.Pictures` of App's `Model.AppSettings` holds them. A change (`ChoosePicture`) makes App save the file, tell
  Ndk whether to download profile pictures (`NdkClient.setProfilePictureDownloads`, also at
  `StartSession`, before relays connect) and send `Feed.PicturesChanged`.
- `Feed.Model.Pictures` is the copy the views draw from: every page view has the feed's model. Each
  `FeedRow` carries it (`sameRow` compares it, so a change redraws every note), and so do a note's
  `ContentClicks`. `Navigation.view` takes whether profile pictures are shown.
- Not displayed: a note's picture is a link (`plainLink`), a preview card has no picture, an author
  is the first letter of their name. `Feed.profileOf` gives every profile drawn with the picture it
  is shown with (`withPictureShown`): none, or, when not cached, no `PictureData` (the picture loads
  from its URL).
- Profile pictures are cached by Ndk, by author (Ndk's `images`); App reads them (`receiveProfile`)
  only when they are cached, and only the one at the profile's URL (`NdkClient.tryLoadImage`,
  `awaitImage`). A profile picture drawn from its URL is never cached: Ndk's file is the cached
  copy. A profile with a new picture drops the bytes of the old one (`CachedProfile.updateProfile`),
  and `ProfileImageFetched` carries its URL, so a late answer for an old picture is ignored.
  Banners are cached by the loader (`PictureCache.banners`), for a week.
- The loader's memory cache is keyed by source, so a picture whose choice changes between
  `Display` and `DisplayAndCache` is downloaded again.

**Spam rules in Settings** (App settings > Spam, `SpamRulesEditor.fs`). What judges what relays send
(Ndk's spam filter, see Spam rules) is the rules of spam-rules.cel (`SpamRulesFile`), written in CEL:
the user edits them here or in any editor.
- The default rules (the shipped file): a relay's feed accepted, then the accounts and their
  follows; notes and comments (kinds 1 and 1111) hidden when dated over 15 min ahead, with over 30
  mentions or 20 hashtags; what Search finds accepted; notes and comments with a link ("http") by
  an author none of the account's follows follows hidden (`author.followers < 1`): a stranger's
  note without one shows. The F# filter they replaced hid every stranger's note.
  `SpamRulesTests.fs` checks they read and judge so. A change to them changes the user's file only
  on its first run, or with "Restore defaults".
- `App.initWith` loads the file, before anything connects, and sets its rules
  (`NdkClient.setSpamRules`); a file with problems is not applied: the shipped rules are, and the
  tab says so in the warning color (`status`).
- The tab: the file's path (copyable), what applies, the text in a monospace box, checked as it is
  typed (`check`: `SpamRules.parse`, a millisecond or two), the problems under it in red (a click
  puts the caret at the place: `goTo`, the box found by its name), and Save (written and applied:
  App's `SaveSpamRules`, answered with `Loaded`; disabled with the reason while there are problems),
  Revert, "Reload from file" (`ReloadSpamRules`: read again and applied, for an edit made
  elsewhere: the file is not watched) and "Restore defaults" (the shipped text in the box). Applying
  rules makes Ndk judge the hidden events again: those accepted now arrive.
- "Reference" shows beside the box what conditions read (`SpamRules.variablesOf`, with types and
  descriptions) and what they can do (examples), and opens the language's definition.

**Open with** (App settings > Content, "Opening events", `Applications.fs`). Applications are pairs of
a name and a URI (`ExternalApp`, in `Types.fs`): an event opens in the browser at the URI followed
by its NIP-19 code, so ("njump.me", "https://njump.me/") opens https://njump.me/nevent1...
- The code (`Shareable.codeFor`, `NostrService.codeOf` for a `FeedEvent`): a profile's npub; the naddr of
  a replaceable event (kinds 3, 10000-19999: an empty "d") or an addressable one (30000-39999, its
  "d" read from the JSON); else the nevent, with its author, kind and two of its relays. A zap
  receipt's nevent names no author: its wallet service signed it.
- `Feed.openWithItem` is the "Open with" item, its applications under it (each with the URL as
  its tip; without any, a disabled line says where to add them), and `Feed.openWithMenu` a menu of
  it alone. Note cards have it last in their menu (wherever `Feed.noteCard` draws), and so do
  the thread's zaps, reposts and reactions, the notifications, and, from anywhere without a menu
  of their own, an author's page (their npub), Event Info and a list's page; on an author's page,
  each of their events. Private messages have none: they are not published.
- The applications are App's `Model.Config.Applications`, Settings' `Applications.Model` and
  `Feed.Model.Applications`, which rows carry (`FeedRow`, the thread's rows, notification cards):
  a change redraws them. Settings' `Save` goes to App, which writes config.json and answers
  `Saved` (the list shows then, the boxes cleared when what they hold was added) or `NotSaved`.
  A name is unique (case aside), a URI http(s); config.json's entries are read the same way. A
  site's address alone gets its "/" (https://njump.me is https://njump.me/), or the code would
  join the host.
- config.json ships with njump.me and jumble.social. Jumble's pages are /notes/<code> and
  /users/<code>, but it sends /nevent1..., /note1..., /naddr1... and /npub1..., /nprofile1... there
  (its `PageManager.tsx`), so its address alone works as the others'.

**Proof of work** (an account's Settings > Publishing). Each account has a number of bits (0 to
`ProofOfWork.maxBits`, 32) of NIP-13 proof of work for the events it publishes: notes, replies,
reposts, reactions and their deletions, its profile and its lists of media servers, follows and relays. The authorizations sent to media servers (kind
24242) get none.
- App keeps them by account (`Model.ProofOfWork`, `ProofOfWork.ofAccount`), saved in settings.json.
  `openSession` copies the account's into its Settings' `ProofOfWork`, which the card shows;
  `ProofOfWorkChanged` comes back through the `SettingsMsg` branch of update, which saves the file.
  It is disabled for an account without its secret key.
- The input is `Common.proofOfWorkInput` (a `NumericUpDown`), in Settings and in the compose box.
  It hears the values the view sets too, which are the model's already.
- `NostrService.signPublication` takes the bits; `Event.withProofOfWork` (in Nostra) adds the "nonce"
  tag `["nonce", n, bits]`, trying nonces on every core but one. Only the nonce changes between
  tries: what is hashed before and after it is serialized once. On 16 cores, 20 bits take ~0.1 s,
  24 bits 1-3 s; each bit doubles it.
- App's `publish` sends `MinePublication` when there are bits: it runs off the UI thread with a
  `CancellationTokenSource` (`Model.Mining`, a `Mining` each) and answers `PublicationMined`, which
  publishes the event. Home shows a line for each with a Cancel (`CancelMining`, then
  `StopMining`); a canceled note goes back to the compose box (its `onFailure`), and a canceled
  list says so in its author's Settings. Settings > Media says when its list is being computed.

**Client tag** (an account's Settings > Publishing). Each account's events say they were published
with the app, `["client", "Nostra"]` (NIP-89, `NostrService.clientName`; the app publishes no
handler information, kind 31990, so the tag has no address), unless the account left it out: NIP-89
asks apps to let users, as it tells everyone which app they use. The events that get proof of work
get it: notes, replies, comments, reposts, reactions, deletions, the profile and the lists. Private
messages do not (nor logins and media servers' authorizations).
- `signPublication`'s `namesClient` puts it with `ClientTag.replace` (in Nostra: the app's tag,
  last, or none), before the proof of work, which is of the whole event. A list published again
  keeps its other tags, but not the "client" tag of the app that published its previous version.
- App keeps the accounts that left it out (`Model.WithoutClientTag`, `ClientTagChoice`), saved in
  settings.json. `openSession` copies the account's choice into its Settings' `NamesClient`;
  `NamesClientChanged` comes back through the `SettingsMsg` branch of update, which saves the file.
- Its switch is drawn as the pictures' choices are (Settings' `switch`), disabled without the
  secret key: faded, the choice still shown (Fluent drew every disabled button alike).

**Media servers** (Settings > Media, `MediaServers.fs`). The Blossom servers the account uploads
its pictures and videos to, the default one first. The list is the account's kind 10063 event
(BUD-03) on its relays, not a setting of the app's: other clients go by the same list, and a server
needs no login, as each upload is signed (see Blossom).
- It works as the follow list does (`PublishedList`, see Follows): the event's tags and content as
  published, a change of its "server" tags that keeps the rest (`Blossom.withServers`). App fetches
  it with the account's profile (`fetchAccountMetadata`), and it comes as `ListReceived` (the event,
  from `NostrListReceived`: Ndk's stored one at `openSession`, then the relays'), which keeps the
  newest version only: relays may send older ones.
- `Searching` until every relay answered the account-metadata subscription (`AccountMetadataEnded`,
  at all-EOSE, by `NdkClient.subscriptionOwner`) or 10 s went by (`AccountListsSearchEnded`). The
  stored list shows meanwhile, and uploads use it, but it cannot change: the list published would
  replace the account's own, still on its way.
- Each change (Add, "Make default" puts a server first, ✕) is published at once (`ListChanged`,
  then Settings' `MediaServersChanged`, a `ReplaceableList` of kind 10063). App sends it to the
  app's enabled relays too, connected or not: Ndk keeps it, and sends it when they connect. What the
  relays did with it shows under the list (`DeliveryChanged`, from the deliveries of `mediaServersWhat`).
- Without the account's secret key, the list is shown and its buttons hidden.
- Its rows are `EventLists.serverRow`s, as a list's own page draws a list of media servers.
  "Info" beside the title shows the list's event in Event Info (see Event Info).
- **Pasting in the compose box.** Its `PastingFromClipboard` is handled by `ClipboardMedia.paste`:
  the box itself pastes nothing but text. `tryRead` takes the first picture or video among the files
  copied (a file manager also copies their paths as text), else text when there is some (pasted
  then, raised as a `TextInput` event), else a picture as copied (image/png, jpeg, gif, webp) or a
  bitmap, saved as PNG. At most 100 MB (`maxBytes`).
- **Attach and drops.** "Attach", left of "Preview", opens the desktop's file dialog
  (`ClipboardMedia.pick`, through `TopLevel.StorageProvider`: on Linux the file chooser portal)
  for pictures and videos (`fileType`: patterns in both cases, and MIME types), several at a time.
  It is disabled without the secret key. Files dropped on the compose box are uploaded too
  (`Home.acceptFileDrops`: `AllowDrop` is inherited, so the drag events start at the control under
  the pointer and bubble up to the compose box, which handles them even when handled). Only drags
  holding files are accepted, and `DraggingFiles` covers the box with `dropHint` meanwhile.
  `ClipboardMedia.attach` reads the files one after another: a file not a picture or video, a
  folder, or one over `maxBytes` (by its size, not read) gets a failure line with its name.
- Home's `MediaAdded` (with what to call it if it fails: a file's name, or `ClipboardMedia.pasted`)
  adds an `Upload` and sends `UploadMedia`; App's `uploadMedia` tries the
  servers in order (`Blossom.uploadToFirst`, off the UI thread) and answers `MediaUploaded`. The
  file's address goes at the end of the text, on a line of its own; a failure stays under the text,
  with its reason, until dismissed. "Send" waits for the uploads. A note or reply gives each
  uploaded file its text links to an `imeta` tag (`Publication`'s `media`, kept by `RestoreDraft`).

**Follows** (Settings > Follows, `Follows.fs`). The accounts the account follows: its follow list
(NIP-02, kind 3) on its relays, which makes the home feed and which other clients go by. Each row
has the author's picture, name and NIP-05 address (their npub without one), and their petname;
a click opens their page (`OpenAuthor`, from Settings' column through App's `openFrom`). The newest follows come first.
A filter finds authors by name, address, petname or key (the list is a `VirtualList`: it can
name thousands). The rows are `EventLists`', as a list's own page draws a follow list, with
Unfollow. "Info", beside "Broadcast", shows the list's event in Event Info.
- `Follows.Model`'s `List` keeps the list's tags and content as published: a `PublishedList.Model`,
  as every list of Settings' that the account publishes as an event of its own (follows, relays,
  message and search relays, media servers, its profile). A change adds or removes "p" tags
  (`Nostra.FollowList`) and keeps the rest: the relays and petnames of the others, tags of other
  kinds and the content (where old clients put their relays). The account's list comes as
  `ListReceived` (the event, from `NostrListReceived`: Ndk's stored one at `openSession`,
  then the relays'), which keeps the newest version only (`PublishedList.receive`, `AccountList.isNewer`: by `Event.replaces`, as relays judge, so of one second the lower id; a change made here has no id, `PublishedId`, until it is signed, and only a later version replaces it).
- `Searching` until every relay answered the account-metadata subscription or 10 s went by
  (`AccountMetadataEnded`, `AccountListsSearchEnded`). The stored list shows meanwhile, but cannot
  change: a newer one published by another client may still be on its way, and the list published
  would replace it, losing what was followed there. A stored list does not end the search.
- A change is dated by `PublishedList.change` (`Event.replacementTime`: whole seconds, a
  second after the version it replaces) and taken as published at once, so two quick changes
  cannot be dated the same second, which relays break by the lower id.
- `PublishedList` also draws what the lists' heads share, in Settings and on the Bookmarks page:
  `header` (the title with its count, Info, and Broadcast where the list has one), `addBox` (the
  box and its button, disabled with the reason while the list cannot change: `whyNotEditable`, the
  same words for every list), `blockedNote`, `statusText` (searching, published, or none), and
  `undoLine` ("Follow again", "Add again"). Each list's `Texts` say what it is.
- Changes: the box takes an npub, an nprofile (its first relay goes in the tag) or a hex key (an
  nsec is refused and cleared); Unfollow on each row, then "Follow again" for the author just
  unfollowed, which puts back their tags as they were; Follow and Unfollow on an author's page
  (`Home.ChangeFollow`; a new follow names one of their write relays). Following the author just
  unfollowed, from anywhere, puts back their old tags too.
- Each change is published at once (`ListChanged`, Settings' `FollowListChanged`, the publication
  `ReplaceableList` of kind 3), dated as the media servers' list is (`Event.replacementTime`), with the account's proof
  of work, to the app's enabled relays and the account's write relays. Ndk does not pass on what
  is published from here, so App also sends `NostrContactsReceived` with the new list: the feed
  subscribes again, and the account's `Following` (its `Feed.AccountView.Followed`, what author
  pages and badges show) follows it.
  Notes already in the feed stay.
- "Broadcast" sends the list as published, signed already (Ndk's newest kind 3 of the account),
  to the app's enabled relays and every relay of the account's relay list: relays that lost it or
  never had it get it. It needs no secret key. What the relays did with the list shows under the
  box (`DeliveryChanged`, from the deliveries of `followListWhat`).
- Without the secret key, the list is shown and can be broadcast; its buttons are hidden.

**Profile** (Settings > Account, `ProfileEditor.fs`). The account's profile (kind 0: NIP-01, NIP-24),
edited on its own page there. "Edit profile" and "Broadcast" follow "Notes" and "Articles"
(`ProfileEditor.own`, an `Author.Own`). Editing, the page draws the banner, picture, name and
NIP-05 as typed (a field that reads right), Cancel and Save take the buttons' place ("Notes" and
"Articles" are hidden, not left out), and a form takes the about's: display name, name, about,
picture, banner, NIP-05, lightning address (lud16) and website. A picture, banner or website must be an http(s) address, a NIP-05 or lightning
address name@domain (`Field.problemOf`); Save waits for them and for uploads.
- `ProfileEditor.Model` works as `Follows.Model` does: the content and tags as published, the
  stored profile then the relays' (`ProfileReceived`, from `NostrListReceived`: `openSession` sends
  Ndk's, and `initializeNostrClient` sends every profile of one of Ndk's accounts), the newest
  kept; it cannot change while `Searching` (ended with the lists by `accountListsSearched`).
- Save writes only the fields changed since editing began (`changes`, trimmed; a field left as it
  was stays as written), into the content as it is then (`Profile.Fields.withChanges`): an empty
  field is taken out, and the fields the form does not edit (other clients', lud06...) and the tags
  (NIP-39 "i"...) are kept. Dated by `Event.replacementTime`, it is published as a
  `ReplaceableList` of kind 0 with the account's proof of work, to the app's enabled relays and the
  account's write relays (Settings' `ProfileChanged`). App also sends `StoredProfileLoaded` with it
  (Ndk downloads the pictures of relays' profiles only, and the app then has its picture downloaded):
  the page, the sidebar and the feed draw it at once.
- "Upload", beside the picture and the banner, opens the file dialog for one picture
  (`ClipboardMedia.pickPicture`); App uploads it to the account's media servers as the compose box
  does (`uploadToMediaServers`, `UploadProfilePicture`) and its address goes in the box
  (`PictureUploaded`, with the upload's id: an address typed meanwhile wins). A file that is not a
  picture is refused.
- "Broadcast" sends Ndk's newest kind 0 of the account, signed already, to the app's enabled relays
  and every relay of its relay list; it needs no secret key. What the relays did shows under the
  about (`DeliveryChanged`, from the deliveries of `profileWhat`).
- Without the secret key, "Edit profile" is disabled with the reason.

**Mute list and bookmarks** (NIP-51; `PrivateList.fs`, `MuteEditor.fs`, `Bookmarks.fs`). Two of the
account's lists hold items privately: its mute list (kind 10000), in Settings > Muted, and its
bookmarks (kind 10003), on the Bookmarks page. Public items are the event's tags; private ones are
tags in its content, encrypted with NIP-44 for the account alone (`Nostra.PrivateItems`). What the
app adds is private; items another client made public stay public, marked "Public" (a public
bookmark is counted on the page).
- `PrivateList.Model` works as `Follows.Model` does (tags kept, the newest version, no change while
  `Searching`), with the private items as App read them (`Private`: `Read` tags, `Sealed` without
  the key, `Unreadable` with the reason: then the list does not change, so as not to lose them).
  `add` puts an item at the end (NIP-51), `remove` takes it out of both parts; a change is a
  `PrivateList.Change` (public tags, private tags, date).
- Fetched with the account's profile (`fetchAccountMetadata`), Ndk's stored ones sent at
  `openSession`, and an account's own from relays (`onEvent`), all as `NostrListReceived`, where App
  reads the private items with the account's key (`privateItemsOf`; NIP-04 content too, written again
  with NIP-44 at the next change). `followSecretKey` sends the stored ones again when the key is
  given: the same version, read now, replaces the sealed one (`PrivateList.receive`).
- A change is published by `publishPrivateList` (encrypted, `ReplaceableList` of its kind, with the
  account's proof of work) to the enabled shared relays and the account's write relays; deliveries
  show under the list (`muteListWhat`, `bookmarksWhat`). Info shows the event (`inspectAccountList`).
- App's `withAccounts` (which wraps `update`) gives the feed, for each account (`Feed.AccountView`),
  what its mute list hides (`Mutes`,
  `MuteEditor.mutes`), the notes and articles bookmarked (`Bookmarked`, `BookmarkList.Item`s) and why each list cannot change
  (`MuteBlocked`, `BookmarksBlocked`), computed once per version of each list (a
  `ConditionalWeakTable`). Every `FeedRow` carries the bookmarks among its notes, the reasons and the
  account, and `sameRow` compares them.
- A note card's menu has "Bookmark" or "Remove bookmark" (notes, kind 1, and articles: `Feed.acceptsBookmark`,
  `bookmarkItem`; its bookmark button too), "Mute author" (not on the
  account's own) and "Mute thread" (its root, `FeedEvent.Root`, or the note itself), disabled with
  the reason while the list cannot change. They go up as `Feed.BookmarkChanged`, `Feed.MuteWanted`,
  then Home's `ChangeBookmark` and `ChangeMute`. An author's page has Mute or Unmute (Home's
  `AccountLists.MuteBlocked` disables it).
- What is muted is hidden (`Mutes.hides`: the author, a "t" tag, a word written in any case, the
  thread; `Feed.isMuted` adds a repost of a muted note and never hides the account's own): from the
  feed and its new-notes count, a thread's replies (with the replies under them), lists of notes (an
  author's own page shows their notes: `Mutes.except`), Search (its status line counts them),
  notifications and the bell (`Notifications.shown`, `Mutes.hidesNotification`) and message
  requests from muted people only. Quoted notes still show.
- Settings > Muted (`MuteEditor`): sections People, Hashtags, Words and Threads (a `VirtualList`),
  newest first, each with Unmute; the box takes a word, a #hashtag or an npub, nprofile or hex key
  (an nsec is refused and cleared). People show their picture, name and address: `withAccounts` asks
  for the profiles of the newest 200 (`MuteEditor.authorsWanted`, `Feed.ProfilesWanted`) once for
  each version of the list, as their notes, hidden now, no longer bring them.
- The Bookmarks page: the notes and articles, newest bookmark first, drawn with the feed's cards
  (an article by its head, in the newest version the feed's cache holds), even when muted. Opening
  it (`Bookmarks.Opened`) asks for them (`NotesWanted`): App's `cacheNotes` and `cacheArticles` send
  those Ndk holds to the feed's cache, and ask for the others (ids prefixed "bookmarked-"; an
  article by its author and "d", on the relays its author writes to too,
  `fetchBookmarkedArticles`). What it opens goes in its column or right of it, through `FromBookmarks`. An article is
  bookmarked by its address ("a"): every version of it shows as bookmarked.

**Relays** (an account's Settings > Relays: its lists; App settings > Relays: the shared relays):
- "Your relays" (`AccountRelays.fs`): the account's relay list (NIP-65, kind 10002) on its relays.
  Other clients go by it: they read what it posts from its Write relays and send what mentions it
  to its Read relays. Ndk keeps them connected for the account (the `AccountRelay` reason) and
  sends the account's subscriptions there too. Each row (`EventLists.relayRow`, as a list's own
  page draws a relay list) has a status dot (the last relay snapshot's,
  `NdkClient.statusIn`), `Common.relayRow`, Read and Write toggles (a relay's only use cannot be
  turned off: it is removed instead) and ✕. Under the box, advice when no relay is Write or Read,
  or more than 4 are (NIP-65 advises 2 to 4). "Info", beside "Broadcast", shows the list's event.
- "Message relays" (`RelayTagList.fs`, with `RelayTagList.messageRelays`, what the section says): the
  relays the account receives private messages on (NIP-17, kind 10050), where others send it
  messages and where its copies of what it sends go (see Private messages). Rows are
  `EventLists.listedRelayRow`s with ✕; the box adds one as "Your
  relays"' does. Advice above 3 relays (NIP-17 advises 1 to 3). It works as `AccountRelays.Model`
  does (tags kept, newest version, no change while `Searching`), and each change is published at
  once (Settings' `MessageRelaysChanged`, a `ReplaceableList` of kind 10050, `messageRelaysWhat`)
  to the enabled shared relays, the account's write relays and the relays of the list before and
  after. App's `MessageRelaysListed` then asks for the account's gift wraps there. No Broadcast yet.
- "Search relays" (`RelayTagList.fs` too, with `RelayTagList.searchRelays`): the relays Search looks
  on for words (NIP-50), the account's kind 10007 list (NIP-51), as Amethyst publishes it. Fetched with
  the account's profile, it comes as `NostrListReceived` (`onEvent` sends every kind 10007) and works as
  the message relays do; a change is published to the enabled shared relays and the account's write
  relays (`SearchRelaysChanged`, `searchRelaysWhat`). Its rows have no status dot: the relays connect
  for a search only. A relay whose document (NIP-11) does not list NIP-50 is named under the box.
- "Shared relays" (`Relays.fs`): the configuration's "sharedRelays" (`AppConfig`), the same for every account.
  The app reads from them and publishes to them besides each account's relays. They can be turned
  off, not added or removed in the app (in config.json only): another relay goes in the account's list.
- `AccountRelays.Model` works as `Follows.Model` does: the tags and content as published, a change
  (`Nostra.RelayList`) changes the "r" tags and keeps the rest (and a relay's address as written),
  `ListReceived` (from `NostrListReceived`) keeps the newest version, and the list cannot change
  while `Searching` (App's `accountListsSearched` ends the searches of the account's lists).
- Changes: the box takes a host (wss:// is added) or a ws or wss address (`RelayList.parseUrl`);
  another scheme and a relay already listed are refused. Read and Write; ✕, then "Add again", which
  puts back its tag; "Add to your relays" and "Remove from your relays" on a relay's page
  (`Home.ChangeAccountRelay`), disabled with the reason while the list cannot change
  (`Home.AccountLists`, which also carries the follow list's).
- Each change is published at once (`ListChanged`, Settings' `RelayListChanged`, a `ReplaceableList`
  of kind 10002), with the account's proof of work, to the enabled shared relays and the relays of
  the list before and after the change: a relay taken out hears of it too. App also sends
  `NostrRelayListReceived` with the new list (the account's `Relays`, its nprofile). Ndk records the
  list it publishes, and its `reconcile` connects the relays added and closes the ones taken out
  that nothing else needs.
- "Broadcast" sends Ndk's newest kind 10002 of the account, signed already, to the enabled shared
  relays and the relays it names. It needs no secret key. Deliveries show under the box
  (`relayListWhat`).
- Without the secret key, each relay's use is shown as text and the list can be broadcast.

**Relays' pages** (`RelayPage.fs`). A click on a relay, wherever relays are listed (Settings >
Relays, its Info button too, an author's relay list, a thread's Relays tab, a note's Info page),
sends `Feed.ViewRelay`, and Home opens a `RelayPage` column (Settings' `OpenRelay` opens it from Settings' column).
It shows what the relay's information document (NIP-11) says: its icon, name, description and
badges (paid, login required, restricted writes), with a "Feed" button for the notes it has (see
Lists of notes) and "Add to your relays" or "Remove from your relays" (see Relays); its name, owner (their picture and name, which
open their page), contact, software and version; its address, web page and payments page, and how the
app gets on with it when it is one of the shared relays, its use when it is in the account's relay list, and who logged in on it (NIP-42: "Logged in", from the store's `relayLogins`); its NIPs (each opens
its text on GitHub); its limitations, fees and policies; and the document's JSON.
- A value that is a link opens in the browser, and an email address (as written, or a "mailto:"
  link, as relays give their contact) opens the mail client with it (`mailto:`, through the shell).
- App asks every relay shown for its document, once (`askRelayDocuments`, which wraps `update` like
  `saveAccounts`): the relays of Settings, and those of Home's pages (`Home.relaysShown`). The answer
  is `RelayDocumentFetched`. Home's `WatchRelay` (`RelayShown`) asks again after a failure, and asks
  for the owner's profile, as does a document that arrives while its page is open.
- `RelayInformation.parse` is lenient: relays send numbers as text, nulls, empty strings and keys
  of their own. A limitation is a `Number`, a `Flag` or `Text`.
- A relay without an icon in its document shows a letter: the site's favicon is not tried.
- "Subscriptions": what the app asks of the relay now, from the store's `relaySubscriptions` (so
  up to a second late). Each subscription shows what it is for (`subscriptionPurpose`), its id, whom
  it is for (and when the outbox model sent it there: "sent here as a relay the authors it asks
  about use", with its part of the filters only), a label for its progress (Sending until EOSE,
  Live, Logging in while it waits for a
  login, or Closed with the relay's reason),
  each filter's fields in words (a few accounts by name, or how many) and, on "Show request"
  (`ShownRequests`, `ToggleRequest`), the REQ the relay got as JSON, to copy. The description gives
  the relay's `max_subscriptions` when its document states one. The filters in words, the progress
  badge, whom it is for and the JSON box are `SubscriptionViews`', which the traffic panel draws too.
- At the bottom, "Notices and errors": the latest 20 things the relay told the app or that went
  wrong with it, since the app started (`RelayLogEntry`, in the store's `RelayLogs`): its NOTICEs, the
  subscriptions it ended with a reason (CLOSED; an empty CLOSED answering the app's CLOSE is not
  kept), the notes it refused (OK false, or it could not be reached to take them), the failed
  connections and the failed logins (`LogLoginFailed`). The handlers in `App.initializeNostrClient`
  send `RelayLogged`; a failed connection is found in the relay snapshot, when a relay's status
  turns to `Failed` (`Model.RelayStatuses` holds the last snapshot's), and a failed login when a
  snapshot first has it (the store's `relayLogins` holds the last snapshot's).

**Relay traffic** (`TrafficPanel.fs`). A panel at the bottom of the window, under the pages and
right of the sidebar, so the app stays usable over it: what the app sends to its relays and what
they answer, as it goes, from `RelayTraffic`. A click on the sidebar's summary of the relays opens
and closes it (`Navigation.RelayTrafficToggled`, App's `TrafficMsg`); so does its ✕. Its top edge
resizes it (up to 80% of the window, `Resize`, as the compose box's bar does).
- On the left, the relays (those Ndk holds and those the log names, connected first) with their
  status dot, the subscriptions they get now and the messages recorded; a click shows that relay's
  traffic alone (`ChooseRelay`).
- "Log": an entry a line (time, ↑ sent or ↓ received, the message as relays name it, the relay,
  what it says), the newest at the bottom, following what comes while it shows the bottom. A click
  expands it (`ToggleEntry`): a REQ's purpose, owner, filters in words (`SubscriptionViews`), its
  answer (EOSE or CLOSED: when, after how long, how many events) and its JSON; an EVENT sent and
  the relay's OK; a batch of received EVENTs by kind, its newest events each with an Info (Event
  Info, `InspectEvent`: the event itself, which Ndk may not hold); the relay opens its page. A box
  finds entries by what they say or the ids they name, and chips hide kinds of messages
  (`Category`: subscriptions, received events, publishing, logins, connections). "Pause" stops
  reading the log, which still records.
- "Subscriptions": what each relay gets now, from the store's `relaySubscriptions` (the last relay
  snapshot's), by subscription: on how many relays and their progress; expanded, the relays (each
  colored by its progress, opening its page) grouped by the filters they got, as the outbox model
  gives each its part.
- App keeps `Model.Traffic`. While the panel is open and not paused, MainWindow's subscription
  ("relay-traffic") looks at the recorder's version every 300 ms on the UI thread and sends
  `TrafficPanel.Read` when it changed. Closed, the panel is not drawn: its place in the content's
  grid stays, empty.
- The log's rows are a `VirtualList`. `rowsOf` keeps the rows of the last render while the entries,
  filters and expanded entries are the same (`lastRows`): the list then skips them.

**Search** (`Search.fs`). `Search.parse` reads what is pasted: an npub, nprofile, note, nevent or
naddr (alone, after `nostr:`, or in a link), a hex public key or a NIP-05 address; other text is
words to search for (`Words`). An nsec is refused and cleared from the box. Search finds nothing
itself: `Find` makes App open the page, or search.
- A profile opens its author page (`Feed.ViewAuthor`), and so does an naddr of kind 0. A NIP-05
  address (`Nip05.parse`: "foo@bar" is words, as its domain has no dot) is resolved first (`Nip05Resolved`).
- A note or an naddr's event opens as a thread (`Feed.ViewThread`), from Ndk's store when it is
  there. Otherwise App's `Lookup` asks once (`subscribeLookup`, ids prefixed "lookup-", its events
  only for the lookup): the relays the app reads, the ones the code names and the author's write
  relays. Found: `LookupEventReceived`. Not found at all-EOSE or after 15 s: `LookupEnded`.
- The relays the code named are kept in App's `RelayHints`, by the hex of the note id or public
  key: `ThreadShown` and `AuthorShown` subscribe on them too.
- What Search opens shows even without an account: in a column beside the welcome screen.
- Words are searched for in notes (kind 1) and profiles (kind 0) with NIP-50 (`subscribeSearch`, ids
  prefixed "search-", 50 notes and 20 profiles from each relay, `subscribeOnly`: those relays alone),
  on the account's search relays (Settings > Relays), or the configuration's while it lists none (`AppConfig`).
  App keeps the subscription in `WordsSearch`; its notes come as `SearchNoteFound` (cached through
  `Feed.ThreadNotesReceived`) and its profiles as `SearchPersonFound` (to the store too, and with
  the newest profile Ndk holds when a relay sent an older one, and its date). Ended at all-EOSE or
  after 15 s (`WordsSearchEnded`).
- `Search.Found` keeps everything found, by id and by key; the page shows it newest first (people by
  their profile's date) and each text once (`notesShown`, `peopleShown`): of the notes that say the
  same, spaces, line breaks and case aside (`sameText`), and of the people whose profiles do (names,
  about, picture, NIP-05: `profileSays`; an empty profile is no copy), only the newest. Bots post a
  text again and again: 64 of the 147 notes three relays found for "nostr client" were one bot's.
  The status line says how many repeats were left out.
  Notes and People are tabs: notes drawn with the feed's cards (what they open goes through
  App's `FromSearch`, in Search's column or right of it), people as the rows of a follow list. "Search relays…"
  opens Settings > Relays, from Search's column.

**Notifications** (`Notifications.fs`). What others did that concerns an account (each its own
page, in its session), each an
event of someone else's that tags it ("p"), read by `NostrService.notificationOf`: replies (NIP-10;
"Replied to your note", or "in a thread you are in" when the note it answers is someone else's;
"your article" or "your comment" when it is about one, for reactions and zaps too),
comments (NIP-22), quotes (a "q" tag naming the account as the author, or no author), mentions (a
note that tags it without replying or quoting), reposts (NIP-18, kind 6: of the account's note,
the author of the note the content holds, else the last "p" tag; `Reposted`, "reposted your
note", drawn as a reaction is, with the feed's repost icon and green, `Feed.repostColor`),
reactions (only when the last "p" tag is the
account, as NIP-25 says: reactions copy the reacted note's other "p" tags), zaps (the receipt's "p"
is who was paid; a zap of the profile has no note) and NIP-04 direct messages (kind 4), which the
app does not read: the card points to Messages. Private messages (NIP-17) are not notifications:
they have a page of their own (see Private messages). Generic reposts (kind 16, as of
an article) are not notifications: only the Articles page reads them.
The default spam rules do not judge reposts, reactions or zaps (they are for notes and comments):
those of authors the account does not follow notify too.
- `openSession` opens `subscribeNotifications` (ids prefixed "notifications-", a limit for each
  group of kinds so reactions leave room for replies; kept until Ndk removes the account). NIP-04
  messages come with the gift wraps, in a subscription of their own ("messages-", see Private
  messages): a relay that wants a login (NIP-42) refuses the whole request with CLOSED
  "auth-required:", and asked with the rest, the public notifications were lost with them when
  Ndk could not log in. `openSession` also reads
  what Ndk stored (`storedNotifications`, off the UI thread, once Ndk has the account
  (`NdkClient.awaitAccount`): the spam filter trusts the accounts and whom they follow). Stored
  ones go through `NdkClient.accepted`.
- Ndk passes an event on once, with the first subscription that brought it, so `onEvent` checks
  every event (`mayNotify`, then `notificationOf` for each of `NdkClient.accounts`), whatever
  subscription brought it: a reply in the feed or a thread is a notification too
  (`NotificationReceived`). What Search or a relay's feed brought skipped the spam filter
  (`NdkClient.isUncurated`): it notifies only if `NdkClient.accepted` takes it, or a stranger's
  spam that tags the account would come through. The notifications subscription's notes and
  reposts go to no feed; its reposts, reactions and zaps count for their notes as anywhere.
- `receiveNotifications` sends the notes among them to `Feed.ThreadNotesReceived` (the page draws
  them with `Feed.noteCard`, from the feed's cache) and asks for the profiles of who did them
  (`Feed.ProfilesWanted`). The notes they are about are wanted once (`NotesWanted`), batched
  (`QueueNotifiedNotes`), taken from Ndk or fetched (`fetchNotifiedNotes`, ids prefixed "notified-",
  for the feed's cache only). The newest `Notifications.limit` (300) are kept.
- New: dated after the account last looked (`NotificationsSeen.At`), or less than a margin before
  it (1 h, as relays deliver late) and not among those it
  saw then (`Ids`, which also keeps a future-dated one from staying new). Never looked: all new.
- Opening its column (`Opened`, from App's `followPages`) and closing it (`Left`: what came
  while it was open) mark them seen, saved in `notifications.json`.
  `SeenBefore` keeps the earlier time: the page tints and dots the ones new since then.
- The bell (`Navigation.view`'s `unread`) is amber, with a red count (99+ above 99), while any are
  new, and not while its column is open. Each account has its bell, among its pages, and while
  collapsed its count beside its name.
- A note card's messages go through App's `FromNotifications`: Home opens what they open (a
  thread, an author's page, a picture...) in the Notifications column or right of it (see Columns). A
  click on a reaction or zap
  opens the note's thread (`ShowNote`), once the note is loaded; a click on a profile picture opens the
  author's page.

**Private messages** (`Messages.fs`, NIP-17; see Private messages under Nostra). The Messages page
lists the account's chats as cards (`chatCard`), the newest first: the people's picture (a "+N"
on it for a group), their names, "N unread" and how old the newest message is, the newest message
as plain text and how many there are. A click opens the chat in place of the list (`Open`); the
"← Back" of the column's head (`columnHeaderWithBack`) goes back to the list (`CloseRoom`); the list stays drawn, hidden, so it keeps its scroll
position. Messages chosen in the sidebar while its column is closed opens on the list (App's
`PageChosen` sends `CloseRoom`); while it is open, it scrolls into view as it is, on
the chat shown before. A chat shows its people (a click opens their page), its messages as bubbles
(the account's on the right, in a deep blue that links read on), under each day's date, and the
box to write in (Enter sends, Shift+Enter is a new line, handled on the tunnel phase). The list of
a chat stays at its bottom as messages come, unless scrolled up; it draws the newest `pageSize`
(200), and "Show earlier messages" more. A file message (kind 15) shows as a line saying the app
does not open files yet. Without message relays of its own, a card over the list offers to set
them up.
- A message's content is drawn as a note's (`Feed.contentView`: Markdown, mentions by name,
  hashtags, links and their cards, pictures, videos, quoted notes as cards), by the feed's own
  renderer. What it opens goes through App's `FromMessages` (`openFrom`), in Messages' column or
  right of it. What it needs is asked for as messages arrive or are sent (`Feed.wantedBy`:
  the profiles it mentions, the notes it quotes, its link previews). Its text cannot be selected:
  a right-click has "Copy text". The room list shows the newest message as plain text
  (`Feed.plainText`: no Markdown, mentions by name, a quoted note in words).
- Tabs: "Chats", the rooms the account wrote in or opened here, those with someone it follows,
  and its notes to itself (`isChat`); "Requests", the others, where strangers' messages and spam go.
  Answering one makes it a chat.
- Starting a room: the box above the tabs (as wide as the column, up to 420) takes npubs, nprofiles, hex keys and NIP-05 addresses,
  several for a group (`parseMembers`, at most `maxRoomSize`, 10; an nsec is refused and cleared). A name, or
  the start of an address, lists under the box up to `maxSuggested` (6) people the app knows
  (`suggestionsFor`: `Feed.knownProfiles`, matched as mentions are, by name or NIP-05 address);
  the arrows move the choice, Enter, Tab or a click picks one, shown above the box with an ×
  (`Picked`). Enter with nothing listed starts the room (`StartRoom`). A whole address is not
  listed (`typedName`): anyone can write any address in their profile. It is looked up as the
  room starts (`ResolveAddresses`, App's `lookupNip05`, answered with `AddressResolved`), and the
  room opens once every address names a key; a failure shows under the box. Typing again
  forgets the lookup. Without the secret key the box and Start are disabled, with the reason,
  and so is the card's "Set up message relays" (Settings could not change the list): no message
  could be sealed.
- Unread: someone else's message dated after both `MessagesRead.Since` (when the app first opened
  the account's messages: older ones count as read) and the room's time in `MessagesRead.Rooms`. The
  room shown is read up to its newest message while its column is open (`markRead`), saved in
  `messages.json`. The sidebar's envelope is amber with a red count of
  the unread messages of chats; requests are counted on their tab only.
- Receiving: `openSession` opens `subscribeMessages` (ids prefixed "messages-", 500 gift wraps
  tagging the account and 50 NIP-04 messages, kept until Ndk removes the account), on the app's and
  the account's relays and on its message relays (kind 10050), named as Ndk knows them then;
  `followMessageRelays` makes it again with the same id when that list changes. Inbox relays
  usually want a login first (Ndk logs in, see Logins). `onEvent` sends every gift wrap that tags an
  account as `GiftWrapReceived`, whatever subscription brought it; App opens it off the UI thread
  with the account's key (`openGiftWraps`) and answers `ChatMessagesOpened`. `openSession` also
  opens the gift wraps Ndk stored (`storedMessages`). Without the key, they are counted as sealed
  (`Unopened`), and opened when the key is given (`followSecretKey`). A gift wrap whose seal is
  not by the rumor's author is dropped (`GiftWrap.unwrap`).
- Sending (`sendMessage`, from the page's `SendMessage`): the kind 14 rumor is shown at once
  (`Messages.Sent`), then sealed for each member, the account included, and each gift wrap sent with
  `NdkClient.publishTo` to that member's message relays only (`deliverMessage`): the account's from
  Settings' list, the others' the newest Ndk holds (`messageRelaysOf`). Relays not known yet are asked
  for (`searchMessageRelays`, `fetchMessageRelays`, ids prefixed "message-relays-", of the app's and the
  account's relays and of the members' write relays); the message waits for them in
  `PendingMessages`, until all-EOSE or 8 s (`MessageRelaysSearched`). A member without the list gets
  nothing: NIP-17 sends nowhere else. `MessageWraps` follows each gift wrap's answers
  (`PublishResult`): `Delivered` once a relay took it, `NotDelivered` once all refused it, shown
  under the bubble ("Sent", "Not delivered to Carol" with the reasons on hover).
- Sending needs the account's secret key and its own message relays (`whyCannotMessage`): without
  them no one could answer, and the account's other clients would not have the copy. Without the
  list the page offers to set it up (Settings > Relays). A room where no one else has message
  relays says so in place of the box.
- The page asks for the message relays of a room's people when it opens (`RelaysWanted`), and Home's
  feed for their profiles (`Feed.ProfilesWanted`). `MessageRelaysReceived` (any kind 10050 a relay
  sends) keeps the page's `Relays` up to date, and Settings' list for the account's own.

**Child module pattern.** Each view module has `Model`, `Msg`, `ExternalMsg`, `init` and
`update : Msg -> Model -> Model * ExternalMsg` (`Messages.update` gives a list of them). App wraps child messages (`HomeMsg`, ...) and reacts
to their `ExternalMsg` in `handleXExternal`. Children never issue commands; App does.

**Event flow.**
1. Ndk calls back on its own thread.
2. `App.initializeNostrClient` turns the event (with its subscription id and owner) into an App
   `Msg` with `classifyEvent`: `NostrEventReceived (owner, note)`, `NostrProfileReceived`,
   `NostrContactsReceived` and `NostrRelayListReceived` (each with `NostrListReceived`, the whole
   event, for Settings > Follows and Relays; so does an account's own profile, for its editor). Reposts, reactions, deletions, zaps and the notes of a
   thread subscription go straight to the feed's messages. Before that, an event that tells the
   account something also becomes `NotificationReceived` (see Notifications), a gift wrap for an
   account `GiftWrapReceived` and a list of message relays `MessageRelaysReceived` (see Private
   messages). A profile, follow list
   or relay list older than the one Ndk keeps for its author is dropped (`NdkClient.isNewestOf`):
   Ndk passes it on all the same, as a new event.
3. `MainWindow` posts every dispatch to the UI thread with `Dispatcher.UIThread.Post`.

**Account startup ("metadata first").**
0. `App.init` loads the saved accounts into Navigation (`withSavedAccounts`), and Home opens a
   column on the first account's feed. Without any, Home shows a welcome screen in its column
   (`WelcomePage`), with the form to add one (`Navigation.addAccountForm`, which the sidebar's
   "+ Add account" shows too, both bound to the same text): an nsec, an npub, an nprofile, a hex
   public key or a NIP-05 address. An address is looked up first
   (`LookUpAccount`, App's `lookupNip05`, answered with `AccountAddressResolved`, ignored once
   the text changed) and adds a read-only account (`AccountAdded`: its session opens).
1. `StartSession` (sent once Ndk is attached) connects the relays and opens every account's
   session (`openSession`, see Multiple accounts), which runs `NdkClient.addAccount`,
   `setSigner` and `fetchAccountMetadata`, then sends the stored profile, contacts, relay list,
   media servers, message relays and search relays, and opens its private messages (see Private
   messages). Then it opens the feeds the columns show (`openFeed`).
2. When an account's contacts arrive, `NostrContactsReceived` keeps them (`Account.Following`)
   and fills its feed again while a column shows it (`startFeed`: the stored notes, and
   `subscribeMetadataOnly` for the authors Ndk lacks metadata of, the `FeedLoad`'s `Metadata`).
   Another author's feed is filled the same way from the list Ndk holds. It also asks for the
   account's follows' follow lists (`fetchFollowLists`, ids prefixed "follows-", once per author
   and account: the session's `FollowListsAsked`), which Ndk keeps for the web of trust; the app
   drops them.
3. Its EOSE (`MetadataEoseReceived`, matched to its `FeedLoad`) starts `subscribeEventsOnly` for
   the notes and reposts (kinds 1 and 6), at once when Ndk holds every author's profile and relay
   list. Each feed has one such subscription (`FeedLoad.Notes`, through `subscribeFeedNotes`): a
   follow list arriving later (the stored one at startup, then a newer one from a relay) closes
   the ones made before, and the metadata subscription still pending for the earlier list. Both
   stayed open before, and relays sent every note twice.
4. Missing notes and profiles are batched: `QueueNoteFetches` and `QueueProfileFetches`, then the
   `FetchQueued*` messages after 300 ms.

**Multiple accounts.** Every account is live at once: there is no account shown, nothing switches.
- Each account has a session (App's `Session`, in `Model.Sessions` by its key's hex; `sessionOf`,
  `withSession`, `mapSession`), opened once by `openSession` (at `StartSession`, or as it is added)
  and kept while the app runs: its Notifications, Messages, Bookmarks, Articles (and its load),
  Search (with its `Lookup` and `WordsSearch`), Settings (its own tabs), its subscription of gift
  wraps and the follow lists asked for its web of trust. The messages of its pages name it
  (`NotificationsMsg (account, msg)`, `MessagesMsg`, `BookmarksMsg`, `ArticlesMsg`, `SearchMsg`,
  `SettingsMsg`, and `FromNotifications`... for what their cards open), and so do the handlers
  (`handleSettingsExternal account`...). What is the app's (`AppSettingsMsg`,
  `handleAppSettingsExternal`) is in `Model.AppSettings`. An account's events (`NostrListReceived`
  by its author, `NotificationReceived`, `GiftWrapReceived`, `AccountMetadataEnded` by the
  subscription's owner) go to its session. Removing an account is not done yet.
- Ndk holds every account (`NdkClient.addAccount`), with its own subscriptions (metadata,
  notifications, own reactions, messages), and logs in (NIP-42) as each with its key
  (`NdkClient.setSigner`, at `openSession`); `followSecretKey` (which wraps `update` like
  `saveAccounts`) tells it when an account is given its key or stripped of it, and opens its
  messages and reads its lists' private items again.
- What is published is signed as the account the action names (`publish model account`,
  `deleteReactions`, `publishPrivateList`, `uploadToMediaServers`): its key, its proof of work and
  its client tag. Each `Delivery` names its author, whose Settings shows what came of it.
- Accounts without a secret key are read-only. Every action that needs the key stays where it
  is, disabled, with `Common.noSecretKey`'s reason on hover (`Common.blockedBy`): the note cards'
  actions (for the account the card acts as), the compose button (when no account has its key),
  an author page's Message, Follow and Mute, the Messages page's Start, Edit profile. Settings'
  lists disable their boxes, with the reason in a note, and hide their rows' buttons, as they do
  while `Searching`.
- `App.update` wraps the real update (`updateModel`) with `saveAccounts`: when an update changes
  what is saved (an account added, given or stripped of its key, the account the compose box
  wrote as), the file is rewritten.
  Secret keys are saved as nsec without encryption, by the user's choice for now (NIP-49 is the
  likely next step). Open gaps are listed in `Nostra.Desktop/multi-account-gaps.md`.

**Acting as an account.** What is done in a column is done as its account; a card can be set to
act as another, and the compose box names the account it writes as.
- A column's `Acting` (`Feed.Actor`: `Account`, and `OnBehalfOf`, the cards set to another account
  by the hex of their note's id) is handed to its views as a feed focused on it
  (`Feed.actingAs column.Acting model.Feed`, compared by reference: the column keeps the instance).
  `Feed.acting` is the column's account, `Feed.actingFor note` a card's. Every account the cards
  can act as is a `Feed.AccountView` in `Feed.Model.Accounts`, in the sidebar's order (App's
  `withAccounts`, which wraps `update`): its name, picture, whether it has its key, what its mute
  list hides, its bookmarks, why its lists cannot change, whom it follows (`Followed`) and its
  color, each computed once per version of its list (`ConditionalWeakTable`s). `Feed.mutes`,
  `canPublish` and `exceptMuted` read the acting account's.
- A card's actions carry the account they are done as (`ReplyRequested (account, note)`,
  `RepostRequested`, `QuoteRequested`, `ReactRequested`, `UnreactRequested`,
  `BookmarkRequested`, `MuteRequested`), and so do Home's messages to App (`PublishNote`,
  `PublishReply`, `React`, `Unreact`, `Repost`, `ChangeBookmark`, `ChangeMute`, `ChangeFollow`,
  `ChangeAccountRelay`, `MessageTo`, `UploadMedia`). An author's or a relay's page acts as its
  column's account (`Home.AccountLists` of that account, App's `listsOf`).
- "On behalf of", in a card's menu after the opening items (`Feed.onBehalfOfItem`, shown with two
  accounts or more), lists the column's account first ("this column's"), then the others, read
  only ones marked, the acting one checked. One chosen (`Feed.ActAs`, Home's `ActingChanged`) sets
  the card in the column's `OnBehalfOf` until the column's account is chosen again; the card is
  then framed in that account's color (2 px, always as thick), and all it does is done as it.
- Colors: `Colors.accountColorAt index key`, by the account's place in the sidebar: the first
  eight get hues far apart (two keys can give close hues, `Colors.accountColor`, which the
  others get). The sidebar's line on an account's left, a column head's line and picture, a
  card set to the account and the compose box writing as it share it.
- The compose box writes as `Home.Model.ComposeAs`: "As" and a button with the account's picture
  and name, whose popup lists the accounts (`composeAsChoice`; those without their key disabled
  with the reason). It starts with the account it wrote as last (saved as the accounts file's
  `Current`), or the first with its key (`Home.composeAccount`). Reply and Quote set it to the
  card's account. The proof of work, the uploads and the publication follow it.
- A feed (`FeedPage feedOf`) lists the notes of `feedOf` and whom they follow; acting as the
  column's account, it may be any author's ("Feed" on their page opens theirs).

**Gotchas.**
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
- A feed row is drawn again only when it changes (`Feed.sameRow`): what changes with time alone,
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
- In a list expression, one explicit yield (`yield`, or `for x in xs -> ...`) turns off the
  implicit yields of the other lines, which are then dropped with warning FS3221 only. Write
  `for x in xs do ...` beside other elements.
- A control given the same property twice (`Attrs.caption @ [ TextBlock.foreground Colors.error ]`:
  `caption` and `tinyText` have a foreground) gets the last when it is created, but a later render's
  patch kept the first: a red error turned grey. Give such a line its font size, not the style.

## Packages and releases (`Nostra.Desktop/Packaging/`, `.github/workflows/`)

- Each part of the repository is released by tags of its own, at the version the tag names, so
  the parts' versions and releases are independent:
  - `lib-v1.2.3`: the libraries' NuGet packages, Nostra and Nostra.CSharp (`nuget-publish.yml`).
    The tags `v0.0.1` to `v0.0.7` were theirs.
  - `desktop-v1.2.3`: the desktop app (`release-desktop.yml`).
  - A new part that gets releases (the relay, Ndk's package) needs a prefix of its own, and its
    workflow must refuse the others' tags.
- A tag `desktop-v1.2.3` (or `desktop-v1.2.3-rc.1`, a pre-release) pushed on a commit of master
  releases the desktop app. `release-desktop.yml` does it:
  - It checks that the tag is the app's, that it is on master and that its version is well formed
    (`check_version`).
  - Each system's job makes its packages.
  - The last job makes the GitHub release, "Nostra Desktop 1.2.3": the packages, `SHA256SUMS`,
    `Packaging/release-notes.md` (how to install) and the notes GitHub generates.
  - The generated notes start at the app's previous release, or for a release, at the release
    before (`--notes-start-tag`): GitHub would start at the repository's latest release, which
    may be another part's. A release is the repository's "Latest" (`/releases/latest`); a
    pre-release is not.
  - A PR that changes the packaging, the icons or the workflow makes the packages without a
    release (version `0.0.0-ci.N`), as a manual run does.
- The scripts make the packages into `dist/` (or `DIST`), from a self-contained `dotnet publish`
  (`common.sh`'s `publish`, with the tag's version as `Version`):
  - `package-linux.sh <version> [rid]`: a .deb and an AppImage.
  - `package-windows.sh <version> [rid]`: one .exe.
  - `package-macos.sh <version> <rid>`: a .dmg for osx-arm64 or osx-x64.
- The scripts run on Linux too. The Windows exe cross-builds with its icon. The macOS script stops
  at the .app: hdiutil and codesign are macOS's. On NixOS:
  - `dpkg-deb` comes from `nix build --inputs-from . nixpkgs#dpkg`.
  - The appimagetool the script downloads runs as it is.
  - The AppImage runs with `appimage-run`. Set `XDG_DATA_HOME` to a temp folder to keep the
    user's accounts out of it.
- Linux:
  - The app is in `/usr/lib/nostra`, and `/usr/bin/nostra` is a symlink to it. The .NET host
    finds the app's files through the symlink.
  - The packages install `nostra.desktop` and the hicolor icons.
  - The .deb depends on the libraries that the .NET runtime and Avalonia's X11 backend load. It
    lists ICU and OpenSSL under each name the distributions give them. It recommends libvlc5 and
    vlc-plugin-base: libvlc is the system's.
  - The AppImage's `AppRun` starts the app. appimagetool is downloaded (`APPIMAGETOOL` names
    another) and runs without FUSE.
- Windows:
  - The exe is one compressed file (`PublishSingleFile`, `IncludeAllContentForSelfExtract`).
    libvlc's plugins must be files of their own, so the first start unpacks everything into
    `%TEMP%\.net`.
  - The fsproj keeps only the target architecture's libvlc: the package adds all three.
  - Publishing leaves out the native `.pdb`s (`LeaveOutNativeSymbols`), the satellite resources
    and the XML docs.
- macOS:
  - `Nostra.app` holds the publish in `Contents/MacOS`, an `Info.plist` with the version without
    its suffix, and `nostra.icns`.
  - It is signed ad hoc (`codesign --deep -s -`) and not notarized: the first start must be
    allowed in Privacy & Security.
- The icon:
  - The source is `Nostra.Desktop/Assets/nostra.svg`: an N of four relays on the app's purple.
  - `make-icons.sh` makes the PNGs (`Assets/icons`), `nostra.ico` (the fsproj's
    `ApplicationIcon`) and `nostra.icns` from it. They are committed.
  - The window's icon is the 256 PNG, an embedded resource (`nostra.png`, set in `MainWindow`).
  - The X11 WM class is `nostra` (`X11PlatformOptions.WmClass`), so docks match the window to
    `nostra.desktop`.

## Other docs

- `relay-subscription-system.md`: a spec of a subscription and outbox model (NIP-01/02/10/18/65),
  based on Amethyst. It is long, so read only the section you need.
- `Nostra.Desktop/multi-account-gaps.md`: what multi-account still lacks, in suggested order.
- The working tree often holds the user's uncommitted work. Don't revert or reformat changes you didn't make.
