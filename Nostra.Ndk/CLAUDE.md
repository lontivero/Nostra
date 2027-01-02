# Nostra.Ndk

The relay pool, accounts, subscriptions, dedup and event store; spam rules written in CEL, in
`SpamRules.fs`. Depends on Nostra and Cel.*. Its tests, and the fake relays they use, are
described in `Nostra.Tests/CLAUDE.md`.

## Nostra.Ndk

One file per module, named after it, in compile order:

- `SeenEvents`: dedup. An event is passed on once, with the subscription id it first came on.
  Every relay that sends it is still recorded: `Library.SeenOn` lists them (events loaded from
  the store or published from here have none until a relay sends them).
  Except to a subscription that searches (NIP-50, `Receiving.searches`): what its relays send is passed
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
- `Update.update`: a pure function from `Msg` and `LibraryState` to the new state and a list of
  `Effect`s. Its helpers are modules of their own, before it: `Subscriptions` (sending them to the
  relays that get them, the outbox model's routes: `reroute`, `relayListsSubscription`),
  `Publishing` (events sent on relays, and their OKs), `Connections` (failed relays, `retryDelay`,
  and `reconcile`: the pool brought in line with the relay reasons), `Logins` (see Logins) and
  `Receiving` (what a relay sends: judged by the spam filter, kept, stored, passed on;
  `judgeHiddenAgain`, `judgeHeld`).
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
  - Ndk asks the application's relays for the relay lists it lacks (`Subscriptions.relayListsSubscription`,
    "ndk-relay-lists", each author once per run: `State.RelayListsAsked`), closed once all answered.
    A subscription whose routes lack some (`Subscription.LacksRelayLists`) is not answered
    (`allRelaysReceivedEose`) while that request asks for them, and is once it closes
    (`closeAnsweredRelayLists`) if the relays the lists named have answered too: the app closes a
    one-shot subscription at its all-EOSE, before the lists came.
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
