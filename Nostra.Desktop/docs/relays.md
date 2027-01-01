# Relays (an account's Settings > Relays: its lists; App settings > Relays: the shared relays)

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
  (`HomeView.AccountLists`, which also carries the follow list's).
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
