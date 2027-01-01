# Relays' pages (`RelayPage.fs`)

A click on a relay, wherever relays are listed (Settings >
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
  connections and the failed logins (`LogLoginFailed`). The handlers in `AppEvents.initializeNostrClient`
  send `RelayLogged`; a failed connection is found in the relay snapshot, when a relay's status
  turns to `Failed` (`Model.RelayStatuses` holds the last snapshot's), and a failed login when a
  snapshot first has it (the store's `relayLogins` holds the last snapshot's).
