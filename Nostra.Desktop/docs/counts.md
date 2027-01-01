# Counts

A note card with buttons shows, beside them, its replies (beside Reply), reposts
(beside Repost), reactions (after React) and the sats it was zapped (after the zap button, see Zaps),
each hidden at zero
(`FeedRow.Counts`, by the id of each note the row draws, as a quoted note has buttons of its own:
`FeedRows.countsFor`; `FeedRows.countsOf`: the same counts as its thread's, replies at every depth,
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
