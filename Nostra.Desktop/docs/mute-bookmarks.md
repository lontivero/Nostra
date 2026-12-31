# Mute list and bookmarks (NIP-51; `PrivateList.fs`, `MuteEditor.fs`, `Bookmarks.fs`)

Two of the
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
