# Threads (`Thread.fs`)

A click on a note's card shows it alone, in its column or right of it (see Columns:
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
- Comment cards have Reply and React; Repost and Quote are hidden (`Feed.acceptsActions`,
  `acceptsReposts`), and so is their bookmark (`acceptsBookmark`). Article cards have all of them,
  Reply called Comment (see Articles), and Edit after them on the account's own (see Editing an
  article). An article's thread asks for generic reposts (kind 16) too,
  by its address (`threadFilters`). Replying to anything but a text
  note publishes a comment (`Publication.Reply`, `Event.createComment`), named so in the compose
  box ("Commenting on X's article", "Send comment"). `publishEvent` hands it to the feed at once,
  as a reply.
- The thread reuses the feed's cards: `FeedRows.feedRow` and `NoteCard.noteCard` (its `bar` replaces the
  buttons). Its counts row has the replies and reposts beside the feed's icons for them
  (`NoteActions.replyIcon`, `NoteActions.repostIcon`), which act as its buttons, the feed's Quote (no count:
  quotes are not counted), the react button, the zap button (see Zaps), and a click on
  an emoji's chip reacts with it (see Reactions).
