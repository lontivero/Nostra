# Articles (NIP-23)

## Articles in cards and threads

- Articles (NIP-23, kind 30023): `FeedEvent.Article` holds what the tags say (`Article.ofTags`),
  and an article's `Content` is its Markdown without HTML (`Article.text`, `Markdown.withoutHtml`:
  tags out, their text kept, `<br>` and block tags a line break, `<img>` a Markdown picture,
  comments, scripts and styles out whole, code untouched; NIP-23 allows no HTML, and 50 of 511
  articles from three relays had some, mostly `<br>`). Its card (`NoteBody.articleHead`, from
  `renderContent`) starts with the title at 28, the summary, then the picture (`NoteMedia.coverImage`;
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
  Comment: `Feed.replyName`), a reaction, a bookmark, by its address (see Mute list and
  bookmarks), a repost and a quote (`acceptsReposts`). The repost is a generic one (NIP-18, kind
  16: `Repost.create`, with the article's "e", "a", "p" and "k" tags and the article in its
  content), which the Articles page of the accounts that follow the reposter lists, and which
  notifies the article's author, as a quote does (see Notifications). The quote
  names its address (an naddr, `Feed.quoteReference`), so it shows the article as it is when read.
  An article is edited by publishing a new version with the same "d" tag: comments and
  reactions name its address ("a") besides the version's id, and count for every version (see
  Threads). Event Info draws them as a note.

## Articles page (`ArticlesPage`, "Articles" in the sidebar, after Home; `NoteList.articlesView`)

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
- Elsewhere, threads and counts read the generic reposts that name an article's address (its
  thread's Reposts tab, the count beside Repost): the feed asks for kind 6 only.
