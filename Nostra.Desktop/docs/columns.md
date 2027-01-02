# Columns (`Home.fs`, `HomeView.fs`, `VirtualList.strip`)

Home is the whole content area: its columns side by side, the feed's, the pages of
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
  `FeedPage feedOf` (a `FeedOf`: `Follows author`, the notes of the author and whom they
  follow, or `Tagged (account, d)`, one of the account's tag feeds, which its Home shows as
  `Home.HomeFeeds` says, see Tag feeds. `Follows` is an account's own, or any
  author's, "Feed" on their page), `WelcomePage` (the welcome screen, the column while there is no
  account), `MenuPage (account, page)` (an account's page of the sidebar other than Home, one
  column each: its model is the account's session in App, which draws it with the column's feed,
  `HomeView.view`'s `menuPage`), `AppSettingsPage` (App settings, drawn by App, `appSettings`),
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
- Without an account, Home's column holds the welcome screen (`WelcomePage`, drawing `HomeView.view`'s
  `welcome`), and what Search opens goes beside it.
