# Nostra.Desktop/Views

One module per screen. `Navigation` is the sidebar and owns the account list (see
Multiple accounts). It lists every account (`accountRow`: picture, name, "Read only" without
its key, "Locked" and a 🔒 that shows the unlock prompt while its key waits for its password,
and while collapsed its new notifications and unread messages in one count), each
with a line in its color on its left (`Colors.accountColorAt`) while there are several. A click
on an account opens its Home (`Choose (account, HomePage)`), a right click chooses what its Home
shows (`feedsMenu`: the accounts it follows or a tag feed, see Tag feeds), its chevron shows or hides its
pages under it (`ToggleExpanded`, `Expanded`; the first account starts expanded): Articles,
Notifications, Messages, Bookmarks, Search and Settings, its own (`accountPages`). "+ Add
account" shows the form to add one (`addAccountForm`, with the key's passwords: see Key passwords,
and "Generate a new key": see Accounts); `removeAccount` drops one. At the bottom, "App settings"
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
(`EventInfo.fs`); and over them the image viewer (`ImageViewer.fs`), the video player
(`VideoPlayer.fs`) and the zap dialog (`ZapDialog.fs`). Above the columns, the prompt that unlocks the accounts whose key is saved
with a password (`Unlock.fs`), while one is locked and it was not put off.

## Shared pieces

- `Common.fs` has the shared pieces: `copyButton` (copies to the clipboard, then shows a check
  mark for 1.5 s), `copyableBox` (a read-only text box that can be masked, with a copy button
  beside its first line), `copyableField` (a label over a `copyableBox`), `qrCode` (QRCoder's PNG,
  made when the image is created), and for pages of details `infoCard` (a card with a title,
  actions and a description), `sideBySide`, `withQrCode` (a QR code beside fields) and
  `besideFields` (another picture there, such as the hidden secret key's placeholder).
  `menuChecked` is a menu's choice among others, checked as a radio button.
  `emojiFont` and `emojiShown` draw an emoji alone in color (see Reactions). `note` is a line of
  small text in a color, hidden (not left out) when there is none.
  `blockedBy` (and `blockedUntil`, for an action that also waits for a text or an upload) is how
  every action that cannot be done now looks: shown, disabled, with the reason on hover
  (`ShowOnDisabled`); a control given it takes no other `isEnabled` or tip. `iconButton` fades
  a disabled icon button (Fluent gave it a box that looked pressed). `noSecretKey action` is the
  reason of everything that needs the secret key ("This account has no secret key here: it
  cannot ..."), `lockedKey action` a locked account's ("This account is locked: ..."), and
  `needsSecretKey signing action` gives the one that applies (none while it can sign).
  `passwordBox` and `keyPasswordBoxes` are the boxes that take a password, and those beside a
  box that takes a secret key (see Key passwords).
  What opens a page does it where the click says (`Opening`, in `Types.fs`): a left click in
  place of what its column shows (`Here`), a middle click in a new column right of it
  (`Right`), and a right click shows a menu that starts with "Open here" and "Open right"
  (`openingItems`, `openingMenu`; `openingOf` reads the button pressed). `opensPage key opens`
  gives a control the three (the press marked handled), `buttonOpens key opens` a button:
  every profile picture (`Feed.ViewAuthor`, except the sidebar's accounts'), hashtag, mention,
  NIP-19 link, relay row, follow row, list's Info, an author page's buttons, a thread's parent
  and its Infos. A note card's menu starts with them too (`NoteActions.eventContextMenu`), and
  `OpenWith.openingMenu` puts them before "Open with". `opensOnClick` makes a control act on a left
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
- Every profile picture is drawn by `Pictures.profilePicture` (from a profile as shown, `profileOf`)
  or `Pictures.profilePictureOf` (from a name and the picture's bytes or URL, as the sidebar's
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

## Where each view is described

The features' docs are in `Nostra.Desktop/docs/` (listed in `Nostra.Desktop/CLAUDE.md`).

- `Navigation.fs`, `Common.fs`, `EventLists.fs`: this file.
- Home: `Home.fs` (its model and update), `HomeView.fs` (the columns drawn): `columns.md`.
  The compose box: `Compose.fs` (its state, messages and update, which Home holds), `ComposeBox.fs`
  (drawn), with `Mentions.fs`: `compose.md`.
- The feed and its note cards: `note-cards.md` (with `LightningInvoice.fs`), `reactions.md`,
  `zaps.md`, `counts.md`, `threads.md`. In compile order:
  - `Pictures.fs`: profile pictures (see above), `CoverPicture`, pictures loaded from a URL.
  - `OpenWith.fs`: the browser, and "Open with" (`open-with.md`).
  - `NoteContent.fs`: a content's parts, parsed once (`contentParts`, `quoteKey`, `kindName`),
    link previews' state (`UrlPreview`), what clicks in it do (`ContentClicks`).
  - `NoteMedia.fs`: pictures, galleries, videos and link preview cards of a note.
  - `NoteBody.fs`: a content drawn: Markdown blocks, inline links, mentions, quotes, articles' heads.
  - `Feed.fs`: the feed's model, messages and `update`: its lists, caches, held notes, the accounts
    the cards act as (`AccountView`, `Actor`), `profileOf`, `follows`, `replyTree`.
  - `FeedRows.fs`: what a card draws (`FeedRow`, `feedRow`) and the rows' comparers (`sameRow`...).
  - `NoteActions.fs`: a card's buttons, with their counts, the react and zap pickers (an author
    page's zap button too), the card's menu.
  - `NoteCard.fs`: the card (`noteCard`), and a content drawn outside a card (`contentView`).
  - `FeedView.fs`: a feed's column, with its banner of new notes.
- `Thread.fs`: `threads.md`. `Author.fs`: `author-page.md`. `ListPage.fs`: `list-pages.md`.
- `NoteList.fs`: `note-lists.md`, `articles.md`. `EventInfo.fs`: `event-info.md`.
- `ImageViewer.fs`: `image-viewer.md`. `VideoPlayer.fs`: `video-player.md`. `ZapDialog.fs`: `zaps.md`.
- `Unlock.fs`: `key-passwords.md`.
- `Settings.fs`: `settings.md`. `AccountRelays.fs`, `Relays.fs`, `RelayTagList.fs`: `relays.md`.
  `Follows.fs`, `PublishedList.fs`: `follows.md`. `MediaServers.fs`: `media-servers.md`.
  `TagFeeds.fs`: `tag-feeds.md`.
  `ProfileEditor.fs`: `profile.md`. `PrivateList.fs`, `MuteEditor.fs`, `Bookmarks.fs`:
  `mute-bookmarks.md`. `SpamRulesEditor.fs`: `spam-rules-editor.md`. `Applications.fs`: `open-with.md`.
- `RelayPage.fs`, `SubscriptionViews.fs`: `relay-pages.md`. `TrafficPanel.fs`: `relay-traffic.md`.
- `Search.fs`: `search.md`. `Notifications.fs`: `notifications.md`. `Messages.fs`: `messages.md`.
- `VirtualList.fs`: the Gotchas of `Nostra.Desktop/CLAUDE.md`, and `columns.md` (`strip`, `stack`).
  `WatchedNotes.fs`: `counts.md`.
