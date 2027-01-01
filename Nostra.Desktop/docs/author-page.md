# Author page (`Author.fs`)

"View Author" in a note's menu, a click on a profile picture
(`Feed.ViewAuthor`) or on a mention in a note (`Feed.ViewMention`, with the relays an nprofile
names: Home sends them as `AuthorRelayHints` before `WatchAuthor`, and App keeps them in
`RelayHints`), then `Feed.OpenAuthor`, makes Home open an `AuthorPage` column (see Columns). It
shows the banner, the picture over its lower edge, name, NIP-05, Lightning address (after the
button that zaps their profile, see Zaps), about, whether they follow the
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
  from Ndk's `tryUser` by `AppAuthors.authorDetails`: the banner of the latest profile, the relay list and
  the follow list, compared with the column's account and whom it follows (its `Feed.AccountView`), and the events of the
  Events card, from `NdkClient.query` (the newest version of each kind, `Event.newestVersion`).
- App's `AuthorShown` (by column) opens a subscription for the author's latest profile, follow list, relay list
  and media server list (`subscribeAuthorPage`, ids prefixed "author-"). Only its profiles go on to
  the app: a follow list must not be taken for the account's on the account's own page. Every relay
  snapshot reads the details again and sends them when they changed (`Author.Details.same`).
  `Searching` ends at all-EOSE or after 10 s. `AuthorClosed` (the column closed) closes it. Missing
  profiles of shared follows are asked for with `Home.RequestProfile`.
- `Nostra.Profile.banner` reads the profile's "banner"; the decoder used to drop it.
