# Tag feeds (Settings > Feeds, `TagFeeds.fs`; the sidebar's right click)

A tag feed is a name and hashtags ("Bitcoin": #bitcoin #lightning): the notes tagged with any of
them, whoever wrote them. An account's Home shows the notes of the accounts it follows or one of
its tag feeds, as a right click on the account in the sidebar chooses.

## Where they are kept

- Each is a NIP-51 interest set (kind 30015, `Kind.InterestSet`, Nostra's `InterestSet`): "d" (a
  slug of its name, `InterestSet.identifierFor`, "-2" when taken or deleted), "title" (its name)
  and a "t" tag for each hashtag, lowercase and without "#". Other clients read the same sets. The
  standard list of interests (kind 10015) is not used.
- Deleting one publishes a NIP-09 request (`Publication.AddressDeletion`,
  `Event.createAddressDeletionRequest`): its address ("a"), the id of its version known ("e"),
  for relays that delete by id alone (Nostra.Relay does), and "k" 30015. Its id comes from
  `publishEvent`, which hands each signed set back (`TagFeeds.SetSigned`, `PublishedList.signed`),
  or from the version received. Ndk does not honour deletions, so Settings > Feeds keeps the date
  each set was deleted at (`Deleted`): a version no newer is ignored, one published later shows.
- Each account's sets and its deletions of sets come with its lists: from Ndk's store at
  `openSession`, then from the account-metadata subscription (`interestSetsFilter`,
  `interestSetDeletionsFilter`), as `NostrListReceived` (`AppEvents` routes a set, and a deletion
  that names one, of an account's).

## Settings > Feeds

- A name and hashtags (typed with or without "#", split by spaces, commas or new lines,
  `InterestSet.hashtagsIn`), then Create. It refuses a feed without a name, without a hashtag or
  with the name of another (case ignored), and waits, like every list of Settings', until the
  account's relays answered (`PublishedList.whyBlocked`, see Follows).
- One card per feed: Show (Shown while its Home shows it), Delete (asked first), its hashtags as
  chips with a ✕, and a box that adds more. Each change publishes the set again
  (`SetChanged`, `PublishedList.change`: dated after the last version), keeping its other tags
  (`InterestSet.withHashtags`). The relays' answers show under the boxes (`tagFeedWhat`).
- There is no renaming: the name is its title, and the "d" stays.

## Home and the sidebar

- A right click on an account's button in the sidebar shows `Navigation.feedsMenu`: Followed,
  each tag feed by title, the one shown checked (`Common.menuChecked`), then "Tag feeds…" ("New
  tag feed…" without any), which opens Settings > Feeds. The account's subtitle says "Home: X"
  while a tag feed is shown.
- `Home.ChooseFeed` puts the feed in the Home column of the account in place of what it showed,
  with no Back (or opens it at the end without one), and keeps the choice in `Home.HomeFeeds` (by
  account, the set's "d"), which App saves in settings.json ("homeFeeds"). A set deleted, or
  missing once the relays answered (`AppFeeds.refreshTagFeeds`), turns it back to Followed.
- The column's page is `FeedPage (Tagged (account, d))` (`FeedOf`, in `Types.fs`; the follows'
  feed is `Follows account`). It is a feed like the home feed (`Feed.FeedList` with `Tags`, keyed
  by `FeedOf.key`): the notes held while scrolled down, the banner, the cards acting as the
  account. `Feed.listsNote` lists a note whose hashtags (normalized) meet its `Tags`; replies are
  left out. Its title is "Bitcoin (N)".

## What it asks of the relays

- `AppFeeds.startTagFeed`, when its column opens or its hashtags change (`refreshTagFeeds`, after
  every message of Settings > Feeds): the 200 newest notes Ndk stores with its hashtags (no
  replies, through the spam rules, `NdkClient.accepted`), then a "tags-" subscription
  (`NostrService.subscribeTagFeed`: kind 1 with "t" among the hashtags, lowercase and
  capitalized, from 2 days back, 100 at most) on the account's relays, kept open for the notes
  that come later. App keeps it in `Model.TagFeeds` (`TagFeedLoad`), and `stopFeed` closes it
  when the column closes.
