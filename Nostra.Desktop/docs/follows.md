# Follows (Settings > Follows, `Follows.fs`)

The accounts the account follows: its follow list
(NIP-02, kind 3) on its relays, which makes the home feed and which other clients go by. Each row
has the author's picture, name and NIP-05 address (their npub without one), and their petname;
a click opens their page (`OpenAuthor`, from Settings' column through App's `openFrom`). The newest follows come first.
A filter finds authors by name, address, petname or key (the list is a `VirtualList`: it can
name thousands). The rows are `EventLists`', as a list's own page draws a follow list, with
Unfollow. "Info", beside "Broadcast", shows the list's event in Event Info.
- `Follows.Model`'s `List` keeps the list's tags and content as published: a `PublishedList.Model`,
  as every list of Settings' that the account publishes as an event of its own (follows, relays,
  message and search relays, media servers, its profile). A change adds or removes "p" tags
  (`Nostra.FollowList`) and keeps the rest: the relays and petnames of the others, tags of other
  kinds and the content (where old clients put their relays). The account's list comes as
  `ListReceived` (the event, from `NostrListReceived`: Ndk's stored one at `openSession`,
  then the relays'), which keeps the newest version only (`PublishedList.receive`, `AccountList.isNewer`: by `Event.replaces`, as relays judge, so of one second the lower id; a change made here has no id, `PublishedId`, until it is signed, and only a later version replaces it).
- `Searching` until every relay answered the account-metadata subscription or 10 s went by
  (`AccountMetadataEnded`, `AccountListsSearchEnded`). The stored list shows meanwhile, but cannot
  change: a newer one published by another client may still be on its way, and the list published
  would replace it, losing what was followed there. A stored list does not end the search.
- A change is dated by `PublishedList.change` (`Event.replacementTime`: whole seconds, a
  second after the version it replaces) and taken as published at once, so two quick changes
  cannot be dated the same second, which relays break by the lower id.
- `PublishedList` also draws what the lists' heads share, in Settings and on the Bookmarks page:
  `header` (the title with its count, Info, and Broadcast where the list has one), `addBox` (the
  box and its button, disabled with the reason while the list cannot change: `whyNotEditable`, the
  same words for every list), `blockedNote`, `statusText` (searching, published, or none), and
  `undoLine` ("Follow again", "Add again"). Each list's `Texts` say what it is.
- Changes: the box takes an npub, an nprofile (its first relay goes in the tag) or a hex key (an
  nsec is refused and cleared); Unfollow on each row, then "Follow again" for the author just
  unfollowed, which puts back their tags as they were; Follow and Unfollow on an author's page
  (`Home.ChangeFollow`; a new follow names one of their write relays). Following the author just
  unfollowed, from anywhere, puts back their old tags too.
- Each change is published at once (`ListChanged`, Settings' `FollowListChanged`, the publication
  `ReplaceableList` of kind 3), dated as the media servers' list is (`Event.replacementTime`), with the account's proof
  of work, to the app's enabled relays and the account's write relays. Ndk does not pass on what
  is published from here, so App also sends `NostrContactsReceived` with the new list: the feed
  subscribes again, and the account's `Following` (its `Feed.AccountView.Followed`, what author
  pages and badges show) follows it.
  Notes already in the feed stay.
- "Broadcast" sends the list as published, signed already (Ndk's newest kind 3 of the account),
  to the app's enabled relays and every relay of the account's relay list: relays that lost it or
  never had it get it. It needs no secret key. What the relays did with the list shows under the
  box (`DeliveryChanged`, from the deliveries of `followListWhat`).
- Without the secret key, the list is shown and can be broadcast; its buttons are hidden.
