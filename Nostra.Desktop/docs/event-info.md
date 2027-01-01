# Event Info (`EventInfo.fs`)

"Info" in a note's menu sets `Feed.Model.EventInfo`, and Home shows
`EventInfo.view` in the note's column or right of it (one at most, see Columns). It draws a note (the kinds a note card draws: notes, reposts, comments, articles,
highlights) with `NoteCard.noteCard` (kind and date in place of its buttons), and another event with a
card of what it says (`contentsCard`), except a list (`EventLists.isList`): the page it was opened
from, Settings or the list's own page, shows it as it reads. Then cards in the style of an author's page
(`Common.infoCard`): its ids with a QR code (for a replaceable or addressable event its naddr first,
which names its newest version, from `Event.addressOf`, with the QR code of the naddr; its nevent;
its note id for a note), its proof of work
in bits when it has a NIP-13 "nonce" tag (`FeedEvent.ProofOfWork`), and the app it was
published with when its NIP-89 "client" tag says (`clientOf`, read with `ClientTag.ofTags`: the
name, also after the date under a note, and the app's kind 31990 handler as an naddr when the tag
gives its address), its author, the
relays it was seen on and the signed event (its content when it has one, and its JSON; a repost's
real content, not the link its `FeedEvent` holds). Every value can be copied
(`copyableField`, `copyableBox` for each relay). Its relays come from
`NdkClient.seenOn`, like the thread's: App's `EventInfoShown` opens a subscription for the note's id
(`subscribeSeenOn`, ids prefixed "info-", its events dropped) so the relays that have it send it
again, and every relay snapshot adds the new ones through `Feed.EventInfoRelaysSeen`.
It is closed once every relay answered (`isOneShot`): a relay that answered will not send that
event again, and an open subscription takes one of the few each relay allows. `EventInfoClosed`
closes it sooner.
- Any event Ndk holds can be shown: `Feed.InspectEvent` (an event id) goes up to App as Home's
  `InspectEvent`, which finds it with `NdkClient.tryEvent` and sends `Feed.ViewEventInfo`. Nothing
  happens for an event Ndk does not hold. Ndk holds every event a relay sent that the spam filter
  accepted, whatever its kind. The thread's zaps, reposts and reactions and the author page's Events
  card use it.
- From a page of the menu (Settings, Bookmarks), App's `inspectInHome` (`showInHome` with `Feed.ViewEventInfo`)
  finds the event and opens Event Info with `openFrom`, in the page's column or right of it. Every
  list is an event and has an Info that opens it here: Settings' lists (`InspectList`: App shows
  the newest of that kind Ndk holds of the account, published from here or sent by a relay) and a
  list's own page.
- `contentsCard` says, by kind: a profile's fields; a reaction and the note it is for; a zap's
  amount, who paid, its comment and its note; what a deletion deletes; the relays of a list of
  message relays (kind 10050); how many public items a mute list or bookmarks hold, and whether
  they hold private ones; that a gift wrap is sealed. Other kinds say only that
  the app does not show them. `NoteContent.kindName` names kinds in words. The `Event` is read again from
  the `FeedEvent`'s JSON, once (`signedEvent`, a `ConditionalWeakTable` by the JSON string), which
  `ListPage` uses too.
- A note loaded from the store has no relays: the feed asks only for notes newer than the newest
  stored (`since`), so no relay sends it again unless something asks for it by id.
