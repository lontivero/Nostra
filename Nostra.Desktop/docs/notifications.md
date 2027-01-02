# Notifications (`Notifications.fs`)

What others did that concerns an account (each its own
page, in its session), each an
event of someone else's that tags it ("p"), read by `NostrService.notificationOf`: replies (NIP-10;
"Replied to your note", or "in a thread you are in" when the note it answers is someone else's;
"your article" or "your comment" when it is about one, for quotes, reposts, reactions and zaps
too: the kind of the note it is about, or of the address it names, `AboutAddress`, before the
note is loaded), comments (NIP-22), quotes (a "q" tag naming the account as the author, or no
author; or the address of the account's article, an naddr quote, which names no note: `About` is
None, and its card draws the article the note quotes), mentions (a note that tags it without
replying or quoting), reposts (NIP-18, kind 6 of the account's note or kind 16 of its article:
the author of the event the content holds, else the last "p" tag; `Reposted`, "reposted your
note", drawn as a reaction is, with the feed's repost icon and green, `NoteActions.repostColor`),
reactions (only when the last "p" tag is the
account, as NIP-25 says: reactions copy the reacted note's other "p" tags), zaps (the receipt's "p"
is who was paid; a zap of the profile has no note) and NIP-04 direct messages (kind 4), which the
app does not read: the card points to Messages. Private messages (NIP-17) are not notifications:
they have a page of their own (see Private messages).
The default spam rules do not judge reposts, reactions or zaps (they are for notes and comments):
those of authors the account does not follow notify too.
- `openSession` opens `subscribeNotifications` (ids prefixed "notifications-", a limit for each
  group of kinds so reactions leave room for replies; kept until Ndk removes the account). NIP-04
  messages come with the gift wraps, in a subscription of their own ("messages-", see Private
  messages): a relay that wants a login (NIP-42) refuses the whole request with CLOSED
  "auth-required:", and asked with the rest, the public notifications were lost with them when
  Ndk could not log in. `openSession` also reads
  what Ndk stored (`storedNotifications`, off the UI thread, once Ndk has the account
  (`NdkClient.awaitAccount`): the spam filter trusts the accounts and whom they follow). Stored
  ones go through `NdkClient.accepted`.
- Ndk passes an event on once, with the first subscription that brought it, so `onEvent` checks
  every event (`mayNotify`, then `notificationOf` for each of `NdkClient.accounts`), whatever
  subscription brought it: a reply in the feed or a thread is a notification too
  (`NotificationReceived`). What Search or a relay's feed brought skipped the spam filter
  (`NdkClient.isUncurated`): it notifies only if `NdkClient.accepted` takes it, or a stranger's
  spam that tags the account would come through. The notifications subscription's notes and
  reposts go to no feed; its reposts, reactions and zaps count for their notes as anywhere.
- `receiveNotifications` sends the notes among them to `Feed.ThreadNotesReceived` (the page draws
  them with `NoteCard.noteCard`, from the feed's cache) and asks for the profiles of who did them
  (`Feed.ProfilesWanted`). The notes they are about are wanted once (`NotesWanted`), batched
  (`QueueNotifiedNotes`), taken from Ndk or fetched (`fetchNotifiedNotes`, ids prefixed "notified-",
  for the feed's cache only). The newest `Notifications.limit` (300) are kept.
- New: dated after the account last looked (`NotificationsSeen.At`), or less than a margin before
  it (1 h, as relays deliver late) and not among those it
  saw then (`Ids`, which also keeps a future-dated one from staying new). Never looked: all new.
- Opening its column (`Opened`, from App's `followPages`) and closing it (`Left`: what came
  while it was open) mark them seen, saved in `notifications.json`.
  `SeenBefore` keeps the earlier time: the page tints and dots the ones new since then.
- The bell (`Navigation.view`'s `unread`) is amber, with a red count (99+ above 99), while any are
  new, and not while its column is open. Each account has its bell, among its pages, and while
  collapsed its count beside its name.
- A note card's messages go through App's `FromNotifications`: Home opens what they open (a
  thread, an author's page, a picture...) in the Notifications column or right of it (see Columns). A
  click on a reaction or zap
  opens the note's thread (`ShowNote`), once the note is loaded; a click on a profile picture opens the
  author's page.
