# Private messages (`Messages.fs`, NIP-17; see Private messages in `Nostra/CLAUDE.md`)

The Messages page
lists the account's chats as cards (`chatCard`), the newest first: the people's picture (a "+N"
on it for a group), their names, "N unread" and how old the newest message is, the newest message
as plain text and how many there are. A click opens the chat in place of the list (`Open`); the
"← Back" of the column's head (`columnHeaderWithBack`) goes back to the list (`CloseRoom`); the list stays drawn, hidden, so it keeps its scroll
position. Messages chosen in the sidebar while its column is closed opens on the list (App's
`PageChosen` sends `CloseRoom`); while it is open, it scrolls into view as it is, on
the chat shown before. A chat shows its people (a click opens their page), its messages as bubbles
(the account's on the right, in a deep blue that links read on), under each day's date, and the
box to write in (Enter sends, Shift+Enter is a new line, handled on the tunnel phase). The list of
a chat stays at its bottom as messages come, unless scrolled up; it draws the newest `pageSize`
(200), and "Show earlier messages" more. A file message (kind 15) shows as a line saying the app
does not open files yet. Without message relays of its own, a card over the list offers to set
them up.
- A message's content is drawn as a note's (`NoteCard.contentView`: Markdown, mentions by name,
  hashtags, links and their cards, pictures, videos, quoted notes as cards), by the feed's own
  renderer. What it opens goes through App's `FromMessages` (`openFrom`), in Messages' column or
  right of it. What it needs is asked for as messages arrive or are sent (`Feed.wantedBy`:
  the profiles it mentions, the notes it quotes, its link previews). Its text cannot be selected:
  a right-click has "Copy text". The room list shows the newest message as plain text
  (`NoteCard.plainText`: no Markdown, mentions by name, a quoted note in words).
- Tabs: "Chats", the rooms the account wrote in or opened here, those with someone it follows,
  and its notes to itself (`isChat`); "Requests", the others, where strangers' messages and spam go.
  Answering one makes it a chat.
- Starting a room: the box above the tabs (as wide as the column, up to 420) takes npubs, nprofiles, hex keys and NIP-05 addresses,
  several for a group (`parseMembers`, at most `maxRoomSize`, 10; an nsec is refused and cleared). A name, or
  the start of an address, lists under the box up to `maxSuggested` (6) people the app knows
  (`suggestionsFor`: `Feed.knownProfiles`, matched as mentions are, by name or NIP-05 address);
  the arrows move the choice, Enter, Tab or a click picks one, shown above the box with an ×
  (`Picked`). Enter with nothing listed starts the room (`StartRoom`). A whole address is not
  listed (`typedName`): anyone can write any address in their profile. It is looked up as the
  room starts (`ResolveAddresses`, App's `lookupNip05`, answered with `AddressResolved`), and the
  room opens once every address names a key; a failure shows under the box. Typing again
  forgets the lookup. Without the secret key the box and Start are disabled, with the reason,
  and so is the card's "Set up message relays" (Settings could not change the list): no message
  could be sealed.
- Unread: someone else's message dated after both `MessagesRead.Since` (when the app first opened
  the account's messages: older ones count as read) and the room's time in `MessagesRead.Rooms`. The
  room shown is read up to its newest message while its column is open (`markRead`), saved in
  `messages.json`. The sidebar's envelope is amber with a red count of
  the unread messages of chats; requests are counted on their tab only.
- Receiving: `openSession` opens `subscribeMessages` (ids prefixed "messages-", 500 gift wraps
  tagging the account and 50 NIP-04 messages, kept until Ndk removes the account), on the app's and
  the account's relays and on its message relays (kind 10050), named as Ndk knows them then;
  `followMessageRelays` makes it again with the same id when that list changes. Inbox relays
  usually want a login first (Ndk logs in, see Logins). `onEvent` sends every gift wrap that tags an
  account as `GiftWrapReceived`, whatever subscription brought it; App opens it off the UI thread
  with the account's key (`openGiftWraps`) and answers `ChatMessagesOpened`. `openSession` also
  opens the gift wraps Ndk stored (`storedMessages`). Without the key, they are counted as sealed
  (`Unopened`), and opened when the key is given (`followSecretKey`). A gift wrap whose seal is
  not by the rumor's author is dropped (`GiftWrap.unwrap`).
- Sending (`sendMessage`, from the page's `SendMessage`): the kind 14 rumor is shown at once
  (`Messages.Sent`), then sealed for each member, the account included, and each gift wrap sent with
  `NdkClient.publishTo` to that member's message relays only (`deliverMessage`): the account's from
  Settings' list, the others' the newest Ndk holds (`messageRelaysOf`). Relays not known yet are asked
  for (`searchMessageRelays`, `fetchMessageRelays`, ids prefixed "message-relays-", of the app's and the
  account's relays and of the members' write relays); the message waits for them in
  `PendingMessages`, until all-EOSE or 8 s (`MessageRelaysSearched`). A member without the list gets
  nothing: NIP-17 sends nowhere else. `MessageWraps` follows each gift wrap's answers
  (`PublishResult`): `Delivered` once a relay took it, `NotDelivered` once all refused it, shown
  under the bubble ("Sent", "Not delivered to Carol" with the reasons on hover).
- Sending needs the account's secret key and its own message relays (`whyCannotMessage`): without
  them no one could answer, and the account's other clients would not have the copy. Without the
  list the page offers to set it up (Settings > Relays). A room where no one else has message
  relays says so in place of the box.
- The page asks for the message relays of a room's people when it opens (`RelaysWanted`), and Home's
  feed for their profiles (`Feed.ProfilesWanted`). `MessageRelaysReceived` (any kind 10050 a relay
  sends) keeps the page's `Relays` up to date, and Settings' list for the account's own.
