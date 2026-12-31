# Search (`Search.fs`)

`Search.parse` reads what is pasted: an npub, nprofile, note, nevent or
naddr (alone, after `nostr:`, or in a link), a hex public key or a NIP-05 address; other text is
words to search for (`Words`). An nsec is refused and cleared from the box. Search finds nothing
itself: `Find` makes App open the page, or search.
- A profile opens its author page (`Feed.ViewAuthor`), and so does an naddr of kind 0. A NIP-05
  address (`Nip05.parse`: "foo@bar" is words, as its domain has no dot) is resolved first (`Nip05Resolved`).
- A note or an naddr's event opens as a thread (`Feed.ViewThread`), from Ndk's store when it is
  there. Otherwise App's `Lookup` asks once (`subscribeLookup`, ids prefixed "lookup-", its events
  only for the lookup): the relays the app reads, the ones the code names and the author's write
  relays. Found: `LookupEventReceived`. Not found at all-EOSE or after 15 s: `LookupEnded`.
- The relays the code named are kept in App's `RelayHints`, by the hex of the note id or public
  key: `ThreadShown` and `AuthorShown` subscribe on them too.
- What Search opens shows even without an account: in a column beside the welcome screen.
- Words are searched for in notes (kind 1) and profiles (kind 0) with NIP-50 (`subscribeSearch`, ids
  prefixed "search-", 50 notes and 20 profiles from each relay, `subscribeOnly`: those relays alone),
  on the account's search relays (Settings > Relays), or the configuration's while it lists none (`AppConfig`).
  App keeps the subscription in `WordsSearch`; its notes come as `SearchNoteFound` (cached through
  `Feed.ThreadNotesReceived`) and its profiles as `SearchPersonFound` (to the store too, and with
  the newest profile Ndk holds when a relay sent an older one, and its date). Ended at all-EOSE or
  after 15 s (`WordsSearchEnded`).
- `Search.Found` keeps everything found, by id and by key; the page shows it newest first (people by
  their profile's date) and each text once (`notesShown`, `peopleShown`): of the notes that say the
  same, spaces, line breaks and case aside (`sameText`), and of the people whose profiles do (names,
  about, picture, NIP-05: `profileSays`; an empty profile is no copy), only the newest. Bots post a
  text again and again: 64 of the 147 notes three relays found for "nostr client" were one bot's.
  The status line says how many repeats were left out.
  Notes and People are tabs: notes drawn with the feed's cards (what they open goes through
  App's `FromSearch`, in Search's column or right of it), people as the rows of a follow list. "Search relays…"
  opens Settings > Relays, from Search's column.
