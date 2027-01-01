# Lists of notes (`NoteList.fs`)

A `NotesPage` column lists notes, newest first, drawn with the
feed's cards (`NoteCard.feedRowView`): an author's notes, replies and reposts included ("Notes" on their
page; `NostrService.noteListKinds`: kinds 1 and 6 for an author, 1 for the others), an author's
articles ("Articles" on their page, kind 30023), the notes tagged with a hashtag (a click on one
in a note: `Feed.ViewHashtag`, then `Feed.OpenHashtag`), or the notes a relay has, whoever posted
them ("Feed" on its page). Its `NoteSource` says which (`ByAuthor`, `ArticlesBy`, `WithHashtag`,
`OnRelay`, in `Types.fs`). A click on a note opens its thread in the list's column or right of it.
- An article is addressable (NIP-01): a newer version with the same "d" tag replaces it, and
  relays may keep the older ones. The list keeps each article (author and `Article.Identifier`)
  in its newest version. An article's card in the list is its head (see Articles).
- App's `NotesWanted` (by column, `NotesLoads`; `NotesClosed` closes it) asks once (`subscribeNoteList`, ids prefixed "notes-", its events only for
  the page) for `NoteList.pageSize` notes from each relay: the relays the app reads, and for an
  author (notes or articles) the ones they write to and those a pasted code named. A hashtag is asked for as a "t"
  tag, lowercase and as written: relays do not find a note that only writes it in its text.
  A relay's notes are asked of that relay alone (`NdkClient.subscribeOnly`), and shown as the relay
  sends them: the default spam rules accept what its subscription brings
  (`subscription.relay_feed`, ids prefixed "notes-relay-", `NdkClient.relayFeedPrefix`), and its
  stored notes are not judged again. The mute list still applies. An author's reposts
  go to the page as its notes do, and count for the note they share (`Feed.RepostReceived`).
- `NoteList.shown`: the list shows notes only down to the `pageSize`th newest it received until
  the time asked. A relay with more notes than a page can only miss notes older than that, so
  nothing above it is missing; the notes below wait for the next load. "Load older notes" asks
  until the oldest shown (`AskedUntil`). Shown at once, the notes of a quiet relay going back years
  would make the next load skip those of busier ones.
- Ndk does not pass on again what it received for the feed or a thread, so App also sends the
  notes Ndk holds (`storedNotesOf`): when it asks, and again when the relays are done (`NotesLoadEnded`,
  at all-EOSE or after 10 s). The notes go through `Feed.ThreadNotesReceived` too, to be cached.
  A relay's stored notes are those Ndk saw it send (`NdkClient.seenOn`).
- When fewer than a page of notes came until the time asked, the list ends with "No older notes
  were found" (`NoOlder`).
- A hashtag or a mention in a note is an `InlineUIContainer` (`Feed.inlineHashtag`,
  `Feed.inlineMention`), like a Markdown link: a `Run` cannot be clicked.
