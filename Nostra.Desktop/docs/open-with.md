# Open with (App settings > Content, "Opening events", `Applications.fs`)

Applications are pairs of
a name and a URI (`ExternalApp`, in `Types.fs`): an event opens in the browser at the URI followed
by its NIP-19 code, so ("njump.me", "https://njump.me/") opens https://njump.me/nevent1...
- The code (`Shareable.codeFor`, `NostrService.codeOf` for a `FeedEvent`): a profile's npub; the naddr of
  a replaceable event (kinds 3, 10000-19999: an empty "d") or an addressable one (30000-39999, its
  "d" read from the JSON); else the nevent, with its author, kind and two of its relays. A zap
  receipt's nevent names no author: its wallet service signed it.
- `OpenWith.openWithItem` is the "Open with" item, its applications under it (each with the URL as
  its tip; without any, a disabled line says where to add them), and `OpenWith.openWithMenu` a menu of
  it alone. Note cards have it last in their menu (wherever `NoteCard.noteCard` draws), and so do
  the thread's zaps, reposts and reactions, the notifications, and, from anywhere without a menu
  of their own, an author's page (their npub), Event Info and a list's page; on an author's page,
  each of their events. Private messages have none: they are not published.
- The applications are App's `Model.Config.Applications`, Settings' `Applications.Model` and
  `Feed.Model.Applications`, which rows carry (`FeedRow`, the thread's rows, notification cards):
  a change redraws them. Settings' `Save` goes to App, which writes config.json and answers
  `Saved` (the list shows then, the boxes cleared when what they hold was added) or `NotSaved`.
  A name is unique (case aside), a URI http(s); config.json's entries are read the same way. A
  site's address alone gets its "/" (https://njump.me is https://njump.me/), or the code would
  join the host.
- config.json ships with njump.me and jumble.social. Jumble's pages are /notes/<code> and
  /users/<code>, but it sends /nevent1..., /note1..., /naddr1... and /npub1..., /nprofile1... there
  (its `PageManager.tsx`), so its address alone works as the others'.
