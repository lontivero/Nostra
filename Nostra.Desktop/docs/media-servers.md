# Media servers (Settings > Media, `MediaServers.fs`)

The Blossom servers the account uploads
its pictures and videos to, the default one first. The list is the account's kind 10063 event
(BUD-03) on its relays, not a setting of the app's: other clients go by the same list, and a server
needs no login, as each upload is signed (see Blossom).
- It works as the follow list does (`PublishedList`, see Follows): the event's tags and content as
  published, a change of its "server" tags that keeps the rest (`Blossom.withServers`). App fetches
  it with the account's profile (`fetchAccountMetadata`), and it comes as `ListReceived` (the event,
  from `NostrListReceived`: Ndk's stored one at `openSession`, then the relays'), which keeps the
  newest version only: relays may send older ones.
- `Searching` until every relay answered the account-metadata subscription (`AccountMetadataEnded`,
  at all-EOSE, by `NdkClient.subscriptionOwner`) or 10 s went by (`AccountListsSearchEnded`). The
  stored list shows meanwhile, and uploads use it, but it cannot change: the list published would
  replace the account's own, still on its way.
- Each change (Add, "Make default" puts a server first, ✕) is published at once (`ListChanged`,
  then Settings' `MediaServersChanged`, a `ReplaceableList` of kind 10063). App sends it to the
  app's enabled relays too, connected or not: Ndk keeps it, and sends it when they connect. What the
  relays did with it shows under the list (`DeliveryChanged`, from the deliveries of `mediaServersWhat`).
- Without the account's secret key, the list is shown and its buttons hidden.
- Its rows are `EventLists.serverRow`s, as a list's own page draws a list of media servers.
  "Info" beside the title shows the list's event in Event Info (see Event Info).
- **Pasting in the compose box.** Its `PastingFromClipboard` is handled by `ClipboardMedia.paste`:
  the box itself pastes nothing but text. `tryRead` takes the first picture or video among the files
  copied (a file manager also copies their paths as text), else text when there is some (pasted
  then, raised as a `TextInput` event), else a picture as copied (image/png, jpeg, gif, webp) or a
  bitmap, saved as PNG. At most 100 MB (`maxBytes`).
- **Attach and drops.** "Attach", left of "Preview", opens the desktop's file dialog
  (`ClipboardMedia.pick`, through `TopLevel.StorageProvider`: on Linux the file chooser portal)
  for pictures and videos (`fileType`: patterns in both cases, and MIME types), several at a time.
  It is disabled without the secret key. Files dropped on the compose box are uploaded too
  (`Home.acceptFileDrops`: `AllowDrop` is inherited, so the drag events start at the control under
  the pointer and bubble up to the compose box, which handles them even when handled). Only drags
  holding files are accepted, and `DraggingFiles` covers the box with `dropHint` meanwhile.
  `ClipboardMedia.attach` reads the files one after another: a file not a picture or video, a
  folder, or one over `maxBytes` (by its size, not read) gets a failure line with its name.
- Home's `MediaAdded` (with what to call it if it fails: a file's name, or `ClipboardMedia.pasted`)
  adds an `Upload` and sends `UploadMedia`; App's `uploadMedia` tries the
  servers in order (`Blossom.uploadToFirst`, off the UI thread) and answers `MediaUploaded`. The
  file's address goes at the end of the text, on a line of its own; a failure stays under the text,
  with its reason, until dismissed. "Send" waits for the uploads. A note or reply gives each
  uploaded file its text links to an `imeta` tag (`Publication`'s `media`, kept by `RestoreDraft`).
