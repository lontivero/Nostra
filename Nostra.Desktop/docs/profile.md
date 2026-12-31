# Profile (Settings > Account, `ProfileEditor.fs`)

The account's profile (kind 0: NIP-01, NIP-24),
edited on its own page there. "Edit profile" and "Broadcast" follow "Notes" and "Articles"
(`ProfileEditor.own`, an `Author.Own`). Editing, the page draws the banner, picture, name and
NIP-05 as typed (a field that reads right), Cancel and Save take the buttons' place ("Notes" and
"Articles" are hidden, not left out), and a form takes the about's: display name, name, about,
picture, banner, NIP-05, lightning address (lud16) and website. A picture, banner or website must be an http(s) address, a NIP-05 or lightning
address name@domain (`Field.problemOf`); Save waits for them and for uploads.
- `ProfileEditor.Model` works as `Follows.Model` does: the content and tags as published, the
  stored profile then the relays' (`ProfileReceived`, from `NostrListReceived`: `openSession` sends
  Ndk's, and `initializeNostrClient` sends every profile of one of Ndk's accounts), the newest
  kept; it cannot change while `Searching` (ended with the lists by `accountListsSearched`).
- Save writes only the fields changed since editing began (`changes`, trimmed; a field left as it
  was stays as written), into the content as it is then (`Profile.Fields.withChanges`): an empty
  field is taken out, and the fields the form does not edit (other clients', lud06...) and the tags
  (NIP-39 "i"...) are kept. Dated by `Event.replacementTime`, it is published as a
  `ReplaceableList` of kind 0 with the account's proof of work, to the app's enabled relays and the
  account's write relays (Settings' `ProfileChanged`). App also sends `StoredProfileLoaded` with it
  (Ndk downloads the pictures of relays' profiles only, and the app then has its picture downloaded):
  the page, the sidebar and the feed draw it at once.
- "Upload", beside the picture and the banner, opens the file dialog for one picture
  (`ClipboardMedia.pickPicture`); App uploads it to the account's media servers as the compose box
  does (`uploadToMediaServers`, `UploadProfilePicture`) and its address goes in the box
  (`PictureUploaded`, with the upload's id: an address typed meanwhile wins). A file that is not a
  picture is refused.
- "Broadcast" sends Ndk's newest kind 0 of the account, signed already, to the app's enabled relays
  and every relay of its relay list; it needs no secret key. What the relays did shows under the
  about (`DeliveryChanged`, from the deliveries of `profileWhat`).
- Without the secret key, "Edit profile" is disabled with the reason.
