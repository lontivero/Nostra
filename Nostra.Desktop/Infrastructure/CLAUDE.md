# Nostra.Desktop/Infrastructure

- `Infrastructure/Types.fs`: `TypedKey`, what is typed where a key is wanted, read the same by every
  box (`TypedKey.read`: an npub, an nprofile with its relays, an nsec, an ncryptsec (`Encrypted`)
  or a hex key, after "nostr:" or
  not, in lowercase or uppercase, as QR codes hold bech32; text holding an nsec or ncryptsec that does not read
  is a secret too). A box that wants someone's public key refuses a secret key with
  `TypedKey.secretRefusal` and clears it (`holdsSecret`, which also hides it as it is typed in the
  account form). `Account` (with `Account.parseKey` for nsec, npub, nprofile or hex public key, through `TypedKey.read`;
  `Encrypted`, the ncryptsec of a key saved with a password, and `Account.locked`, `signing`,
  `isLocked`: see Key passwords), `Signing` (`Ready`, `Locked`, `NoKey`: what an account can
  sign),
  `FeedEvent` (with `Media`, what its "imeta" tags say of the files it links to: `Content.mediaOf`, and `Emoji`, the pictures of its custom emoji: `CustomEmoji.ofTags`, and `Hashtags` and `Root`, its "t" tags and its thread, which a mute list can hide, and `Article`, what an article's tags say, see Articles, and `ReplyToAddress` and `RootAddress`, the addresses a comment's "a" and "A" tags name, and `RepostedAddress`, the address a repost's "a" tag names; `FeedEvent.address` an article's own, `threadAddress` its thread's, `listKey` what a list shows once), `AppPage`, `NoteSource` (what a list of notes shows), `FeedOf` (whose feed a column shows: an account's follows' or one of its tag feeds, `FeedOf.key`), the relay and stats types, `AccountList` (what Settings' lists of the account share: their search `Status`, `isNewer`), and what others did with a note:
  `Reaction`, `Zap` (with the invoice it paid and who signed its receipt; a zap of a profile names
  no note, and counts for none), `NoteRepost` (each names its note by its id, `Note`, its "a" address, `Address`,
  or both: some name an article by its address alone, 3 of 4 reactions to one), collected per note in
  `NoteInteractions` (by the id they name, and by the address when they name one: `ofEvent` gives
  what was done with an article in any of its versions; `reactionsBy` an author,
  `emojiOf` a reaction's content, `contentOf` an emoji, see Reactions); and what the account is
  told of: `Notification` (its `NotificationAction`), and when it last looked (`NotificationsSeen`);
  a private message of the account's (`ChatMessage`, `ChatMessage.ofRumor`) and what it read of
  them (`MessagesRead`); and what the account's mute list hides (`Mutes`: `hides` an event, `hidesNotification`, see Mute list and bookmarks).
  `ZapAmounts`: what the zap button offers, its defaults and bounds; `ZapTarget`: a note or a
  profile (see Zaps).
- `Infrastructure/KeyPasswords.fs`: what a box that takes a secret key does with its passwords
  (`wanted`, `submission`, `newPassword`), and the work scrypt makes slow, off the UI thread:
  `encrypt`, `resolve` (a submission to a key, and its ncryptsec when it has a password),
  `unlock` (one password tried on every locked account). See Key passwords.
- `Infrastructure/AccountStore.fs`: the accounts file (`~/.local/share/nostra/accounts.json` on
  Linux, next to Ndk's `events.jsonl`): each account's public key and its nsec, or its ncryptsec
  (`encryptedSecretKey`) when it has a password, never both, and the account the
  compose box wrote as last (`Current`, `Compose.Model.Account`). An account read with an ncryptsec
  starts locked.
  Names and pictures come from the stored profiles. Written whole through a temporary file created
  with mode 0600; a file that cannot be read is moved aside (`setAside`) rather than overwritten.
- `Infrastructure/SettingsStore.fs`: the settings file, `settings.json` next to the accounts file
  (`pathNextTo`): App settings > Content's choice for each kind of picture, and each account's proof
  of work ("proofOfWork": bits by the hex of its public key, left out at 0) and whether its events
  name the app ("clientTag": false by the hex of its public key, left out when they do), and the
  amounts the zap button offers ("zapAmounts", see Zaps), and the tag feed each account's Home
  shows ("homeFeeds": the "d" of its set by the hex of its public key, see Tag feeds). Written
  when a choice changes; a setting it lacks, or a value the app does not know, keeps its default.
- `Infrastructure/AppConfig.fs`: the relays the app uses, which the code never names:
  "sharedRelays" (App settings > Relays' shared relays) and "searchRelays" (what Search looks on while
  the account lists no search relays), and "applications" (what events open with, see Open with).
  The app ships with `Nostra.Desktop/config.json`, copied
  beside its binaries (`shippedPath`, the folder of the assembly: a script's too). The first run
  writes its text to `config.json` next to the accounts file (`pathNextTo`), the copy the app
  reads and the user may change (`load`). A list the copy lacks, or a copy that cannot be read (left
  as it is), is the shipped file's; an address that is not a relay's is left out. App keeps it in
  `Model.Config`. The app writes the applications only (`saveApplications`: the rest of the file
  stays as written, and a file that is not JSON is not replaced). A relay the app uses goes in
  config.json, not in the code (the placeholders of the boxes, `*.example.com`, are no relays).
- `Infrastructure/NotificationsStore.fs`: `notifications.json`, next to the accounts file: when each
  saved account last looked at its notifications (see Notifications). An entry it cannot read is left
  out: that account's notifications count as never seen.
- `Infrastructure/MessagesStore.fs`: `messages.json`, next to the accounts file: what each saved
  account read of its private messages (`MessagesRead`: since when, and each room's time). No
  message is saved there: they are in their gift wraps, in Ndk's store.
- `Infrastructure/PictureCache.fs`: `PictureCache`, the pictures kept on disk, a folder for each
  kind under `~/.local/share/nostra/pictures`, each file named after the SHA-256 of its URL; and
  `PictureSource`, what a picture control is given to load: its URL, or `cachedIn folder url` for
  one kept on disk, or `videoFrame choice url` for a frame of a video (see Video player).
  `ScaledImageLoader` (one for every picture) reads that folder first, and
  writes what it downloads there. A picture asked for again while it loads waits for that load
  (`Shared`): the library's memory cache did not, as the controls ask from the thread pool all at
  once. It downloads with `NostrService.pictureClient`, `maxDownloads` (8) at once: everything on
  screen started at once, and a photo of 18 MB took the bandwidth of the avatars beside it. A file is removed some days after it was downloaded
  (`keptFor`: note pictures, video frames and custom emoji 15 days, the others 7; reading it does not keep it longer) by
  `removeExpired`, which App's `RemoveExpiredPictures` runs at `StartSession` and every hour after.
- `Infrastructure/PictureDecoding.fs`: every picture of a note, a profile or the image viewer is
  decoded by `PictureDecoding.decode` (`Fit`: `Whole`, `Within` a side, `ToWidth`), turned as its
  EXIF orientation says. A phone stores a photo as its sensor took it, and says how to turn it
  (and mirror it, for a selfie): Avalonia decodes with Skia's bitmap decoder (`SKBitmap.Decode`),
  which draws the pixels as stored, and photos from phones showed sideways. A picture with an
  orientation is decoded by Skia's image decoder (`SKImage.FromEncodedData`), which turns it, and
  copied into a `Bitmap`; the others as before. `ScaledImageLoader` downloads and decodes
  pictures itself (`LoadDownloaded`): the library's `LoadAsync` decodes as Avalonia does. The
  "dim" of a note's "imeta" is the size as stored (Primal Android wrote 3264x1836 for a portrait
  selfie): nothing lays a picture out by it.
- `Infrastructure/Vlc.fs`: libvlc (`Vlc.instance`, `Vlc.frameSize`), the memory a player decodes
  frames into (`VideoFrames`) and the frames taken for video cards (`VideoFrame.grab`). See Video player.
- `Infrastructure/ClipboardMedia.fs`: what the compose box uploads (see Media servers): `tryRead` a
  clipboard, `paste` in a text box, `attach` files dropped or chosen, `pick` in a file dialog;
  `pickPicture` one picture, for the profile's picture or banner (see Profile).
- `Infrastructure/DomainStore.fs`: central store of profiles, notes, contacts and bookmarks, changed through `StoreMsg`,
  and of relays' information documents (`relayDocument`, `setRelayDocument`, keyed by
  `RelayInformation.normalizeUrl`: `DocumentLoading`, `DocumentLoaded` with its JSON, `DocumentFailed`),
  and their logs (`relayLog`, `logRelay`: the latest `RelayLog.size` entries of each relay), and
  the subscriptions each connected relay gets (`relaySubscriptions`: None while it is not connected)
  and the accounts that logged in on it or tried to (`relayLogins`, NIP-42), set from every relay
  snapshot.
- `Infrastructure/RelayTraffic.fs`: what goes between the app and its relays, as it goes, for the
  relay traffic panel (see Relay traffic). `recording` wraps Ndk's connector, so every connection
  is recorded: the messages sent (REQ, CLOSE, EVENT, AUTH), those received, and connections as
  they open and end (`Message`). A relay's EVENTs for one subscription make one entry while they
  come (`EventBatch`, within `batchGap`, 3 s, its newest `batchKept` events kept); an EOSE or CLOSED
  says how long the REQ took and how many events it brought (`Answer`). The newest `limit` (3,000)
  entries are kept. Written from Ndk's threads under a lock; `read` copies them, with a `version`.
- `Infrastructure/NdkClient.fs`: the app's wrapper around Ndk. `Handlers` receives the callbacks.
  `Owners` maps each subscription id to its account. `watch` polls a relay snapshot every second
  (`Snapshot`: the relays' statuses, counts, `RelaySubscriptions`, Ndk's `subscriptionsOn` for
  each connected relay, and `RelayLogins`, where an account logged in or tried to).
  `setSigner` gives Ndk an account's secret key to log in with (NIP-42), or takes it back;
  `removeAccount` does not (see Accounts: Adding and removing accounts).
  Ndk takes its all-EOSE and CLOSED callbacks when it is created (`createWith`), so they go through
  references (`AllEoseHandler`, `SubscriptionClosedHandler`) that `attach` sets.
  The spam filter is the rules of spam-rules.cel (see Spam rules in Settings), which `App.initWith`
  sets (`setSpamRules`) before anything connects: `createWith` leaves Ndk accepting everything.
  `spamRuleLanguage` is Ndk's variables and the app's (`appRuleVariables`): `subscription.search`,
  what Search finds (`isSearchSubscription`, ids prefixed "search-"), and `subscription.relay_feed`, a
  relay's feed (`isRelayFeedSubscription`, ids prefixed "notes-relay-"). `isUncurated` names both:
  the default rules accept them. Nothing shows hidden notes yet. `seenOn` gives the relays a note came from. `subscribeOn` also sends a subscription to the
  relays it names (up to 8), which Ndk connects for it, and `subscribeOnly` sends it to them alone.
  `subscribeWith` takes Ndk's `SubscriptionOptions`; `subscribeByOutbox` is `subscribeOn` with the
  outbox model (see Nostra.Ndk), which the thread subscription uses.
  What Ndk holds is read with `query` (filters, as relays are asked: a stored read asks Ndk what
  its subscription asks relays), `tryEvent` and `tryLatest` (an account's list, an naddr's newest
  version). `Filter.authors []` and `Filter.ids []` name nothing, so they match everyone's events:
  a read of an empty list of authors or ids must not ask.
  `Traffic` is the `RelayTraffic.Recorder` of its connections (`createWith` wraps the connector).
- `Infrastructure/SpamRulesFile.fs`: `spam-rules.cel`, next to the accounts file (`pathNextTo`): the
  spam rules, in CEL. The app ships with its default rules, `Nostra.Desktop/spam-rules.cel`, copied
  beside its binaries and its config.json (`shippedPath`); the first run, or one after the user
  removed the file, writes their text there (`load`). `ofText` gives what applies (`Loaded`,
  `Applied`): the file's rules when they have no problems, else the shipped ones, else none
  (everything accepted). `save` writes through a file beside it.
- `Infrastructure/NostrService.fs`: filters and subscriptions (`fetchAccountMetadata`,
  `subscribeMetadataOnly`, `subscribeEventsOnly`, `subscribeThread` (with `threadFilters`), `subscribeCounts` (with `countsFilters`), `subscribeSeenOn`,
  `subscribeAuthorPage`, `subscribeNoteList`, `subscribeFollowedArticles`, `subscribeLookup`, `subscribeSearch`, `fetchProfiles`, `fetchEvents`, `fetchFollowLists`,
  `subscribeNotifications`, `subscribeOwnReactions`, `fetchNotifiedNotes`, `fetchBookmarkedNotes`, `fetchQuotedArticles`, `subscribeMessages`,
  `fetchMessageRelays`; `noteFilter`, `hasHashtag`, and for an naddr `addressFilter`, over `Filter.address`),
  private messages (`messageRelaysOf`, `isGiftWrapFor`, `openGiftWraps`), reposts (read with Nostra's `Repost`;
  `heldByRepost`, the event a repost holds as a feed item, its signature checked),
  `subscriptionPurpose` (what one of the app's subscriptions is for, in words, by its id's prefix:
  a new kind of subscription needs a line there),
  `classifyEvent` (a follow list read with `FollowList.follows`, a relay list with `RelayList.relays`), `notificationOf` (with `mayNotify`, its cheap check), reactions, reposts and zap receipts
  (`zapOf`, from `Zap.ofReceipt`), zap invoices (`zapInvoice`, `Lnurl.zapInvoice` with a client of its own, and `subscribeZapReceipts`, see Zaps), `subscribeTagFeed` (see Tag feeds), signing `Publication`s (with proof of work; `AddressDeletion` deletes by address), NIP-05 (`lookupNip05`, `Nip05.lookup` with a client of its own), relay information documents
  (`fetchRelayDocument`, NIP-11: `RelayInformation.fetch`, its JSON indented), URL previews and full-size pictures
  for the image viewer (`downloadPicture`), uploads to the account's media servers (`uploadMedia`),
  the client of every picture download (`pictureClient`: a User-Agent, as some hosts refuse a
  request without one or drop it; HTTP/2; 10 s to connect and 30 s in all, where the pictures
  library waited 100 s),
  and the NIP-19 code other apps know an event of the feed by (`codeOf`, see Open with).
  - A link to a post on X (`tweetId`) is read with X's oEmbed API (publish.x.com/oembed): x.com's
    pages have their meta tags only for the crawlers X knows. Its picture is X's media preview
    (jf.x.com/images/media-preview/<id>), asked for only when the post has a pic.x.com link. The
    embed has no profile picture: the card shows the author's initial.
