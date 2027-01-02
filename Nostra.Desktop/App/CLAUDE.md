# Nostra.Desktop/App

The app's model, update, view and startup, one module per part, in compile order (a module uses
only those before it):

- `App.fs` (`App`): `Model` (`[<ReferenceEquality>]`, see Gotchas), `Msg`, each account's
  `Session`, the records of what the app asks of the relays (`FeedLoad`, `TagFeedLoad`, `NotesLoad`, `Lookup`,
  `Counts`, `Delivery`, `MessageWrap`, `PendingMessage`), `init` and `initWith`, and what the parts
  share: `sessionOf`, `mapSession`, `accountOf`, `secretOf`, `openFrom` and `showPage` (what a
  page's card opens shows in Home), `writeRelaysOf`, `readRelaysOf`, `hintsFor`, `cacheNotes`,
  `saveSettings` and `savedSettingsOf` (settings.json).
- `AppPublishing`: `publish` and `publishEvent` (proof of work, the client tag), the relays'
  answers (`Delivery`; `deliveryShown` tells Settings' list editors), uploads to media servers.
- `AppFeeds`: what a feed asks of the relays (`startFeed`, `openFeed`, `stopFeed`; see Accounts),
  and a tag feed (`startTagFeed`, `refreshTagFeeds`; see Tag feeds).
- `AppAuthors`: profiles as they arrive (`receiveProfile`), their pictures, `authorDetails`.
- `AppNotifications`; `AppMessages` (NIP-17: gift wraps opened, messages sent); `AppSessions`
  (`openSession` and `closeSession`, the sidebar's messages, `StartSession`, the accounts' own
  lists as they arrive, accounts' keys given, opened and unlocked: `SetAccountKey`, `unlockWith`,
  see Key passwords).
- `AppNoteLists` (lists of notes, the Articles page); `AppHome` (`handleHomeExternal`, and
  `RemoveAccount`: its columns close, then `AppSessions.closeSession`, see Accounts); `AppCounts`;
  `AppPages` (threads, authors' and relays' pages, Event Info); `AppSearch`; `AppBookmarks`;
  `AppSettings` (both scopes: `SettingsMsg` and `AppSettingsMsg`); `AppRelays` (Ndk's snapshots,
  the relays' logs, the traffic panel).
- `AppUpdate`: `update`: `updateModel` sends each message to its part, then come the steps that
  follow every update (`saveAccounts`, `askRelayDocuments`, `withAccounts`, `followSecretKey`,
  `followPages`).
- `AppView`: the window's content. `AppEvents`: `initializeNostrClient`, Ndk's callbacks as
  messages (see Event flow). `AppProgram.fs`: `AppProgram` and `MainWindow`.

A new message is a case of `Msg`, handled in its part's `update`, and named in `updateModel`'s
match beside the others of that part. That match names every case, so one it lacks is a warning
(FS0025); a part's `update` ends with `| _ -> model, Cmd.none`, so a case sent to the wrong part is
dropped without a word.

A helper several parts use goes in the earliest of them, or in `App.fs`. `handleHomeExternal` is
`AppHome`'s: the parts that call it (`AppPages`, `AppBookmarks`, `AppSettings`) come after it.
