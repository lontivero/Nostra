# Accounts

## Account startup ("metadata first")

0. `App.init` loads the saved accounts into Navigation (`withSavedAccounts`), and Home opens a
   column on the first account's feed. Without any, Home shows a welcome screen in its column
   (`WelcomePage`), with the form to add one (`Navigation.addAccountForm`, which the sidebar's
   "+ Add account" shows too, both bound to the same text): an nsec, an npub, an nprofile, a hex
   public key, a NIP-05 address or an ncryptsec (with its password, see Key passwords). An
   address is looked up first
   (`LookUpAccount`, App's `lookupNip05`, answered with `AccountAddressResolved`, ignored once
   the text changed) and adds a read-only account (`AccountAdded`: its session opens). "Generate
   a new key" makes one (Adding and removing accounts, below).
1. `StartSession` (sent once Ndk is attached) connects the relays and opens every account's
   session (`openSession`, see Multiple accounts), which runs `NdkClient.addAccount`,
   `setSigner` and `fetchAccountMetadata`, then sends the stored profile, contacts, relay list,
   media servers, message relays and search relays, and opens its private messages (see Private
   messages). Then it opens the feeds the columns show (`openFeed`).
2. When an account's contacts arrive, `NostrContactsReceived` keeps them (`Account.Following`)
   and fills its feed again while a column shows it (`startFeed`: the stored notes, and
   `subscribeMetadataOnly` for the authors Ndk lacks metadata of, the `FeedLoad`'s `Metadata`).
   Another author's feed is filled the same way from the list Ndk holds. It also asks for the
   account's follows' follow lists (`fetchFollowLists`, ids prefixed "follows-", once per author
   and account: the session's `FollowListsAsked`), which Ndk keeps for the web of trust; the app
   drops them.
3. Its EOSE (`MetadataEoseReceived`, matched to its `FeedLoad`) starts `subscribeEventsOnly` for
   the notes and reposts (kinds 1 and 6), at once when Ndk holds every author's profile and relay
   list. Each feed has one such subscription (`FeedLoad.Notes`, through `subscribeFeedNotes`): a
   follow list arriving later (the stored one at startup, then a newer one from a relay) closes
   the ones made before, and the metadata subscription still pending for the earlier list. Both
   stayed open before, and relays sent every note twice.
   It asks for the notes of the last 2 days, but of an author every relay answered for already
   (`FeedLoad.Answered`, set as the subscription's all-EOSE comes, `FeedNotesAnswered`) only for
   what came since the newest note the feed lists (`FeedLoad.notesSince`). With one `since` for
   all, an author just followed showed none of their notes older than the feed's newest, and at
   startup, when the account's own new note came before its follow list, the feed missed every
   older note of whom it follows.
4. Missing notes and profiles are batched: `QueueNoteFetches` and `QueueProfileFetches`, then the
   `FetchQueued*` messages after 300 ms.

## Multiple accounts

Every account is live at once: there is no account shown, nothing switches.
- Each account has a session (App's `Session`, in `Model.Sessions` by its key's hex; `sessionOf`,
  `withSession`, `mapSession`), opened once by `openSession` (at `StartSession`, or as it is added)
  and kept while the app runs, or until the account is removed: its Notifications, Messages,
  Bookmarks, Articles (and its load), Search (with its `Lookup` and `WordsSearch`), Settings
  (its own tabs), its subscription of gift wraps and the follow lists asked for its web of trust.
  The messages of its pages name it
  (`NotificationsMsg (account, msg)`, `MessagesMsg`, `BookmarksMsg`, `ArticlesMsg`, `SearchMsg`,
  `SettingsMsg`, and `FromNotifications`... for what their cards open), and so do the handlers
  (`handleSettingsExternal account`...). What is the app's (`AppSettingsMsg`,
  `handleAppSettingsExternal`) is in `Model.AppSettings`. An account's events (`NostrListReceived`
  by its author, `NotificationReceived`, `GiftWrapReceived`, `AccountMetadataEnded` by the
  subscription's owner) go to its session; once it is removed (Adding and removing
  accounts), the handlers drop what still comes for it, as they find no session.
- Ndk holds every account (`NdkClient.addAccount`), with its own subscriptions (metadata,
  notifications, own reactions, messages), and logs in (NIP-42) as each with its key
  (`NdkClient.setSigner`, at `openSession`); `followSecretKey` (which wraps `update` like
  `saveAccounts`) tells it when an account is given its key or stripped of it, and opens its
  messages and reads its lists' private items again.
- What is published is signed as the account the action names (`publish model account`,
  `deleteReactions`, `publishPrivateList`, `uploadToMediaServers`): its key, its proof of work and
  its client tag. Each `Delivery` names its author, whose Settings shows what came of it.
- Accounts without a secret key are read-only, and so are locked ones, whose key is saved with a
  password not typed yet (`Signing`, see Key passwords). Every action that needs the key stays
  where it is, disabled, with `Common.needsSecretKey`'s reason on hover (`Common.blockedBy`:
  `noSecretKey`, or `lockedKey` for a locked account): the note cards'
  actions (for the account the card acts as), the compose button (when no account has its key),
  an author page's Message, Follow and Mute, the Messages page's Start, Edit profile. Settings'
  lists disable their boxes, with the reason in a note, and hide their rows' buttons, as they do
  while `Searching`.
- `AppUpdate.update` wraps the real update (`updateModel`) with `saveAccounts`: when an update changes
  what is saved (an account added, given or stripped of its key or its password, or removed, the
  account the compose box wrote as), the file is rewritten.
  Secret keys are saved as nsec without encryption, unless the user gave the account a password
  (see Key passwords). Open gaps are listed in `Nostra.Desktop/multi-account-gaps.md`.

## Adding and removing accounts

- "Generate a new key", under the account form's "Add account" (`Navigation.GenerateKey`), puts
  a new nsec in the form's box, hidden as a typed one is, with a note that says to keep a copy.
  It is added as a typed nsec is, with a password or none (see Key passwords), so it never
  reaches the disk unencrypted when given one. `Navigation.Model.Generated` holds its public
  key while the box holds it (typing forgets it): the account added from it is a new one
  (`AccountCreated` in place of `AccountAdded`), and App opens its Settings > Account besides
  its feed, where its key can be copied and its profile written. Nothing is published for it.
- Settings > Account's "Remove account" card (after the Secret key card) asks to confirm
  (`Settings.ConfirmingRemoval`, forgotten with the tab or the account), saying what is lost: its
  secret key, when the app has one, which the card above can copy. Confirmed, App's
  `RemoveAccount` (in `AppHome`) closes its columns first, then its session
  (`AppSessions.closeSession`).
- Its columns (`Home.AccountRemoved`, with the accounts left): every column that acts as it
  closes (its feed and pages, and what was opened from them), with what App asked for them; App
  settings stays, acting as the first account left. The other columns lose its pages from their
  Back and the cards set to act as it ("On behalf of"), and keep their instance otherwise. The
  compose box writes as the first account left that can publish, or as none
  (`Compose.withoutAccount`: an edit of its article is dropped), and a zap it was paying closes.
  Without an account left, the welcome screen shows.
- Its session (`closeSession`): Ndk loses its signer (`setSigner` None, which `removeAccount`
  keeps) and the account (`NdkClient.removeAccount`, which closes the subscriptions it owns and
  the relays nothing else needs); its search of words, sent to its search relays alone
  (`subscribeOnly`, owned by no account), is closed here. Navigation drops it (`removeAccount`),
  `saveAccounts` writes the file without it, and its proof of work and client tag
  (settings.json), notifications seen and messages read go, each file written only when it held
  some. What it published before, being mined or waiting for its members' relays, is still sent.
  Ndk keeps its events, as other accounts may show them.

## Acting as an account

What is done in a column is done as its account; a card can be set to
act as another, and the compose box names the account it writes as.
- A column's `Acting` (`Feed.Actor`: `Account`, and `OnBehalfOf`, the cards set to another account
  by the hex of their note's id) is handed to its views as a feed focused on it
  (`Feed.actingAs column.Acting model.Feed`, compared by reference: the column keeps the instance).
  `Feed.acting` is the column's account, `Feed.actingFor note` a card's. Every account the cards
  can act as is a `Feed.AccountView` in `Feed.Model.Accounts`, in the sidebar's order (App's
  `withAccounts`, which wraps `update`): its name, picture, whether it has its key, what its mute
  list hides, its bookmarks, why its lists cannot change, whom it follows (`Followed`) and its
  color, each computed once per version of its list (`ConditionalWeakTable`s). `Feed.mutes`,
  `signing`, `canPublish` and `exceptMuted` read the acting account's.
- A card's actions carry the account they are done as (`ReplyRequested (account, note)`,
  `RepostRequested`, `QuoteRequested`, `ReactRequested`, `UnreactRequested`,
  `BookmarkRequested`, `MuteRequested`), and so do Home's messages to App (`PublishNote`,
  `PublishReply`, `React`, `Unreact`, `Repost`, `ChangeBookmark`, `ChangeMute`, `ChangeFollow`,
  `ChangeAccountRelay`, `MessageTo`, `UploadMedia`). An author's or a relay's page acts as its
  column's account (`HomeView.AccountLists` of that account, App's `listsOf`).
- "On behalf of", in a card's menu after the opening items (`Feed.onBehalfOfItem`, shown with two
  accounts or more), lists the column's account first ("this column's"), then the others, read
  only and locked ones marked, the acting one checked. One chosen (`Feed.ActAs`, Home's `ActingChanged`) sets
  the card in the column's `OnBehalfOf` until the column's account is chosen again; the card is
  then framed in that account's color (2 px, always as thick), and all it does is done as it.
- Colors: `Colors.accountColorAt index key`, by the account's place in the sidebar: the first
  eight get hues far apart (two keys can give close hues, `Colors.accountColor`, which the
  others get). The sidebar's line on an account's left, a column head's line and picture, a
  card set to the account and the compose box writing as it share it.
- The compose box writes as `Compose.Model.Account`: "As" and a button with the account's picture
  and name, whose popup lists the accounts (`composeAsChoice`; those without their key disabled
  with the reason). It starts with the account it wrote as last (saved as the accounts file's
  `Current`), or the first with its key (`Compose.openingAccount`). Reply and Quote set it to the
  card's account. The proof of work, the uploads and the publication follow it.
- A feed (`FeedPage feedOf`) lists the notes of `feedOf` and whom they follow; acting as the
  column's account, it may be any author's ("Feed" on their page opens theirs).
