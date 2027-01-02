# Settings (`Settings.fs`)

## Tabs and Settings > Account

- Settings' tabs (`Settings.SettingsTab`, declared in their order) are shared by two scopes
  (`Settings.Scope`, `Scope.tabs`; `Settings.view scope`). An account's Settings
  (`AccountSettings`, "Settings of X", in its session) has Account, which it opens on, Relays
  (its lists: Your relays, Message relays, Search relays), Follows, Feeds (its tag feeds, see Tag
  feeds), Muted (see Mute list and bookmarks), Media and Publishing (its proof of work and client
  tag). App settings (`AppSettings`, App's `Model.AppSettings`, a column of its own) have Relays (the shared
  relays), Spam (see Spam rules in Settings), Content (pictures, Open with), Zaps (the amounts
  the zap button offers, see Zaps) and Appearance
  (empty yet). A tab the scope lacks shows its first. `Settings.Model` still holds both parts:
  App reads the app's (pictures, shared relays, spam rules, applications, zap amounts) from
  `Model.AppSettings` only.
- Settings > Account is the account's own author page (`Author.content`, see Author page): its
  banner, name, follows, public key, nprofile, relays and events, with a "Secret key" card after
  the nprofile, its nsec in bech32 and hex with a QR code. The nsec is masked until "Show"
  (`ShowSecretKey`, reset on tab or account change); a read-only account gets a box to enter its
  nsec or ncryptsec instead, and a locked one a box for its password. Its password is set,
  changed and removed there (see Key passwords). A "Remove account" card follows it, which asks
  to confirm (see Accounts: Adding and removing accounts).
  `Settings.Model.Profile` is its `Author.Model`, set as its session opens; App reads its
  details again at each relay snapshot while the tab is shown (Settings' column open), and as its column
  opens (`accountPageDetails`), and ends its search with the account's lists (`accountListsSearched`).
  What it opens goes in Settings' column or right of it (see Columns) (`Settings.Open`, `Settings.Inspect`, `Settings.ShowList`): the
  account's notes for "Notes" (`Feed.ViewNotes`), and for an Info of its Events a list's page or
  Event Info, as on an author's page. "Edit profile" and "Broadcast" follow "Notes" and
  "Articles" (see Profile).

## Proof of work (an account's Settings > Publishing)

Each account has a number of bits (0 to
`ProofOfWork.maxBits`, 32) of NIP-13 proof of work for the events it publishes: notes, replies,
reposts, reactions and their deletions, its profile and its lists of media servers, follows and relays. The authorizations sent to media servers (kind
24242) get none.
- App keeps them by account (`Model.ProofOfWork`, `ProofOfWork.ofAccount`), saved in settings.json.
  `openSession` copies the account's into its Settings' `ProofOfWork`, which the card shows;
  `ProofOfWorkChanged` comes back through the `SettingsMsg` branch of update, which saves the file.
  It is disabled for an account without its secret key.
- The input is `Common.proofOfWorkInput` (a `NumericUpDown`), in Settings and in the compose box.
  It hears the values the view sets too, which are the model's already.
- `NostrService.signPublication` takes the bits; `Event.withProofOfWork` (in Nostra) adds the "nonce"
  tag `["nonce", n, bits]`, trying nonces on every core but one. Only the nonce changes between
  tries: what is hashed before and after it is serialized once. On 16 cores, 20 bits take ~0.1 s,
  24 bits 1-3 s; each bit doubles it.
- App's `publish` sends `MinePublication` when there are bits: it runs off the UI thread with a
  `CancellationTokenSource` (`Model.Mining`, a `Mining` each) and answers `PublicationMined`, which
  publishes the event. Home shows a line for each with a Cancel (`CancelMining`, then
  `StopMining`); a canceled note goes back to the compose box (its `onFailure`), and a canceled
  list says so in its author's Settings. Settings > Media says when its list is being computed.

## Client tag (an account's Settings > Publishing)

Each account's events say they were published
with the app, `["client", "Nostra"]` (NIP-89, `NostrService.clientName`; the app publishes no
handler information, kind 31990, so the tag has no address), unless the account left it out: NIP-89
asks apps to let users, as it tells everyone which app they use. The events that get proof of work
get it: notes, replies, comments, reposts, reactions, deletions, the profile and the lists. Private
messages do not (nor logins and media servers' authorizations).
- `signPublication`'s `namesClient` puts it with `ClientTag.replace` (in Nostra: the app's tag,
  last, or none), before the proof of work, which is of the whole event. A list published again
  keeps its other tags, but not the "client" tag of the app that published its previous version.
- App keeps the accounts that left it out (`Model.WithoutClientTag`, `ClientTagChoice`), saved in
  settings.json. `openSession` copies the account's choice into its Settings' `NamesClient`;
  `NamesClientChanged` comes back through the `SettingsMsg` branch of update, which saves the file.
- Its switch is drawn as the pictures' choices are (`Common.switch`), disabled without the
  secret key: faded, the choice still shown (Fluent drew every disabled button alike).
