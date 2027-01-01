# Multi-account: gap analysis

Written 2026-12-22, against commit 029a42b (branch `desktop-on-ndk`), and updated the same day
when adding and switching accounts was done, on 2026-12-23 when accounts were saved, and on
2026-12-31 when every account became live at once. Line numbers are left out: they change too
often.

**Goal:** Nostra.Desktop must be a multi-account Nostr client. The user can have more than one
account, see their feeds side by side, and what is done in a column is done as its account.

**Verdict:** usable. Every saved account is live at once, with its own session: its feed,
notifications, messages, bookmarks, articles, search and Settings. Nothing switches. Columns
act as an account, a card can be set to act as another ("On behalf of"), and the compose box
names the account it writes as. Removing accounts and protecting saved keys are still missing
(see below).

## What works

- `Account` holds its own `SecretKey`, `Relays` and `Following` (`Infrastructure/Types.fs`).
  `Account.parseKey` reads an nsec (the account can publish), an npub, an nprofile or a
  64-character hex public key (read only), also as a `nostr:` link. An account is named after
  its npub until its profile arrives; `receiveProfile` then gives it its profile's name and picture.
- The sidebar lists every account, each with its color, its count of new notifications and
  unread messages, and under it, when expanded, its pages (Articles, Notifications, Messages,
  Bookmarks, Search, Settings). A click on an account opens its feed. "+ Add account" adds one;
  adding an nsec for an account already listed gives it the key. "App settings" holds what is the
  same for every account: the shared relays, the spam rules, pictures and Open with.
- Each account has a session (`App.Session`), opened once by `openSession` (at startup, or when
  added) and kept while the app runs. Ndk holds every account, with its own subscriptions
  (metadata, notifications, own reactions, messages), and logs in (NIP-42) as each with its key.
- Each feed column lists the notes of `feedOf` and whom they follow (`Feed.Model.Lists`); a note
  goes to every list whose authors hold its author, whatever subscription brought it.
- Each column acts as an account (`Column.Acting`). What its cards do (reply, repost, quote,
  react, bookmark, mute) and what its author and relay pages change (follow, mute, relay list,
  message) is signed as that account: its key, proof of work and client tag. A card can be set to
  another account from its menu ("On behalf of"), until set back; it is framed in that account's
  color meanwhile.
- The compose box writes as `Compose.Model.Account`, chosen in the box; Reply and Quote set it to the card's
  account. It is saved as the accounts file's `Current`.
- Read-only accounts (no secret key) show every action that needs the key disabled, with the
  reason on hover.
- The accounts are saved whenever they change (`AppUpdate.saveAccounts`), and loaded at startup.

## Gaps

### 1. Accounts are saved, but not protected

- Secret keys are saved as nsec without encryption, in a file only the user can read. The user
  chose this for now; encrypting them with a password (NIP-49 ncryptsec: scrypt and
  XChaCha20-Poly1305) was considered and put off. .NET has ChaCha20-Poly1305 but neither scrypt
  nor XChaCha20, so it needs a package or an implementation checked against the NIP's test vector.
- Accounts can't be removed, and a new key can't be generated. Removing one now means closing its
  session (its subscriptions, Ndk's account and signer), its columns or their acting as it, and
  cards set to act as it.
- A hex string is always read as a public key: a hex secret key is not accepted.

### 2. What an account keeps (done)

Resolved: sessions are kept for every account, so nothing is lost by looking at another
account's column: each keeps its scroll position, notifications and messages. One compose box
is shared, and writes as the account it names.

### 3. Follow state is kept in several places

`Account.Following`, `DomainStore.Contacts` and Settings' `Follows` (the account's follow list as
published, which every change goes through). All are set from the account's list
(`NostrContactsReceived`), from Ndk's store, its relays or a change made here, so they agree;
`Feed.AccountView.Followed` is computed from `Account.Following`. `DomainStore.CurrentUser` and
`isFollowedByCurrentUser` are left from the single-account app and set by nothing.

### 4. Relays (done)

Resolved: each account's Settings > Relays has its relay list (NIP-65), message relays and search
relays; App settings > Relays has the app's fixed shared relays, which can only be turned off.

### 5. Events seen first by another account (done)

Resolved: Ndk still passes each event on once, with the first subscription that brought it, but
the feed puts a note in every list whose authors hold its author, so two accounts that follow the
same author both get it. Notifications and gift wraps are checked for every account, whatever
subscription brought them.

### 6. Follows aren't published (done)

Resolved: Settings > Follows and an author's Follow/Unfollow change the account's follow list
(kind 3), published at once, and Broadcast sends it again. Changes wait until the relays answered
for the account's list, so a stored list cannot replace a newer one published elsewhere.

### 7. Ndk assumes one user (done)

Resolved: Ndk has a single relay pool and a set of accounts. Each relay records why it is open
(chosen by the app, in an account's relay list, publishing) and is closed once it has no reason
left.

## Suggested order

1. Removing accounts and generating keys; encrypting saved secret keys (NIP-49) when wanted.
2. One source for follow state (3), and removing `DomainStore.CurrentUser`.
