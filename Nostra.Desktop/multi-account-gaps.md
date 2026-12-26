# Multi-account: gap analysis

Written 2026-12-22, against commit 029a42b (branch `desktop-on-ndk`), and updated the same day
when adding and switching accounts was done, and on 2026-12-23 when accounts were saved. Line
numbers are left out: they change too often.

**Goal:** Nostra.Desktop must be a multi-account Nostr client. The user can create more than one
account and switch between them, and a switch updates everything: feed, account, settings, etc.

**Verdict:** usable. Accounts can be added from an nsec, an npub or a hex public key, switching
rebuilds what the app shows for the new account, and the accounts and the one shown last are
saved. A few pieces of state still need one source per account (see below).

## What works

- `Account` holds its own `SecretKey`, `Relays` and `Following` (`Infrastructure/Types.fs`).
  `Account.parseKey` reads an nsec (the account can publish), an npub or a 64-character hex public
  key (read only), also as a `nostr:` link. An account is named after its npub until its profile
  arrives; `receiveProfile` then gives it its profile's name and picture.
- The switcher opens above the current account in the sidebar. It lists the accounts ("Read only"
  under those without a secret key) and has a box to add one. Adding an nsec for an account
  already listed gives it the key. Adding an account switches to it.
- `Navigation.Model` keeps `Accounts` and the public key of the current account
  (`CurrentAccount: AuthorId option`); `Navigation.currentAccount` looks the account up, and
  `Navigation.updateAccount` changes it in one place. `SwitchAccount` carries a public key.
- A switch rebuilds the session (`App.leaveAccount`, then `App.showAccount`):
  - Ndk removes the old account, which closes its subscriptions and the relays only it needed,
    and adds the new one.
  - Cleared: feed notes, follows and dialog, the compose draft, notifications, bookmarks, the
    Search result, what Settings > Account showed, pending metadata subscriptions, queued note
    fetches.
  - Kept, being the same for every account: profiles and pictures, the feed's event cache, link
    previews, relays, deliveries, stats.
  - The new account's profile, contacts, relay list and stored notes are loaded from Ndk, then
    fetched from relays, as at startup.
- Whether the account can publish (Home, Settings > Account) comes from the current account's
  `SecretKey`, not from a flag of its own.
- `NdkClient` remembers the account each subscription was made for. Notes from the subscriptions
  of an account no longer shown are dropped: relays keep answering closed subscriptions for a while.
- Contact lists and relay lists are only applied when they belong to the current account.
- The accounts are saved whenever they change (`App.saveAccounts`), and loaded at startup. The
  accounts not shown are named after the profiles Ndk stored.
- Settings > Account shows the current account's npub, nprofile and nsec, each as bech32, hex
  and a QR code, with copy buttons.

## Gaps

### 1. Accounts are saved, but not protected

- Done: the accounts are saved in `accounts.json` (`Infrastructure/AccountStore.fs`) with the
  account shown last, which is shown again at the next launch. A first launch shows no feed until
  an account is added.
- Secret keys are saved as nsec without encryption, in a file only the user can read. The user
  chose this for now; encrypting them with a password (NIP-49 ncryptsec: scrypt and
  XChaCha20-Poly1305) was considered and put off. .NET has ChaCha20-Poly1305 but neither scrypt
  nor XChaCha20, so it needs a package or an implementation checked against the NIP's test vector.
- Accounts can't be removed, and a new key can't be generated.
- A hex string is always read as a public key: a hex secret key is not accepted.

### 2. What an account keeps while not shown

Sessions are rebuilt on each switch, so switching back loses the scroll position, and a draft is
dropped rather than kept for its account. Keeping one session per public key would keep them, and
would let accounts not shown keep their notifications. That needs the `App.Model` split below.

### 3. Follow state is kept in several places

`Account.Following`, `DomainStore.Contacts`, `Home.FollowedAuthors` and Settings' `Follows` (the
account's follow list as published, which every change goes through). All are set from the
account's list (`NostrContactsReceived`), from Ndk's store, its relays or a change made here, so
they agree; one source per account, with the others computed from it, would still be simpler.

### 4. Relays (done)

Resolved: Settings > Relays has two lists. "Your relays" is the account's relay list (NIP-65),
which each account has its own of: it can be changed (add, remove, Read and Write) and broadcast as
the follow list can, and a relay's page adds it to the list or takes it out. "Shared relays" is the
app's fixed list, the same for every account, which can only be turned off.

### 5. Events seen first by another account

Ndk passes each event on once, with the id of the first subscription that brought it. When two
accounts follow the same author, the second account gets the author's notes from Ndk's store when
it is shown (`NostrContactsReceived` reads them), not from its own subscription. A note that
arrives through the old account's closing subscriptions right after a switch is dropped by the
app and not passed on again by Ndk, so it shows up only when the account is shown next.

### 6. Follows aren't published (done)

Resolved: Settings > Follows and an author's Follow/Unfollow change the account's follow list
(kind 3), published at once, and Broadcast sends it again. Changes wait until the relays answered
for the account's list, so a stored list cannot replace a newer one published elsewhere.

### 7. Ndk assumes one user (done)

Resolved: Ndk now has a single relay pool and a set of accounts instead of `CurrentUser`. Each
relay records why it is open (chosen by the app, in an account's relay list, publishing) and is
closed once it has no reason left, so an account's relays go away when it is removed or its relay
list changes. `FetchContactProfiles` takes the account and uses that account's contacts.

## Suggested shape

- **Split `App.Model`** into a shared part (Ndk, profile and picture caches, event cache, link
  previews, stats) and one session per account (feed, home, notifications, bookmarks, follows),
  if sessions are to be kept rather than rebuilt (see 2).

Suggested order:

1. Removing accounts and generating keys; encrypting saved secret keys (NIP-49) when wanted.
2. One source for follow state (3).
3. Keeping sessions, if switching back should keep the feed as it was.
