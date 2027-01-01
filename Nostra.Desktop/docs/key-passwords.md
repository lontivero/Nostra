# Secret keys saved with a password (NIP-49)

An account's secret key can be saved encrypted with a password, as NIP-49's ncryptsec
(`EncryptedSecretKey`, in Nostra: scrypt and XChaCha20-Poly1305 from BouncyCastle). Each account
has a password of its own, or none; one typed at startup opens every account it was set for.

- `Account.Encrypted` holds the ncryptsec of a key saved with a password. The accounts file then
  holds `encryptedSecretKey` and never the nsec, even while the key is unlocked
  (`AccountStore`): an nsec found beside an ncryptsec is left out, and the next save drops it.
  Protecting a key rewrites the file, but a copy of the nsec may remain on the disk or in a
  backup; the key security byte (`KeySecurity.Insecure` for the keys this app had or was given
  as nsec) says so, and the key's card repeats it.
- `Account.signing` tells what an account can do: `Signing.Ready` (its key is here), `Locked`
  (saved with a password not typed yet) or `NoKey` (read only). Rows, views and Settings'
  lists carry it in place of a bool, and `Common.needsSecretKey signing action` gives the reason
  a disabled action shows: `Common.lockedKey` for a locked account, `Common.noSecretKey` for a
  read-only one. A locked account reads as any other: its session, feeds, notifications and
  lists open at startup. What needs its key (messages, the private items of its lists, NIP-42)
  comes when it is unlocked: `followSecretKey` sees its key appear (see Accounts).
- The prompt over the columns (`Unlock.fs`, shown at startup while an account is locked: App's
  `Model.Unlock`) asks for a password, tried on every locked account at once
  (`KeyPasswords.unlock`, at most 4 at a time, as scrypt takes 64 MiB and ~0.3 s at log_n 16).
  It says what it opened and why it did not open the others (`Unlock.Tried`), and hides once
  none is locked. "Later" hides it; the 🔒 beside a locked account in the sidebar shows it again.
  A key that opens but is another account's is refused.
- Settings > Account's Secret key card (see Settings) has four states: a plain key ("Protect
  with a password", asked twice), a key with a password (its ncryptsec too, "Change password",
  "Remove password"), a locked key (a box for its password, tried on that account alone:
  `UnlockSecretKeyWith`, `AppSessions.unlockWith (Some account)`) and no key (a box for an nsec,
  with a password to save it encrypted or none, or for an ncryptsec and its password).
- The account form (`Navigation`) takes the same: `Common.keyPasswordBoxes` shows what the key
  typed wants (`KeyPasswords.wanted`: nothing for a public key, an optional new password typed
  twice for an nsec, its password for an ncryptsec). `KeyPasswords.submission` checks them, and
  App resolves it (`KeyPasswords.resolve`: encrypts with a new password at log_n 16, or opens an
  ncryptsec) off the UI thread, then answers `AccountKeyResolved`. An nsec given a password is
  encrypted before the accounts file is written, so it never reaches the disk as it is.
- Keys are saved as `SetAccountKey (account, secret, encrypted)`: both together, so a save never
  sees one without the other.
- Passwords are NFKC-normalized as the NIP says. .NET's invariant globalization mode leaves
  text as it is, so there a password that is not ASCII is refused
  (`KeyEncryptionError.PasswordNotNormalizable`) rather than encrypted in a form another client
  would not open.
- Tests: `KeyPasswordTests` (Nostra.Desktop.Tests) and `EncryptedSecretKeyTests` (Nostra.Tests,
  with the NIP's test vector). A scripted check starts the app with locked accounts
  (`Setup.locked`, see Scripted checks).
