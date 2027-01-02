# Nostra, the protocol library

No dependencies. What it holds:

- keys, events and tags
- filters (NIP-50 search: `Filter.search`; the versions of what an naddr names: `Filter.address`; `Filter.matches` whether an event matches a filter, as NIP-01 says relays judge it)
- NIP-19 (`Shareable`, naddr included; `Shareable.codeFor` and `codeOf`, the code other apps know an event by: a profile's npub, a replaceable or addressable event's naddr, else its nevent)
- NIP-13 proof of work (`Event.proofOfWork`, mined with `Event.withProofOfWork`)
- NIP-11 relay information (`RelayInformation`; `fetch` asks a relay for its document, with the Accept and User-Agent relays want)
- NIP-02 follow lists (`FollowList`: who a list follows, and following or unfollowing an author while keeping its other tags)
- NIP-65 relay lists (`RelayList`: its relays and their use, changing one while keeping the other tags, and `parseUrl` for what a user types)
- lists of "relay" tags (`RelayTags`, NIP-51: the relays someone receives private messages on, kind 10050, or searches on, kind 10007 `Kind.SearchRelays`)
- profiles (`Profile`; `Profile.Fields` reads and changes the text fields of a kind 0's content, keeping its other fields as written, and the deprecated `displayName` and `username` with theirs)
- NIP-51 lists with private items (`Lists.fs`: `PrivateItems` encrypts a list's private tags for its author with NIP-44 and reads them, NIP-04 too; `MuteList`, kind 10000 `Kind.MuteList`, its authors, hashtags, words and threads; `BookmarkList`, kind 10003 `Kind.Bookmarks`, its notes and articles: `BookmarkList.Item`, a note by its id ("e"), an article by its address ("a"), every version; `InterestSet`, kind 30015 `Kind.InterestSet`, a title and hashtags, `hashtag` normalizing one, `deletedBy` the sets a deletion names)
- NIP-25 reactions (`Event.createReaction`, with an "a" tag for an event with an address; `Reaction.create` adds a custom emoji's picture; read with `Reaction.reactedEvent`, the last "e", `reactedAuthor`, the last "p", `reactedAddress` and `emojiPicture`)
- NIP-18 reposts (`Event.createRepost`; generic reposts, `Kind.GenericRepost`, kind 16: of an event other than a text note, such as an article, `Event.createGenericRepost`; `Repost.create` picks the kind; read with `Repost`: `isKind` 6 or 16, `sharedEvent`, `heldEvent` the event its content holds when it is the one named and its signature holds, `sharedAuthor`, `sharedKind`, `sharedAddress`, the "a" of either kind)
- NIP-57 zap receipts (`Zap.ofReceipt`: who paid, how much, from the invoice's prefix (`Bolt11.amountMillisats`) or else the amount the request asked, the comment and the event zapped, by its id and its address, `Address`: the receipt's "a" or its request's, and `Invoice`, its bolt11) and zap requests (`Zap.createRequest`, kind 9734, of a `Zap.Target`, an event or a profile: relays, amount, lnurl, p, and for an event e, a, k; private ones, `Zap.Privacy`, as Damus and Amethyst make them: `createPrivateRequest` signs with `privateKey`, made from the payer's key, the target and the time, and puts the payer's kind 9733 request, NIP-04-encrypted for the payee, in "anon" as "pzap1…_iv1…"; `openPrivate` reads it with the payee's or the payer's key, checked as Amethyst checks it; a receipt of an anonymous or private zap has no `Sender`)
- LNURL-pay (`Lnurl`: `payUrl` of a lightning address, LUD-16, an LNURL, LUD-01, or lnurlp://, LUD-17; `encode`; the pay request, LUD-06, `readPayRequest` and `accepts` its bounds; `invoiceUrl` and `readInvoice`, checked for the amount asked; `zapInvoice` does it all, with a zap request, public or private, when the server `allowsNostr`, else a plain invoice; `Receipter`, the key its receipts must be signed with)
- NIP-05 addresses (`Nip05`: `parse` what is typed, `lookup` the key a domain gives a name, following no redirection, as NIP-05 says) and NIP-09 deletion requests (`Event.createDeletionRequest`, and by address `createAddressDeletionRequest`)
- NIP-22 comments (`Event.createComment`: "A"/"E", "K", "P" name the root, "a" and "e", "k", "p" the parent; a comment on a comment keeps its root)
- threads (`ThreadTags`, NIP-10 and NIP-22: a note's or comment's `parent`, `root` and `references`, and `rootTag` the root tag a reply copies, which `Event.createReplyEvent` writes)
- events' addresses (`Event.addressOf`, `Event.address`: "kind:pubkey:d", NIP-01, read with `Event.parseAddress`; `Event.hasAddress` whether an event is a version of one)
- kinds by their number (`Kind.isReplaceable`, `isAddressable`, `isEphemeral`) and which version of a replaceable or addressable event replaces another (`Event.replaces`: the later, or of one second the lower id, as relays keep them; `Event.newestVersion` of several; `Event.replacementTime` dates a new version in whole seconds, after the one it replaces)
- NIP-30 custom emoji (`CustomEmoji`: `ofTags` the pictures of an event's "emoji" tags by shortcode, `split` a text where it writes one, `ofReaction`, `tag`)
- NIP-89 client tags (`ClientTag`: `create` the tag of an app known by its name, `ofTags` what one says, `replace` an event's with another or none)
- NIP-42 logins (`Event.createAuthentication`, kind 22242, sent with `RelayClient.authenticate` as `CMAuth`; a relay's challenge is `RMAuth`)
- NIP-49 secret keys encrypted with a password (`EncryptedSecretKey`, an ncryptsec: `encrypt`,
  `decrypt`, `parse`, `toString`; `KeySecurity`, the key security byte). scrypt and
  XChaCha20-Poly1305 come from BouncyCastle (.NET has neither). The password is NFKC-normalized
  (`passwordBytes`); .NET's invariant globalization mode returns text as it is, so a password
  that is not ASCII is refused there (`PasswordNotNormalizable`) rather than derived otherwise
  than other apps do. `decrypt` takes a fraction of a second at `defaultLogN` (16, 64 MiB);
  keys costlier than `maxLogN` (22, 4 GiB) are refused. Tests: `EncryptedSecretKeyTests.fs`,
  with the spec's example.
- private messages (see below)
- note content (`Content`, `Markdown`; `Markdown.withoutHtml`; `Markdown.referenceTags` the tags a note needs for what its Markdown shows)
- NIP-23 articles (`Article`, kind 30023 `Kind.Article`: `ofTags` its "d" (`Identifier`), title, summary, picture and first publication, `text` its Markdown without HTML, `body` its blocks without the title heading and picture its head shows, `newVersion` the new version of an edit: the same "d" tag, its other tags kept, those of its text made again)
- relay client (it sends a User-Agent, `Client.userAgent`: nostr.wine refused a websocket without one, with 403)
- Blossom media servers (`Blossom`, see below)
- Lightning invoices and offers (`Bolt11`, `Bolt12`, see below)

## Blossom (`Nostra/Blossom.fs`)

Blossom servers keep files ("blobs") by their SHA-256 (specs: github.com/hzrd149/blossom, the BUDs).
- A user's servers are a replaceable event, kind 10063 (`Kind.BlossomServerList`, BUD-03): "server"
  tags in order, the most trusted first. `createServerListEvent`, `serversOf` (`servers` of its tags),
  `withServers` (a list's tags with other servers, its other tags kept). `parseServer` reads
  what a user types (a host alone is https); `serverText` drops the trailing slash.
- No account on the server: each request carries an authorization, a kind 24242 event
  (`createAuthorization`, BUD-11) with a "t" verb, an "expiration" and, for an upload, the blob's "x"
  hash. It goes in `Authorization: Nostr <token>`, the event's JSON in base64url without padding
  (`authorizationHeader`), as the spec and its reference client (blossom-client-sdk) send it.
- `upload` is BUD-02's `PUT /upload` (BUD-13's newer `PUT /<sha256>` is not used yet), with a
  `BlobDescriptor` for an answer. `uploadToFirst` tries a list of servers in order until one takes
  the blob. `UploadError`: `Refused` (status and X-Reason), `Unreachable`, `UnexpectedAnswer`.
- The HTTP exchange runs in a `task`: through `Async.AwaitTask` a refused connection arrives as an
  `AggregateException` and a timeout cancels the computation instead of being caught.
- `imetaTag`: the NIP-92 tag a note gives a file it links to ("url", "m", "x", "size", then the
  server's BUD-08 "nip94" fields such as "dim" and "blurhash").
- Tests: `BlossomTests.fs`, against fake servers on localhost (`HttpListener`).

## Lightning invoices and offers (`Nostra/Bolt11.fs`, `Nostra/Bolt12.fs`)

BOLT11 (github.com/lightning/bolts, 11-payment-encoding.md): a bech32 string, its prefix "ln", the
network ("bc", "tb", "tbs", "bcrt") and the amount with its multiplier ("lnbc21210n": 21,210
nano-bitcoin, 2,121 sats), then its date, tagged fields and the payee's signature.
- `Bolt11.parse` reads one, with "lightning:" before it or not, in either case (not mixed), into an
  `Invoice`: amount in millisats (None: the payer chooses), date, `ExpiresAt` ("x", an hour by
  default), description ("d"; None when empty or only its hash, "h"), payment hash and payee.
  It refuses what a wallet must: a wrong checksum, amount ("p" not whole millisats) or signature
  (checked against "n", low-S, or recovered), not exactly one "p" and one "s", not one "d" or
  "h", fixed-length fields of another length, a description that is not UTF-8. Feature bits
  ("9") are left to the wallet: a list of known features would refuse newer wallets' invoices.
- The prefix's "1" is not the separator: bech32's is the last "1" (`Bech32.decode` takes the first,
  right for NIP-19 only).
- `Bolt11.uri` is what a QR code holds: "LIGHTNING:" and the invoice in uppercase (the alphanumeric
  mode, fewer modules).
- Tests: `Bolt11Tests.fs`, with the spec's vectors (`TestData/bolt11-invoice-test.json`).

BOLT12 offers (`Nostra/Bolt12.fs`, 12-offer-encoding.md): a code to pay any number of times; the
wallet asks the issuer for an invoice of its own each time. "lno1" and a TLV stream in bech32's
letters, without a checksum, which "+" and the spaces after it may split. Invoices and invoice
requests ("lni", "lnr") travel between wallets, not in notes: they are not read.
- `Bolt12.parse` reads an `Offer`: `Amount` (`Millisats`, or `InCurrency` in the currency's smallest
  unit, which the issuer converts), description, issuer, `ExpiresAt` (None: it does not expire),
  `QuantityMax`, network (from its chains; None for one the app does not know). It refuses what a
  wallet must not answer: fields out of order or outside 1-79 and 1000000000-1999999999, unknown
  even fields, fields cut short, text that is not UTF-8, keys that are no points (the issuer's,
  the blinded paths'), an amount of zero or without a description, a currency without an amount,
  no issuer key and no path, empty chains, bech32 padding over 4 bits. Feature bits are left to
  the wallet, as for BOLT11.
- `Bolt12.qrText`: the offer in uppercase, as the spec advises for QR codes, without "lightning:".
- Tests: `Bolt12Tests.fs`, with the spec's vectors (`TestData/bolt12-offers-test.json`,
  `bolt12-format-string-test.json`).

## Private messages (`EncryptedPayload.fs`, `GiftWrap.fs`, `PrivateMessage.fs`)

NIP-17 messages, sealed as NIP-59 says, encrypted as NIP-44 says. Specs: github.com/nostr-protocol/nips.
- `EncryptedPayload` is NIP-44 v2: `conversationKeyOf secret other`, `encryptFor secret recipient
  text` (a random nonce), `decryptFrom secret sender payload`. Texts of 1 to 65535 bytes. `unpad`
  read the length with byte arithmetic, and every text of 256 bytes or more failed: the spec's
  long-message vectors (`encrypt_decrypt_long_msg`) and its invalid payloads are tested now.
- `Rumor` (in `GiftWrap.fs`): an event that is never signed, with its NIP-01 id (`Rumor.create`
  dates it in whole seconds; `Rumor.decoder` computes the id again and ignores a "sig").
- `GiftWrap.create secret recipient now rumor`: the seal (kind 13, no tags, signed by the author,
  the rumor encrypted for the recipient) in a gift wrap (kind 1059, `["p", recipient]`, signed by a
  key made for it alone), both dated up to 2 days back at random (`maxDateShift`). `unwrap` opens
  one and refuses a seal whose signature fails or whose author is not the rumor's: anyone can seal
  a rumor that names someone else.
- `PrivateMessage.create sender receivers createdAt replyTo subject content`: the kind 14 rumor
  ("p" for each receiver, "e" for the message it answers, "subject"). A room is its author and its
  receivers (`members`, `roomKey`: their keys sorted, joined by commas). `wrapForMembers` makes a gift
  wrap for each member, the sender included, whose copy keeps it for its other clients.
- `PrivateMessage.Relays`: the kind 10050 list (`Kind.DirectMessageRelays`) of the relays someone
  receives messages on, as "relay" tags. It reads and writes them with `RelayTags`. NIP-17 sends a gift wrap there and nowhere else, and not at
  all to someone without the list. Kind 15 (`Kind.FileMessage`) is known, not read or written.
- Tests: `PrivateMessageTests.fs`, with the specs' examples (`TestData/nip17-*.json`, `nip59-*.json`).
