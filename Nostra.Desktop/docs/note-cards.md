# Note cards and their content

## Header and reposts

- A note card's header has its author and its age. Its proof of work shows on its Event Info page
  (see Event Info). Reply, Repost, Quote, React and Edit (a pencil, last, on an article of the
  account's: see Editing an article) are icons, drawn as paths (React shows the
account's emoji once it reacted, see Reactions), with what was done with the note beside them (see
Counts), and so is the bookmark at its bottom right
(`NoteActions.bookmarkButton`, filled once bookmarked; also on the right of a thread's counts row; see
Mute list and bookmarks).
- A repost (kind 6, or a generic repost of an article, kind 16: `Repost.isKind`) is one
  card with the note it shares (`Feed.repostedNote`), as Amethyst
  draws a boost, not a card around a quote. The reposter's picture has the note author's,
  smaller, over its bottom right corner, in a ring of `Colors.contentBackground`
  (`repostPictures`). The column stays as wide as a note's, so the text lines up. The header has
  two lines: the reposter's name, "reposted" in green and the repost's age, then the author's
  name and the note's age. Then come the note's content and buttons. Its menu, a click and
  its reaction and counts (`FeedRows.yourReactionTo`, `countsFor`) are the note's. Until the note arrives, the reposter's line says it is
  on its way. The note a repost holds in its content (NIP-18: a kind 6 does as a rule), when
  it is the one the repost names and its signature holds (`NostrService.heldByRepost`), is
  cached by the feed as the repost arrives (`Feed.withHeldNote`, from `EventReceived` and
  `ThreadNotesReceived`, so in every list), and not asked of relays: a post a bridge (Mostr)
  brought from the fediverse is on the bridge's relays only. The card is keyed by the note it shows (`View.withKey`): it kept the handlers of
  its first render, and a click opened the repost's thread.

## Content: Markdown and NIP-19 links

- A note's content is read by `Markdown.parse` (headings, quotes, code, rules, nested list items,
  bold, italic, code, links and HTML entities), and the text in it by `Content.parseContent`
  (mentions, hashtags, links, images, videos, quoted notes, Lightning invoices and offers:
  `InvoicePart`, `OfferPart`, those `Bolt11.parse` and `Bolt12.parse` read; another stays text).
  Plain text reads the same. `Feed`
  caches both per note (`contentBlocks`, `contentParts`). A NIP-19 code (npub, nprofile, note,
  nevent, naddr) is read with "nostr:" before it (NIP-27) or bare, as many write it; in a link it stays
  part of the link. A bare one gives a published note its tags too (`Markdown.referenceTags`).
- A Markdown link to a NIP-19 code (`[↗](nostr:nevent1...)`, or the code bare) is a link, not a
  mention nor a quote (`Markdown.NostrLink`): articles cite their sources so, and one weekly
  digest had 223 such arrows to 212 notes by 109 authors (embedded, as habla.coracle.social
  does, the notes buried the text). `Feed.inlineNostrLink` draws its label as a Markdown link
  is drawn. A click (`Feed.LinkOpened`) opens a profile's page, a note's or an article's
  thread, and another event's author's page. The note is asked for as the pointer comes over
  it (`LinkHovered`, as a quote at the short cards' depth), so the click opens it at once;
  clicked before it is loaded, it opens as it arrives (`LinkOpening`, within `linkWait`, 20 s,
  `OpenLinked`: Home opens it where the click said, from the column the link was in,
  `LinkPlacement`). Nothing is asked for as the note that
  links shows. Its tip says what it names: the note's first words or the article's title
  once loaded (a row's `Events` carry them: `contentLinks`, `Markdown.linked`). Published, a
  link to a profile gives a "p" tag and a link to a note nothing (`Markdown.referenceTags`,
  which reads the note as Markdown: code tags nothing either). The compose box's quote cards
  leave links out too.
  A link or picture may have a title after its address (`![alt](url "title")`, not shown) or its
  address in angle brackets; a picture inside a link (`[![alt](picture)](link)`) is the picture.
  A link whose whole text is bold or italic (`[*site*](url)`) is drawn so. A space written as an
  entity (`&#x20;`) is no space to emphasis, as CommonMark reads it (a stand-in until emphasis
  is read: `withSpaces`), so `*More:&#x20;*` is italic. Headings of the first three levels (#,
  ##, ###) are drawn in their own color (`Colors.heading`, `Feed.headingStyle`): njump.me's
  pink, lighter on the app's grey. In white they did not stand out from an article's text.
  The others are bold in the text's color.

## Lightning invoices and offers, custom emoji, quoted notes

- A Lightning invoice (`Content.InvoicePart`) is a card (`LightningInvoice.card`, a `Component`
  keyed by the invoice): "Lightning Invoice" (and its network when not Bitcoin's), the amount in
  sats ("Any amount" when the payer chooses), its description, and until when it can be paid.
  "Pay" shows its QR code (`Bolt11.uri`) and a copy button, and turns to "Hide". The app pays
  nothing itself. Expired, it says so in the error color and Pay is disabled with the reason; a
  timer (`DispatcherTimer.RunOnce`, set as the card is made) turns it so as it expires on
  screen, hiding the QR code. A press on the card is its own: it opens no thread. Plain text
  says "[lightning invoice: 2,121 sats]". Zap receipts' amounts are read from the prefix
  alone (`Bolt11.amountMillisats`, by `Zap.ofReceipt`): a receipt names an invoice paid already.
  A Lightning offer (`Content.OfferPart`) has the same card (`LightningInvoice.offerCard`, both
  made by its private `view`): "Lightning Offer", its amount ("each" when one payment buys
  several; in another currency, "100.00 USD" with a line saying the wallet converts it), its
  description, "From" its issuer, and its expiry only when it has one. Its QR code holds
  `Bolt12.qrText`, and the hint says the wallet must pay BOLT12 offers: not every one does.
- Custom emoji (NIP-30): a ":shortcode:" the note's "emoji" tags name is drawn as its picture,
  20 high, in the line (`Feed.inlineEmoji`, cut out of the text runs by `CustomEmoji.split` as
  they are drawn, not parsed: the parse is cached by content alone). Notes, comments, quotes and
  private messages (`ChatMessage.Emoji`, given to `NoteCard.contentView`) draw them. They follow the
  note pictures' choice (folder `PictureCache.emoji`): not displayed, a shortcode stays text.
  `Common.customEmoji` draws one: its shortcode as text when its picture cannot be read (an SVG,
  a dead link: the loader's `IsLoading` ends without a picture). In the line it is lifted 3 px
  (a render transform, which changes no layout): on the text's bottom it sat under the letters.
  Profiles' custom emoji (names, about) are not drawn yet.
- Quoted notes are drawn as cards inside the note, two levels deep (`maxQuoteDepth`). The level
  below is a short card with the author and first lines, and so is a quote that has not arrived.
  `Feed.Model.QuotedNotes` maps each quoted note to its depth: a quoted note asks for its own
  quotes one level deeper. A quote not in Ndk is asked for once (`Feed.RequestEvents`, App's
  `QueueNoteFetches`, `NostrService.fetchEvents`) with the relays and author its nevent names:
  on the app's relays, those named, and by the outbox model where its author writes (a filter of
  its id and author). Asked of the app's relays alone, a note of a stranger's on relays the app
  does not use never came. A repost's note is drawn at the repost's level, so its depth is 0
  (`quotesBelow`), and a row (`FeedRows.feedRow`) counts the levels of what it carries from there
  too: counted from the repost, the cards two levels under a repost's note had no counts.
  Highlights (kind 9802) and articles can be quoted too (`isQuotable`).
- An naddr quotes an event by its address (`Content.AddressPart`): the newest of its versions.
  The feed's cache keeps each article under its address too (`NoteContent.addressKey`: the address's
  text in UTF-8, longer than an id), in the newest version it holds (`withCached`), so a quote
  shows an edited article as it is now. `NoteContent.quoteKey` is where the feed keeps what a part
  quotes, by id or by address (`EventCache`, `QuotedNotes`, a row's `Events`). An article quoted
  so is asked for by its author and "d" (`Feed.RequestArticles`, App's `cacheArticles`:
  Ndk's newest version, else `fetchQuotedArticles`, ids prefixed "quoted-", for the cache only,
  on the relays the naddr names and those its author writes to). An naddr of another kind (a
  relay list, a live event...) is not asked for: its short card names the kind and its author.
  Publishing gives it a "q" tag of the address with its relay, and a "p" tag of its author
  (`Markdown.referenceTags`, as NIP-18 allows). A note that quotes the account's article so
  notifies it as a mention: `quotedNoteOf` reads a "q" tag's event id only.
