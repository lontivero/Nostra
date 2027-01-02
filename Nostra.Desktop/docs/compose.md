# The compose box

Its state, messages and update are `Compose` (`Views/Compose.fs`), which Home holds
(`Home.Model.Compose`, its messages in `Home.ComposeMsg`); `ComposeBox` draws it. It asks the
feed for what its text quotes and links to (`Compose.QuotesWanted`, `PreviewsWanted`) through Home.

- The compose box is hidden until the round accent-colored "+" button in Home's bottom-left
  corner (over whichever column is there) opens it (`OpenComposer`, `Compose.Model.Open`). It then
  sits above the columns. It writes as `Compose.Model.Account` (see Acting as an account), its
  border in that account's color while there are several. When no account has its secret key
  the button is disabled, and so are Attach and Send.
- It opens by itself for a reply, a quote, an article's edit or a failed publish (`RestoreDraft`,
  `RestoreEdit`), and closes on send or cancel. What is sent is trimmed.
- Editing an article of the account's (see Editing an article): `Compose.Model.Editing`
  (`ArticleEdit`) holds the version published and its title, summary and picture, in boxes above
  the text (`articleFields`, always there and hidden otherwise, so the text box keeps its place),
  and the text is its Markdown. It writes as the article's author: the account picker, "+",
  `ComposeAs` and a quote keep it, and a reply does not start. "Publish edit" sends
  `PublishArticleEdit`; the preview draws the article as its new version will show. What the box
  held, a note being written, waits (`SetAside`) and comes back once the edit is published or
  cancelled, as a failed note that comes back meanwhile does.
- A picture or video pasted in it, dropped on it or chosen with "Attach" is uploaded to the
  media servers of the account it writes as (see Media servers).
- "PoW", right of "Preview", is the note's proof of work in bits: the account's (see Proof of
  work) until changed for this note (`Compose.Model.ProofOfWork`, reset on send or cancel).
- "Preview" (`ToggleComposerPreview`, `Compose.Model.Preview`, kept for the next note) shows over
  the buttons how the note will look, as it is typed: `NoteCard.noteCard` draws the trimmed text as
  a note of the account it writes as (`composePreview`, a `FeedEvent` with a zero id), with a bar in
  place of its buttons, at most 360 high (it scrolls). It takes no clicks (a click on a card
  opens its thread). Mentions show the names of the store's profiles too. Its link cards are
  asked for (`Feed.PreviewsWanted`, the links `NoteContent.previewUrlsOf` gives) once something
  follows the link, so a link being typed is not fetched at each letter, and all of them when
  the preview opens.
- Mentions (`Mentions.fs`): an "@" that starts the text or follows a space lists, in a popup
  under it, up to 8 authors whose profile the app has (the store's and the feed's,
  `Feed.knownProfiles`) and whose display name, name or NIP-05 address (whole, or its name
  alone; the domain for "_@") matches what follows: names starting with it, then a word of a
  name, then anywhere (lowercase, without accents); the followed
  first. The arrows move the choice, Tab or Enter (or a click) put the author's
  `nostr:nprofile` (with 2 of their write relays, from App's `writeRelaysOf`) in place of the
  "@word", Escape closes the list for that "@". Publishing makes a "p" tag of each mention
  (`Markdown.referenceTags`).
- `Mentions.watch` follows the text, the caret and the focus, and sends `Compose.MentionTyped`
  when the "@word" at the caret changes; it places the popup by the "@" (`PlacementRect`,
  from the `TextPresenter`'s layout): under it when the list fits there or there is more room
  there than above, else above, and no taller than that room (the list scrolls).
- The popup is drawn in the window (`ShouldUseOverlayLayer`). A popup window of its own is
  placed by screen coordinates, which XWayland reports wrong: Avalonia squeezed the list to a
  few pixels to fit the screen it thought the window was on. In the window, Avalonia's
  positioner does not shorten a popup (it flips one only when it fits whole): Mentions places it.
- The list's keys are handled on the tunnel phase, before
  the box would move the caret or add a line, from the `Mentions.Menu` the view keeps in the
  box's `Tag`. The items are not focusable and act on the press, so the box keeps the focus.
- Quote (`Feed.StartQuote`, `Compose.startQuote`) adds the note's nevent (`Feed.quoteReference`, with its author, kind
  and 2 relays; an article's naddr, with 2 relays) under the text, after an empty line where the
  caret starts, unless the text quotes it already. Publishing turns each note the text quotes into
  a "q" tag (of its address, for an naddr) and a "p" tag for its author (`Markdown.referenceTags`).
- Under the text, a short card (`NoteBody.shortQuoteCard`; an article's title) for each note the text
  quotes, or article by naddr, pasted ones too, with an × that takes it out of the text (`RemoveQuote`). Those not loaded are asked for
  (`Feed.QuotesWanted`), as quoted notes: they stay out of the feed.
- `Compose.Model.Height` is the height of its text: the box grows around it with the reply banner and
  the quote cards. The bar along its bottom edge resizes the text. During the drag the text's `Height` is set
  directly; on release, `ResizeComposer` stores the height in the model (`Height`).
