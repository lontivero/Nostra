# Reactions (NIP-25)

The react button (`NoteActions.reactButton`), after Quote on every note card a
reply can be made to (`acceptsActions`) and in a thread's counts row, is a face, or the account's
emoji once it reacted. A click opens a picker under it (a `Popup` drawn in the window, as the
mentions list): 👍 (published as "+"), 👎 ("-"), ten common emoji (`reactionEmoji`), a box for any
emoji (`typedReaction`: one text element, not a letter, digit or mark) and, once it reacted,
"Remove". A click on an emoji's chip in a thread does the same with that emoji. Cards show no counts.
- `Feed.ReactRequested`: the account's own emoji again takes its reaction back (`Feed.Unreact`); another
  emoji replaces it (`Feed.React` with the reactions it replaces). NIP-25 allows several reactions
  to a note; the app keeps one, and deletes all the earlier ones (`NoteInteractions.reactionsBy`).
- App's `Home.React` publishes `Reaction` (e, p and k tags, the note's first relay as the hint;
  for an article an "a" tag too, so the reaction counts for every version)
  with the account's proof of work, also to the relays the note was seen on; `Home.Unreact` and a
  replacement publish a `Deletion` (NIP-09, kind 5, "e" and "k" tags), also to the relays that sent
  the reactions. `publishEvent` hands both to the feed at once: Ndk does not pass on what is published from here.
- `Feed.Model.ReactionsById` finds a reaction's note when it is deleted; `DeletedReactions` keeps
  the ids each author asked to delete, so a reaction that arrives after its deletion does not count.
  Only the reaction's author can delete it.
- Each account's reactions and deletions: `openSession` sends the ones Ndk stored, and
  `subscribeOwnReactions` (ids prefixed "reactions-", 500 of each, kept until Ndk removes the
  account) brings the rest, those made in other clients too. A deletion from any subscription goes
  to the feed (`DeletionEvent`, `Feed.ReactionsDeleted`).
- A row acts as its column's account, or the one its card is set to (see Acting as an account):
  `Feed.Model.Accounts` holds each account's view, set after every update (App's
  `withAccounts`). A row carries `YourReactions` (that account's, by note: its own and those it quotes) and
  `Signing`; without the key (or with it locked) the react button is disabled with the reason, as are Reply,
  Repost and Quote (buttons and menu items), the thread's counts and its emoji chips, and
  `Feed.update` ignores them.
- Emoji alone (the button, the picker, the chips) use `Common.emojiFont`, the color emoji fonts
  first: DejaVu Sans holds the smileys and drew them in monochrome. A character followed by U+FE0F
  (❤️) is drawn without the selector (`emojiShown`): with it, Avalonia drew a white heart. What is
  published keeps it.
- A custom emoji reaction (NIP-30: ":shortcode:" and its "emoji" tag) has its picture in
  `Reaction.EmojiPicture` (`CustomEmoji.ofReaction`), drawn by `Common.reactionGlyph` in the react
  button, the thread's chips (grouped by emoji and picture) and Reactions tab, and notifications
  (`Reacted`). A click on its chip reacts with it: `ReactRequested` carries the picture, and
  `NostrService.Reaction` adds the "emoji" tag. The picker has no custom emoji.
- `Tag.findEvents` reads an "e" tag's first value only. It read them all, and a reaction naming
  the note's author after the relay hint (as NIP-25 says) was filed under that key, as a note id.
