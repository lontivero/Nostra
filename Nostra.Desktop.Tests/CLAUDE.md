# Nostra.Desktop.Tests

xUnit + FsUnit tests of the desktop app's pure update functions: a model, messages, the model
and the messages for App that come out. Run with `dotnet test Nostra.Desktop.Tests` (about 2 s
once built); the pre-commit hook runs them with the others.

- `Fixtures.fs`: people (`person ()`), their notes and replies as the feed gets them (`note`,
  `reply`, through `NostrService.toFeedEvent`), and `run update msgs model`.
- `FeedTests.fs`: `Feed.update`: what a feed lists, caches and holds while scrolled down.
- `ComposeTests.fs`: `Compose.update` (the compose box: sending, uploads, quotes, what it asks
  for), and through `Home.update` what reaches App.
- `ColumnTests.fs`: `Home.update`: opening pages here and right, Back, moving, maximizing and
  closing columns, and what App is asked to watch.
- `FeedLoadTests.fs`: `App.FeedLoad.notesSince`: which authors a feed asks the notes of, since when.
- `ZapTests.fs`: through `Home.update`, a zap of a note or a profile, public or private, from the
  amount chosen or typed to the invoice, paid (by the payee's server alone), failed or expired; App settings > Zaps (`Settings.update`) and its amounts in settings.json.
- `ArticleEditTests.fs`: editing an article: `Compose.update` (the edit, what it sets aside), the
  feed's Edit through `Home.update`, and the new version in `NoteList` and Home's threads and Back.
- `AccountTests.fs`: accounts generated (the sidebar's form, `Navigation.update`) and removed:
  `Home.update`'s columns and compose box, Settings > Account's confirmation, and what App writes
  (`AppUpdate.update`: the accounts file, settings.json).
- `TagFeedTests.fs`: tag feeds: Settings > Feeds (`TagFeeds.update`: created, refused, changed,
  deleted), a tag feed's notes (`Feed.update`), Home's choice (`Home.update`) and what App saves.
- `NotificationTests.fs`: `NostrService.notificationOf`: what an event tells the account it tags
  (quotes by nevent or naddr, mentions, generic reposts of its article).
- Prefer a test here to an `.fsx` check (see `Nostra.Desktop/docs/scripted-checks.md`) when what
  changed is decided by an update: it runs in milliseconds and stays. Private functions are out
  of reach: test through `update` and the public helpers (`Feed.feedList`, `Home.withNewAccount`).
- `AppUpdate.update` needs an Ndk (`NdkClient.createWith` in a temp folder, with an offline connector)
  and an accounts file in a temp folder: `App.init` uses the user's real one.
