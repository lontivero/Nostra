# Spam rules in Settings (App settings > Spam, `SpamRulesEditor.fs`)

What judges what relays send
(Ndk's spam filter, see Spam rules) is the rules of spam-rules.cel (`SpamRulesFile`), written in CEL:
the user edits them here or in any editor.
- The default rules (the shipped file): a relay's feed accepted, then the accounts and their
  follows; notes and comments (kinds 1 and 1111) hidden when dated over 15 min ahead, with over 30
  mentions or 20 hashtags; what Search finds accepted; notes and comments with a link ("http") by
  an author none of the account's follows follows hidden (`author.followers < 1`): a stranger's
  note without one shows. The F# filter they replaced hid every stranger's note.
  `SpamRulesTests.fs` checks they read and judge so. A change to them changes the user's file only
  on its first run, or with "Restore defaults".
- `App.initWith` loads the file, before anything connects, and sets its rules
  (`NdkClient.setSpamRules`); a file with problems is not applied: the shipped rules are, and the
  tab says so in the warning color (`status`).
- The tab: the file's path (copyable), what applies, the text in a monospace box, checked as it is
  typed (`check`: `SpamRules.parse`, a millisecond or two), the problems under it in red (a click
  puts the caret at the place: `goTo`, the box found by its name), and Save (written and applied:
  App's `SaveSpamRules`, answered with `Loaded`; disabled with the reason while there are problems),
  Revert, "Reload from file" (`ReloadSpamRules`: read again and applied, for an edit made
  elsewhere: the file is not watched) and "Restore defaults" (the shipped text in the box). Applying
  rules makes Ndk judge the hidden events again: those accepted now arrive.
- "Reference" shows beside the box what conditions read (`SpamRules.variablesOf`, with types and
  descriptions) and what they can do (examples), and opens the language's definition.
