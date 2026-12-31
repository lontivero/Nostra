# Lists' pages (`ListPage.fs`)

A list an author published, shown as it reads, in a column of its
own (`ListPage`): the accounts a follow list follows (newest first, with a filter, the ones the
column's account follows too marked "You follow"; a click opens their page), the relays of a relay
list with their use (a click opens the relay's page) or the servers of a list of media servers.
Its rows are Settings' (`EventLists`) without their buttons. Its title row has the kind of
list, an Info that opens Event Info for the event (`Feed.ViewEventInfo`) and its ✕, and under it whose
list it is (a click opens their page) and when they published it.
- Info on a list in an author page's Events sends `Feed.ShowList` (an event id), which goes up to
  App as Home's `ShowList`; App finds the event (`NdkClient.tryEvent`) and sends `Feed.ViewList`,
  which makes Home open it in the page's column or right of it (`Feed.OpenList`). From Settings > Account it goes through
  `Settings.ShowList` and App's `showInHome`, from Settings' column.
- The page shows the event it was opened with: a newer version that arrives later does not replace
  it. `followsOf`, `relaysOf` and `serversOf` read the event (a follow list once: reading keys is
  slow). Opening it asks for the profiles of the newest `ListPage.profilesWanted` (200) follows
  (`Feed.ProfilesWanted`): the others show their npub. Home asks a relay list's relays for their
  documents (`relaysShown`).
- Settings' lists are not opened here: Settings shows them, and their Info opens Event Info.
