# Relay traffic (`TrafficPanel.fs`)

A panel at the bottom of the window, under the pages and
right of the sidebar, so the app stays usable over it: what the app sends to its relays and what
they answer, as it goes, from `RelayTraffic`. A click on the sidebar's summary of the relays opens
and closes it (`Navigation.RelayTrafficToggled`, App's `TrafficMsg`); so does its ✕. Its top edge
resizes it (up to 80% of the window, `Resize`, as the compose box's bar does).
- On the left, the relays (those Ndk holds and those the log names, connected first) with their
  status dot, the subscriptions they get now and the messages recorded; a click shows that relay's
  traffic alone (`ChooseRelay`).
- "Log": an entry a line (time, ↑ sent or ↓ received, the message as relays name it, the relay,
  what it says), the newest at the bottom, following what comes while it shows the bottom. A click
  expands it (`ToggleEntry`): a REQ's purpose, owner, filters in words (`SubscriptionViews`), its
  answer (EOSE or CLOSED: when, after how long, how many events) and its JSON; an EVENT sent and
  the relay's OK; a batch of received EVENTs by kind, its newest events each with an Info (Event
  Info, `InspectEvent`: the event itself, which Ndk may not hold); the relay opens its page. A box
  finds entries by what they say or the ids they name, and chips hide kinds of messages
  (`Category`: subscriptions, received events, publishing, logins, connections). "Pause" stops
  reading the log, which still records.
- "Subscriptions": what each relay gets now, from the store's `relaySubscriptions` (the last relay
  snapshot's), by subscription: on how many relays and their progress; expanded, the relays (each
  colored by its progress, opening its page) grouped by the filters they got, as the outbox model
  gives each its part.
- App keeps `Model.Traffic`. While the panel is open and not paused, MainWindow's subscription
  ("relay-traffic") looks at the recorder's version every 300 ms on the UI thread and sends
  `TrafficPanel.Read` when it changed. Closed, the panel is not drawn: its place in the content's
  grid stays, empty.
- The log's rows are a `VirtualList`. `rowsOf` keeps the rows of the last render while the entries,
  filters and expanded entries are the same (`lastRows`): the list then skips them.
