namespace Nostra.Desktop

open System
open Avalonia
open Avalonia.Controls
open Avalonia.Controls.Primitives
open Avalonia.FuncUI
open Avalonia.FuncUI.DSL
open Avalonia.FuncUI.Types
open Avalonia.Input
open Avalonia.Interactivity
open Avalonia.Layout
open Avalonia.Media
open Avalonia.VisualTree
open Nostra
open Nostra.Client
open Nostra.Desktop.Store
open Nostra.Desktop.SubscriptionViews
open Styles

/// The relay traffic panel, at the bottom of the window under the pages, which stay usable: what
/// the app sends to its relays and what they answer, as it goes (`RelayTraffic`), each message
/// expandable, and the subscriptions each relay gets now with their filters. The sidebar's
/// summary of the relays opens and closes it.
module TrafficPanel =

    type Tab =
        | LogTab
        | SubscriptionsTab

    /// The kinds of messages, each shown or hidden in the log
    type Category =
        /// REQ, CLOSE, and the relays' EOSE, CLOSED and COUNT
        | SubscriptionMessages
        /// The EVENTs relays send
        | ReceivedEvents
        /// The EVENTs the app sends, and the relays' OK
        | Publishing
        /// NIP-42: the relays' challenges, the app's AUTH, and their OK
        | Logins
        /// Connections as they open and end, NOTICEs and what could not be read
        | Connections

    let private categories = [
        SubscriptionMessages, "Subscriptions", "REQ and CLOSE, and the relays' EOSE, CLOSED and COUNT"
        ReceivedEvents, "Events", "The events relays send (EVENT), grouped while they come"
        Publishing, "Publishing", "The events the app sends (EVENT), and the relays' answers (OK)"
        Logins, "Logins", "Logins (NIP-42): the relays' challenges, the app's AUTH, and the answers (OK)"
        Connections, "Connections", "Connections as they open and end, the relays' NOTICEs, and what could not be read"
    ]

    type Model = {
        Open: bool
        /// Of the panel, which its top edge resizes
        Height: float
        Tab: Tab
        /// The entries as last read, the oldest first, and the version they are of
        Version: int64
        Entries: RelayTraffic.Entry[]
        /// The log is not read while paused
        Paused: bool
        /// The entries shown expanded, by id
        Expanded: Set<int64>
        /// The relay whose traffic is shown, or all of them
        Relay: string option
        /// What the entries shown say
        Search: string
        Hidden: Set<Category>
        /// The subscriptions shown expanded, by id
        ExpandedSubscriptions: Set<string>
    }

    type Msg =
        | Toggle
        | Close
        | Resize of height: float
        | ShowTab of Tab
        /// The log as the recorder holds it now
        | Read of version: int64 * RelayTraffic.Entry[]
        | TogglePause
        | Clear
        | ToggleEntry of int64
        | ChooseRelay of string option
        | SearchChanged of string
        | ToggleCategory of Category
        | ToggleSubscription of string
        | OpenRelay of string
        | Inspect of Event

    type ExternalMsg =
        | NoOp
        /// The recorder is to forget what it holds
        | ClearLog
        /// A relay's page, opened in Home
        | ShowRelay of string
        /// An event, shown in Event Info
        | InspectEvent of Event

    let minHeight = 140.0

    // Of the window's height, so the pages stay usable
    let private maxShare = 0.8

    let init () = {
        Open = false
        Height = 320.0
        Tab = LogTab
        Version = -1L
        Entries = [||]
        Paused = false
        Expanded = Set.empty
        Relay = None
        Search = ""
        Hidden = Set.empty
        ExpandedSubscriptions = Set.empty
    }

    /// Whether the log is to be read as it changes
    let isReading (model: Model) = model.Open && not model.Paused

    let private toggle value set = if Set.contains value set then Set.remove value set else Set.add value set

    let update (msg: Msg) (model: Model) : Model * ExternalMsg =
        match msg with
        | Toggle -> { model with Open = not model.Open }, NoOp
        | Close -> { model with Open = false }, NoOp
        | Resize height -> { model with Height = max minHeight height }, NoOp
        | ShowTab tab -> { model with Tab = tab }, NoOp
        | Read (version, entries) ->
            if model.Paused then model, NoOp else { model with Version = version; Entries = entries }, NoOp
        | TogglePause -> { model with Paused = not model.Paused }, NoOp
        | Clear -> { model with Entries = [||]; Expanded = Set.empty }, ClearLog
        | ToggleEntry id -> { model with Expanded = toggle id model.Expanded }, NoOp
        | ChooseRelay relay -> { model with Relay = (if model.Relay = relay then None else relay) }, NoOp
        | SearchChanged text -> { model with Search = text }, NoOp
        | ToggleCategory category -> { model with Hidden = toggle category model.Hidden }, NoOp
        | ToggleSubscription id -> { model with ExpandedSubscriptions = toggle id model.ExpandedSubscriptions }, NoOp
        | OpenRelay relay -> model, ShowRelay relay
        | Inspect event -> model, InspectEvent event

    // ---------------------------------------------------------------------------------------
    // What the messages say

    let private clock (at: DateTime) = at.ToLocalTime().ToString "HH:mm:ss.fff"

    let private duration (span: TimeSpan) =
        if span.TotalSeconds < 1.0 then $"{int span.TotalMilliseconds} ms" else $"{span.TotalSeconds:F1} s"

    let private oneLine (text: string) (most: int) =
        let line = text.ReplaceLineEndings " "
        if line.Length <= most then line else line.Substring(0, most) + "…"

    let private shortId (id: EventId) = (EventId.toHex id).Substring(0, 12)

    // A subscription by its id, and what it is for
    let private named (subscriptionId: SubscriptionId) =
        match NostrService.subscriptionPurpose subscriptionId with
        | Some purpose -> $"{subscriptionId} — {purpose}"
        | None -> subscriptionId

    // What a filter asks for, on one line
    let private filterSummary (filter: SubscriptionFilter) =
        [ match filter.Search with Some words -> $"search \"{words}\"" | None -> ()
          if not filter.Kinds.IsEmpty then "kinds " + (filter.Kinds |> List.map (int >> string) |> String.concat ",")
          if not filter.Ids.IsEmpty then countOf filter.Ids.Length "id" "ids"
          if not filter.Authors.IsEmpty then countOf filter.Authors.Length "author" "authors"
          if not filter.PubKeys.IsEmpty then $"#p {filter.PubKeys.Length}"
          if not filter.Events.IsEmpty then $"#e {filter.Events.Length}"
          for Tag (name, values) in filter.Tags do $"#{name} {values.Length}"
          match filter.Since with Some since -> "since " + clock since | None -> ()
          match filter.Until with Some until -> "until " + clock until | None -> ()
          match filter.Limit with Some limit -> $"limit {limit}" | None -> () ]
        |> function [] -> "every event" | parts -> String.concat " " parts

    let private answerText (answer: RelayTraffic.Answer) =
        let events = countOf answer.Events "event" "events"
        match answer.After with
        | Some after -> $"after {duration after}, {events}"
        | None -> events

    // The label of a message, as relays name them, and its color
    let private labelOf (message: RelayTraffic.Message) =
        match message with
        | RelayTraffic.Req _ -> "REQ", Colors.link
        | RelayTraffic.Close _ -> "CLOSE", Colors.muted
        | RelayTraffic.Publish _ -> "EVENT", Colors.warning
        | RelayTraffic.Auth _ -> "AUTH", Colors.primaryButton
        | RelayTraffic.Events (_, batch) -> (if batch.Count = 1 then "EVENT" else $"EVENT ×{batch.Count}"), Colors.success
        | RelayTraffic.Eose _ -> "EOSE", Colors.success
        | RelayTraffic.Closed _ -> "CLOSED", Colors.warning
        | RelayTraffic.EventOk (_, true, _) -> "OK", Colors.success
        | RelayTraffic.EventOk (_, false, _) -> "OK false", Colors.error
        | RelayTraffic.Notice _ -> "NOTICE", Colors.warning
        | RelayTraffic.Challenge _ -> "AUTH", Colors.primaryButton
        | RelayTraffic.CountAnswer _ -> "COUNT", Colors.success
        | RelayTraffic.Unreadable _ -> "UNREAD", Colors.error
        | RelayTraffic.Connecting -> "CONNECT", Colors.muted
        | RelayTraffic.Connected -> "OPEN", Colors.success
        | RelayTraffic.ConnectFailed _ -> "FAILED", Colors.error
        | RelayTraffic.Disconnecting -> "DISCONNECT", Colors.muted
        | RelayTraffic.Ended None -> "ENDED", Colors.warning
        | RelayTraffic.Ended (Some _) -> "LOST", Colors.error

    // What a message says, on one line
    let private summaryOf (message: RelayTraffic.Message) =
        match message with
        | RelayTraffic.Req (id, filters) ->
            let asked = filters |> List.map filterSummary |> String.concat " | "
            $"{id} · {asked}" + (NostrService.subscriptionPurpose id |> Option.map (fun purpose -> $" — {purpose}") |> Option.defaultValue "")
        | RelayTraffic.Close id -> named id
        | RelayTraffic.Publish event -> $"{NoteContent.kindName event.Kind} {shortId event.Id} · {oneLine event.Content 120}"
        | RelayTraffic.Auth _ -> "The app logs in (NIP-42)"
        | RelayTraffic.Events (id, batch) ->
            let kinds = batch.Kinds |> Map.toList |> List.map (fun (kind, count) -> $"{kind} ×{count}") |> String.concat ", "
            $"{id} · kinds {kinds}"
        | RelayTraffic.Eose (id, answer) -> $"{id} · {answerText answer}"
        | RelayTraffic.Closed (id, reason, _) ->
            if String.IsNullOrWhiteSpace reason then $"{id} · without a reason" else $"{id} · {oneLine reason 200}"
        | RelayTraffic.EventOk (id, accepted, message) ->
            let said = if String.IsNullOrWhiteSpace message then "" else $": {oneLine message 200}"
            $"""{shortId id} {(if accepted then "taken" else "refused")}{said}"""
        | RelayTraffic.Notice notice -> oneLine notice 300
        | RelayTraffic.Challenge _ -> "The relay asks for a login (NIP-42) to give or take some things"
        | RelayTraffic.CountAnswer (id, count) -> $"{id} · {count:N0}"
        | RelayTraffic.Unreadable error -> oneLine error 300
        | RelayTraffic.Connecting -> "Connecting"
        | RelayTraffic.Connected -> "Connected"
        | RelayTraffic.ConnectFailed error -> $"Could not connect: {oneLine error 200}"
        | RelayTraffic.Disconnecting -> "The app closes the connection: nothing needs the relay now"
        | RelayTraffic.Ended None -> "The relay closed the connection"
        | RelayTraffic.Ended (Some error) -> $"The connection was lost: {oneLine error 200}"

    let private directionMark (message: RelayTraffic.Message) =
        match RelayTraffic.directionOf message with
        | RelayTraffic.Sent -> "↑", Colors.link, "Sent to the relay"
        | RelayTraffic.Received -> "↓", Colors.success, "Sent by the relay"
        | RelayTraffic.Connection -> "•", Colors.muted, "The connection"

    // The id of what a message names, to tell a login's OK from a note's
    let private categoryOf (logins: Set<EventId>) (message: RelayTraffic.Message) =
        match message with
        | RelayTraffic.Req _ | RelayTraffic.Close _ | RelayTraffic.Eose _ | RelayTraffic.Closed _ | RelayTraffic.CountAnswer _ ->
            SubscriptionMessages
        | RelayTraffic.Events _ -> ReceivedEvents
        | RelayTraffic.EventOk (id, _, _) when logins.Contains id -> Logins
        | RelayTraffic.Publish _ | RelayTraffic.EventOk _ -> Publishing
        | RelayTraffic.Auth _ | RelayTraffic.Challenge _ -> Logins
        | RelayTraffic.Notice _ | RelayTraffic.Unreadable _ | RelayTraffic.Connecting | RelayTraffic.Connected
        | RelayTraffic.ConnectFailed _ | RelayTraffic.Disconnecting | RelayTraffic.Ended _ -> Connections

    // What the search box finds in an entry: its relay, label and summary, and the ids it names
    let private says (text: string) (entry: RelayTraffic.Entry) =
        let has (value: string) = value.Contains(text, StringComparison.OrdinalIgnoreCase)
        has entry.Relay
        || has (fst (labelOf entry.Message))
        || has (summaryOf entry.Message)
        || match entry.Message with
           | RelayTraffic.Publish event | RelayTraffic.Auth event -> has (EventId.toHex event.Id) || has event.Content
           | RelayTraffic.EventOk (id, _, _) -> has (EventId.toHex id)
           | RelayTraffic.Events (_, batch) -> batch.Latest |> List.exists (fun event -> has (EventId.toHex event.Id))
           | _ -> false

    // ---------------------------------------------------------------------------------------
    // The log's rows

    // What an expanded entry shows besides itself
    type private Details = {
        Store: DomainStore
        /// Whom its subscription is for, when it names one the app made
        Owner: string option
        /// What answers it, or what it answers: a REQ's EOSE or CLOSED, an EVENT's or AUTH's OK, the
        /// REQ a CLOSE, EOSE or CLOSED is about, the EVENT or AUTH an OK answers
        Related: RelayTraffic.Entry option
    }

    type private LogRow = {
        Entry: RelayTraffic.Entry
        Expanded: bool
        Details: Details option
    }

    let private sameRow (a: LogRow) (b: LogRow) =
        obj.ReferenceEquals (a.Entry, b.Entry)
        && a.Expanded = b.Expanded
        && match a.Details, b.Details with
           | Some x, Some y -> obj.ReferenceEquals (x.Store, y.Store) && x.Owner = y.Owner && x.Related = y.Related
           | None, None -> true
           | _ -> false

    // The entry related to the one at `index` (see Details.Related), on its relay
    let private relatedTo (entries: RelayTraffic.Entry[]) (index: int) =
        let entry = entries[index]
        let onRelay (other: RelayTraffic.Entry) = other.Relay = entry.Relay
        let after test = seq { index + 1 .. entries.Length - 1 } |> Seq.map (Array.get entries) |> Seq.tryFind (fun other -> onRelay other && test other.Message)
        let before test = seq { index - 1 .. -1 .. 0 } |> Seq.map (Array.get entries) |> Seq.tryFind (fun other -> onRelay other && test other.Message)
        let isRequest id = function RelayTraffic.Req (other, _) -> other = id | _ -> false
        match entry.Message with
        | RelayTraffic.Req (id, _) ->
            after (function RelayTraffic.Eose (other, _) | RelayTraffic.Closed (other, _, _) -> other = id | _ -> false)
        | RelayTraffic.Close id | RelayTraffic.Eose (id, _) | RelayTraffic.Closed (id, _, _) -> before (isRequest id)
        | RelayTraffic.Publish event | RelayTraffic.Auth event ->
            after (function RelayTraffic.EventOk (id, _, _) -> id = event.Id | _ -> false)
        | RelayTraffic.EventOk (id, _, _) ->
            before (function RelayTraffic.Publish event | RelayTraffic.Auth event -> event.Id = id | _ -> false)
        | _ -> None

    type private RowsKey = {
        Entries: RelayTraffic.Entry[]
        Expanded: Set<int64>
        Relay: string option
        Search: string
        Hidden: Set<Category>
        // Only while an entry is expanded: the names it shows come from it
        Store: DomainStore option
    }

    // The rows of the last render, kept while nothing they come from changes: the list's items are
    // then not compared again (`VirtualList` skips the same list)
    let mutable private lastRows : (RowsKey * LogRow list) option = None

    let private sameKey (a: RowsKey) (b: RowsKey) =
        obj.ReferenceEquals (a.Entries, b.Entries)
        && a.Expanded = b.Expanded && a.Relay = b.Relay && a.Search = b.Search && a.Hidden = b.Hidden
        && match a.Store, b.Store with
           | Some x, Some y -> obj.ReferenceEquals (x, y)
           | None, None -> true
           | _ -> false

    let private rowsOf (store: DomainStore) (ownerOf: SubscriptionId -> string option) (model: Model) =
        let key : RowsKey = {
            Entries = model.Entries
            Expanded = model.Expanded
            Relay = model.Relay
            Search = model.Search.Trim()
            Hidden = model.Hidden
            Store = if model.Expanded.IsEmpty then None else Some store
        }
        match lastRows with
        | Some (last, rows) when sameKey last key -> rows
        | _ ->
            let logins =
                model.Entries
                |> Array.choose (fun entry -> match entry.Message with RelayTraffic.Auth event -> Some event.Id | _ -> None)
                |> Set.ofArray
            let rows = [
                for index in 0 .. model.Entries.Length - 1 do
                    let entry = model.Entries[index]
                    if (key.Relay |> Option.forall ((=) entry.Relay))
                       && not (key.Hidden.Contains (categoryOf logins entry.Message))
                       && (key.Search = "" || says key.Search entry) then
                        let expanded = model.Expanded.Contains entry.Id
                        let owner =
                            match entry.Message with
                            | RelayTraffic.Req (id, _) | RelayTraffic.Close id | RelayTraffic.Eose (id, _)
                            | RelayTraffic.Closed (id, _, _) | RelayTraffic.Events (id, _) -> ownerOf id
                            | _ -> None
                        { Entry = entry
                          Expanded = expanded
                          Details =
                            if expanded then Some ({ Store = store; Owner = owner; Related = relatedTo model.Entries index } : Details)
                            else None }
            ]
            lastRows <- Some (key, rows)
            rows

    let private hand = lazy (new Cursor(StandardCursorType.Hand))

    let private text (value: string) : IView =
        SelectableTextBlock.create [
            SelectableTextBlock.textWrapping TextWrapping.Wrap
            SelectableTextBlock.text value
        ]

    let private mutedText (value: string) : IView =
        TextBlock.create (Attrs.caption @ Attrs.wrappedText @ [ TextBlock.text value ])

    // A link, such as a relay's address, which opens its page
    let private link (label: string) (tip: string) (onClick: unit -> unit) : IView =
        TextBlock.create [
            TextBlock.text label
            TextBlock.foreground Colors.link
            TextBlock.cursor hand.Value
            TextBlock.textDecorations TextDecorations.Underline
            ToolTip.tip tip
            TextBlock.onPointerPressed (fun e ->
                if e.Route = RoutingStrategies.Bubble then
                    e.Handled <- true
                    onClick ())
        ]

    let private relayLink (relay: string) dispatch =
        link (Common.relayHost relay) "Open the relay's page" (fun () -> dispatch (OpenRelay relay))

    // An event, on a line: its kind, author and first words, with an Info that shows it whole
    let private eventLine (store: DomainStore) (event: Event) dispatch : IView =
        DockPanel.create [
            DockPanel.children [
                Button.create (Attrs.secondaryButton @ [
                    Button.dock Dock.Right
                    Button.padding (Thickness(8.0, 1.0))
                    Button.fontSize FontSizes.small
                    Button.content "Info"
                    ToolTip.tip "Show the event in Event Info: its ids, author, relays and JSON"
                    Button.onClick (fun _ -> dispatch (Inspect event))
                ])
                TextBlock.create (Attrs.ellipsisText @ [
                    TextBlock.verticalAlignment VerticalAlignment.Center
                    TextBlock.text (
                        $"{NoteContent.kindName event.Kind} by {authorName store event.PubKey} · {shortId event.Id}"
                        + (if String.IsNullOrWhiteSpace event.Content then "" else $" · {oneLine event.Content 160}"))
                ])
            ]
        ]

    // The filters of a subscription, in words
    let private filtersView (store: DomainStore) (filters: SubscriptionFilter list) : IView list = [
        for index, filter in List.indexed filters do
            StackPanel.create [
                StackPanel.spacing 2.0
                StackPanel.children [
                    if filters.Length > 1 then
                        TextBlock.create (Attrs.caption @ [ TextBlock.text $"Filter {index + 1} of {filters.Length}" ])
                    yield! filterRows store filter
                ]
            ]
    ]

    // What an answer says of the request it answers, or the lack of one
    let private answeredText (related: RelayTraffic.Entry option) =
        match related |> Option.map (fun related -> related.At, related.Message) with
        | Some (at, RelayTraffic.Eose (_, answer)) -> $"Answered (EOSE) at {clock at}, {answerText answer}"
        | Some (at, RelayTraffic.Closed (_, reason, answer)) ->
            let why = if String.IsNullOrWhiteSpace reason then "without a reason" else $"\"{reason}\""
            $"Ended by the relay (CLOSED) at {clock at}, {answerText answer}: {why}"
        | _ -> "Not answered yet: the relay has not said it sent what it holds (EOSE)"

    let private okText (related: RelayTraffic.Entry option) =
        match related |> Option.map (fun related -> related.At, related.Message) with
        | Some (at, RelayTraffic.EventOk (_, accepted, message)) ->
            let said = if String.IsNullOrWhiteSpace message then "" else $": \"{message}\""
            $"""{(if accepted then "Taken" else "Refused")} (OK) at {clock at}{said}"""
        | _ -> "Not answered yet (OK)"

    // The details of an entry, under its line
    let private details (logRow: LogRow) (details: Details) dispatch : IView =
        let entry = logRow.Entry
        let store = details.Store
        let subscription (id: SubscriptionId) : IView list = [
            row "Subscription" (text id)
            match NostrService.subscriptionPurpose id with
            | Some purpose -> row "For" (text purpose)
            | None -> ()
            match details.Owner with
            | Some owner -> row "Owner" (text owner)
            | None -> ()
        ]
        let json (message: Request.ClientMessage) = jsonBox (Request.serialize message)
        Border.create [
            Border.margin (Thickness(26.0, 2.0, 8.0, 6.0))
            Border.padding (Thickness 10.0)
            Border.cornerRadius Radius.small
            Border.background Colors.cardBackground
            Border.child (
                StackPanel.create [
                    StackPanel.spacing 6.0
                    StackPanel.children [
                        row "Relay" (relayLink entry.Relay dispatch)
                        row "At" (text (entry.At.ToLocalTime().ToString "MMM d, yyyy, HH:mm:ss.fff"))
                        match entry.Message with
                        | RelayTraffic.Req (id, filters) ->
                            yield! subscription id
                            row "Answer" (text (answeredText details.Related))
                            yield! filtersView store filters
                            json (Request.CMSubscribe (id, filters))
                        | RelayTraffic.Close id ->
                            yield! subscription id
                            match details.Related with
                            | Some asked -> row "Asked" (text $"at {clock asked.At} (REQ), {duration (entry.At - asked.At)} before")
                            | None -> ()
                            json (Request.CMUnsubscribe id)
                        | RelayTraffic.Publish event ->
                            row "Kind" (text $"{int event.Kind} ({NoteContent.kindName event.Kind})")
                            row "Author" (text (authorName store event.PubKey))
                            row "Id" (text (EventId.toHex event.Id))
                            row "Answer" (text (okText details.Related))
                            if not (String.IsNullOrWhiteSpace event.Content) then
                                row "Content" (text (oneLine event.Content 600))
                            Button.create (Attrs.secondaryButton @ [
                                Button.fontSize FontSizes.small
                                Button.content "Event Info"
                                ToolTip.tip "Show the event in Event Info"
                                Button.onClick (fun _ -> dispatch (Inspect event))
                            ])
                            json (Request.CMEvent event)
                        | RelayTraffic.Auth event ->
                            row "As" (text (authorName store event.PubKey))
                            row "Answer" (text (okText details.Related))
                            json (Request.CMAuth event)
                        | RelayTraffic.Events (id, batch) ->
                            yield! subscription id
                            let kinds =
                                batch.Kinds |> Map.toList
                                |> List.map (fun (kind, count) -> $"{kind} ({NoteContent.kindName (enum<Kind> kind)}) ×{count}")
                                |> String.concat ", "
                            row "Events" (text $"{batch.Count:N0}, until {clock batch.Last}: {kinds}")
                            mutedText (
                                if batch.Count > batch.Latest.Length then $"The newest {batch.Latest.Length}:"
                                else "The events:")
                            for event in batch.Latest do
                                eventLine store event dispatch
                        | RelayTraffic.Eose (id, answer) ->
                            yield! subscription id
                            row "Answered" (text (answerText answer))
                        | RelayTraffic.Closed (id, reason, answer) ->
                            yield! subscription id
                            row "Reason" (text (if String.IsNullOrWhiteSpace reason then "None given" else reason))
                            row "Until then" (text (answerText answer))
                        | RelayTraffic.EventOk (id, accepted, message) ->
                            row "Event" (text (EventId.toHex id))
                            row "Answer" (text (if accepted then "Taken" else "Refused"))
                            if not (String.IsNullOrWhiteSpace message) then row "Message" (text message)
                            match details.Related |> Option.map (fun related -> related.At, related.Message) with
                            | Some (at, RelayTraffic.Publish event) ->
                                row "Sent" (text $"at {clock at}, {duration (entry.At - at)} before: {NoteContent.kindName event.Kind}, {oneLine event.Content 200}")
                            | Some (at, RelayTraffic.Auth _) ->
                                row "Sent" (text $"at {clock at}, {duration (entry.At - at)} before: the app's login (AUTH)")
                            | _ -> ()
                        | RelayTraffic.Challenge challenge ->
                            row "Challenge" (text challenge)
                            mutedText "The app logs in only when the relay refuses something for want of a login (\"auth-required\"), as the account shown."
                        | RelayTraffic.CountAnswer (id, count) ->
                            yield! subscription id
                            row "Count" (text $"{count:N0}")
                        | RelayTraffic.Notice notice -> text notice
                        | RelayTraffic.Unreadable error -> text error
                        | message -> text (summaryOf message)
                    ]
                ])
        ]

    // An entry: its line, which a click expands, and its details under it
    let private logRowView dispatch (logRow: LogRow) =
        let entry = logRow.Entry
        let label, color = labelOf entry.Message
        let arrow, arrowColor, arrowTip = directionMark entry.Message
        StackPanel.create [
            StackPanel.children [
                DockPanel.create [
                    DockPanel.background (if logRow.Expanded then Colors.selectedBackground else Brushes.Transparent)
                    DockPanel.cursor hand.Value
                    DockPanel.onPointerPressed (fun e ->
                        if e.Route = RoutingStrategies.Bubble && e.GetCurrentPoint(null).Properties.IsLeftButtonPressed then
                            e.Handled <- true
                            dispatch (ToggleEntry entry.Id))
                    DockPanel.children [
                        TextBlock.create [
                            TextBlock.dock Dock.Left
                            TextBlock.width 16.0
                            TextBlock.margin (Thickness(6.0, 0.0, 0.0, 0.0))
                            TextBlock.foreground Colors.muted
                            TextBlock.text (if logRow.Expanded then "▾" else "▸")
                        ]
                        TextBlock.create (Attrs.statsText @ [
                            TextBlock.dock Dock.Left
                            TextBlock.width 86.0
                            TextBlock.verticalAlignment VerticalAlignment.Center
                            TextBlock.text (clock entry.At)
                        ])
                        TextBlock.create [
                            TextBlock.dock Dock.Left
                            TextBlock.width 14.0
                            TextBlock.foreground arrowColor
                            TextBlock.text arrow
                            ToolTip.tip arrowTip
                        ]
                        TextBlock.create [
                            TextBlock.dock Dock.Left
                            TextBlock.width 84.0
                            TextBlock.verticalAlignment VerticalAlignment.Center
                            TextBlock.fontFamily Common.monospace
                            TextBlock.fontSize FontSizes.small
                            TextBlock.fontWeight FontWeight.SemiBold
                            TextBlock.foreground color
                            TextBlock.text label
                        ]
                        TextBlock.create (Attrs.ellipsisText @ [
                            TextBlock.dock Dock.Left
                            TextBlock.width 180.0
                            TextBlock.margin (Thickness(0.0, 0.0, 10.0, 0.0))
                            TextBlock.verticalAlignment VerticalAlignment.Center
                            TextBlock.fontSize FontSizes.small
                            TextBlock.foreground Colors.normalText
                            TextBlock.text (Common.relayHost entry.Relay)
                            ToolTip.tip entry.Relay
                        ])
                        TextBlock.create (Attrs.ellipsisText @ [
                            TextBlock.verticalAlignment VerticalAlignment.Center
                            TextBlock.fontSize FontSizes.small
                            TextBlock.text (summaryOf entry.Message)
                        ])
                    ]
                ]
                match logRow.Details with
                | Some found -> details logRow found dispatch
                | None -> ()
            ]
        ]

    // The log, the newest at the bottom. It follows what comes while it shows the bottom, and
    // stays where it is when scrolled up.
    let private logView (rows: LogRow list) dispatch : IView =
        if rows.IsEmpty then
            mutedText "Nothing yet: what the app sends to its relays, and what they answer, shows here as it goes."
            |> fun empty -> Border.create [ Border.padding (Thickness 12.0); Border.child empty ] :> IView
        else
            ScrollViewer.create [
                ScrollViewer.horizontalScrollBarVisibility ScrollBarVisibility.Disabled
                ScrollViewer.verticalScrollBarVisibility ScrollBarVisibility.Auto
                ScrollViewer.init (fun viewer ->
                    viewer.ScrollChanged.Add(fun e ->
                        if e.ExtentDelta.Y > 0.0 then
                            let bottomBefore = viewer.Extent.Height - e.ExtentDelta.Y
                            if viewer.Offset.Y + viewer.Viewport.Height >= bottomBefore - 30.0 then
                                viewer.ScrollToEnd()))
                ScrollViewer.content (
                    VirtualList.create (fun (row: LogRow) -> string row.Entry.Id) sameRow (logRowView dispatch) rows)
            ]

    // ---------------------------------------------------------------------------------------
    // The subscriptions each relay gets now

    let private progressName = function
        | Nostra.Ndk.State.Sending -> "sending"
        | Nostra.Ndk.State.Live -> "live"
        | Nostra.Ndk.State.AwaitingAuthentication -> "logging in"
        | Nostra.Ndk.State.Closed _ -> "closed"

    let private progressColor = function
        | Nostra.Ndk.State.Sending | Nostra.Ndk.State.AwaitingAuthentication -> Colors.link
        | Nostra.Ndk.State.Live -> Colors.success
        | Nostra.Ndk.State.Closed _ -> Colors.warning

    // A relay that gets a subscription, with what it did with it, which opens the relay's page
    let private relayChip (relay: string) (subscription: Nostra.Ndk.State.RelaySubscription) dispatch : IView =
        let tip =
            match subscription.Progress with
            | Nostra.Ndk.State.Closed reason when not (String.IsNullOrWhiteSpace reason) -> $"Closed by the relay: {reason}"
            | progress -> $"The subscription is {progressName progress} there. Click to open the relay's page."
        Button.create [
            Button.padding (Thickness(6.0, 1.0))
            Button.margin (Thickness(0.0, 0.0, 4.0, 4.0))
            Button.background Brushes.Transparent
            Button.borderBrush (progressColor subscription.Progress)
            Button.borderThickness 1.0
            Button.fontSize FontSizes.small
            Button.content (Common.relayHost relay)
            ToolTip.tip tip
            Button.onClick (fun _ -> dispatch (OpenRelay relay))
        ]

    // A subscription: what it is for, on how many relays and how they answered; expanded, the
    // relays and the filters each got (the outbox model gives each its part)
    let private subscriptionView (store: DomainStore) (expanded: bool) (id: string) (onRelays: (string * Nostra.Ndk.State.RelaySubscription) list) dispatch : IView =
        let progress =
            onRelays
            |> List.countBy (snd >> _.Progress >> progressName)
            |> List.map (fun (name, count) -> $"{count} {name}")
            |> String.concat ", "
        let first = snd onRelays.Head
        let owner =
            match first.Subscription.Owner with
            | Nostra.Ndk.RelayPool.NamedRelaysOnly -> "for the relays it names alone"
            | Nostra.Ndk.RelayPool.Account account -> $"for {authorName store account}"
            | _ -> "for the app"
        // Relays that got the same filters, together
        let parts =
            onRelays
            |> List.fold (fun (parts: (Client.SubscriptionFilter list * (string * Nostra.Ndk.State.RelaySubscription) list) list) (relay, subscription) ->
                match parts |> List.tryFindIndex (fun (filters, _) -> obj.ReferenceEquals (filters, subscription.Filters)) with
                | Some index -> parts |> List.mapi (fun i (filters, relays) -> if i = index then filters, relays @ [ relay, subscription ] else filters, relays)
                | None -> parts @ [ subscription.Filters, [ relay, subscription ] ]) []
        StackPanel.create [
            StackPanel.children [
                DockPanel.create [
                    DockPanel.background (if expanded then Colors.selectedBackground else Brushes.Transparent)
                    DockPanel.cursor hand.Value
                    DockPanel.onPointerPressed (fun e ->
                        if e.Route = RoutingStrategies.Bubble && e.GetCurrentPoint(null).Properties.IsLeftButtonPressed then
                            e.Handled <- true
                            dispatch (ToggleSubscription id))
                    DockPanel.children [
                        TextBlock.create [
                            TextBlock.dock Dock.Left
                            TextBlock.width 16.0
                            TextBlock.margin (Thickness(6.0, 2.0, 0.0, 2.0))
                            TextBlock.foreground Colors.muted
                            TextBlock.text (if expanded then "▾" else "▸")
                        ]
                        TextBlock.create (Attrs.caption @ [
                            TextBlock.dock Dock.Right
                            TextBlock.margin (Thickness(10.0, 2.0, 8.0, 2.0))
                            TextBlock.text $"""on {countOf onRelays.Length "relay" "relays"}: {progress}"""
                        ])
                        TextBlock.create (Attrs.ellipsisText @ [
                            TextBlock.margin (Thickness(0.0, 2.0))
                            TextBlock.fontSize FontSizes.small
                            TextBlock.text $"{named id} · {owner}"
                        ])
                    ]
                ]
                if expanded then
                    Border.create [
                        Border.margin (Thickness(26.0, 2.0, 8.0, 6.0))
                        Border.padding (Thickness 10.0)
                        Border.cornerRadius Radius.small
                        Border.background Colors.cardBackground
                        Border.child (
                            StackPanel.create [
                                StackPanel.spacing 8.0
                                StackPanel.children [
                                    if parts.Length > 1 then
                                        mutedText "The outbox model (NIP-65) sends each relay its part of the filters: where what they ask for is."
                                    for filters, relays in parts do
                                        StackPanel.create [
                                            StackPanel.spacing 4.0
                                            StackPanel.children [
                                                WrapPanel.create [
                                                    WrapPanel.children [ for relay, subscription in relays -> relayChip relay subscription dispatch ]
                                                ]
                                                yield! filtersView store filters
                                            ]
                                        ]
                                    mutedText "The request each relay got (REQ), as JSON, is in the log."
                                ]
                            ])
                    ]
            ]
        ]

    let private subscriptionsView (store: DomainStore) (model: Model) dispatch : IView =
        let onRelays =
            store.RelaySubscriptions
            |> Map.toList
            |> List.filter (fun (relay, _) -> model.Relay |> Option.forall ((=) relay))
            |> List.collect (fun (relay, subscriptions) -> subscriptions |> List.map (fun subscription -> relay, subscription))
            |> List.groupBy (snd >> _.Id)
            |> List.sortBy (fun (id, _) -> NostrService.subscriptionPurpose id |> Option.defaultValue "~", id)
        if onRelays.IsEmpty then
            Border.create [
                Border.padding (Thickness 12.0)
                Border.child (mutedText (
                    if model.Relay.IsSome then "The app asks this relay for nothing now, or is not connected to it."
                    else "The app asks its relays for nothing now."))
            ]
        else
            ScrollViewer.create [
                ScrollViewer.horizontalScrollBarVisibility ScrollBarVisibility.Disabled
                ScrollViewer.content (
                    StackPanel.create [
                        StackPanel.children [
                            for id, relays in onRelays ->
                                subscriptionView store (model.ExpandedSubscriptions.Contains id) id relays dispatch
                        ]
                    ])
            ]

    // ---------------------------------------------------------------------------------------
    // The relays, and the panel

    // A relay of the list on the left, which shows its traffic alone
    let private relayItem (selected: bool) (status: RelayStatus option) (label: string) (detail: string) (tip: string) (onClick: unit -> unit) : IView =
        Button.create [
            Button.horizontalAlignment HorizontalAlignment.Stretch
            Button.horizontalContentAlignment HorizontalAlignment.Stretch
            Button.padding (Thickness(8.0, 3.0))
            Button.margin (Thickness(0.0, 0.0, 0.0, 2.0))
            Button.background (if selected then Colors.selectedBackground else Brushes.Transparent)
            ToolTip.tip tip
            Button.onClick (fun _ -> onClick ())
            Button.content (
                DockPanel.create [
                    DockPanel.children [
                        match status with
                        | Some status ->
                            TextBlock.create (Attrs.relayStatusDot status @ [
                                TextBlock.dock Dock.Left
                                TextBlock.margin (Thickness(0.0, 0.0, 6.0, 0.0))
                                TextBlock.text "●"
                            ])
                        | None -> ()
                        TextBlock.create (Attrs.caption @ [
                            TextBlock.dock Dock.Right
                            TextBlock.margin (Thickness(6.0, 0.0, 0.0, 0.0))
                            TextBlock.text detail
                        ])
                        TextBlock.create (Attrs.ellipsisText @ [
                            TextBlock.fontSize FontSizes.small
                            TextBlock.text label
                        ])
                    ]
                ])
        ]
        |> View.withKey (if selected then "selected" else "relay")
        :> IView

    let private statusName = function
        | RelayConnected -> "Connected"
        | RelayConnecting -> "Connecting"
        | RelayDisconnected -> "Not connected"
        | RelayError error -> $"Failed: {error}"

    // The relays the log names and those Ndk holds: connected first
    let private relaysView (store: DomainStore) (statuses: Map<string, Nostra.Ndk.RelayPool.RelayStatus>) (model: Model) dispatch : IView =
        let statusOf relay = NdkClient.statusIn statuses relay |> Option.defaultValue RelayDisconnected
        let counts = model.Entries |> Array.countBy _.Relay |> Map.ofArray
        let relays =
            (statuses |> Map.toList |> List.map (fst >> RelayInformation.normalizeUrl))
            @ (counts |> Map.toList |> List.map fst)
            |> List.distinct
            |> List.sortBy (fun relay ->
                (match statusOf relay with RelayConnected -> 0 | RelayConnecting -> 1 | RelayError _ -> 2 | RelayDisconnected -> 3),
                Common.relayHost relay)
        let subscriptionsOn relay = DomainStore.relaySubscriptions relay store |> Option.map List.length |> Option.defaultValue 0
        ScrollViewer.create [
            ScrollViewer.dock Dock.Left
            ScrollViewer.width 250.0
            ScrollViewer.horizontalScrollBarVisibility ScrollBarVisibility.Disabled
            ScrollViewer.content (
                StackPanel.create [
                    StackPanel.margin (Thickness(6.0, 0.0, 12.0, 6.0))
                    StackPanel.children [
                        relayItem model.Relay.IsNone None "All relays" $"{model.Entries.Length:N0}"
                            "The traffic of every relay: the messages recorded" (fun () -> dispatch (ChooseRelay None))
                        for relay in relays do
                            let status = statusOf relay
                            let messages = counts |> Map.tryFind relay |> Option.defaultValue 0
                            let subscriptions = countOf (subscriptionsOn relay) "subscription" "subscriptions"
                            let recorded = countOf messages "message" "messages"
                            relayItem (model.Relay = Some relay) (Some status) (Common.relayHost relay)
                                $"{subscriptionsOn relay} · {messages:N0}"
                                $"{relay}\n{statusName status}: {subscriptions} now, {recorded} recorded. Click to show its traffic alone."
                                (fun () -> dispatch (ChooseRelay (Some relay)))
                    ]
                ])
        ]

    // A kind of message, shown or hidden
    let private categoryChip (shown: bool) (label: string) (tip: string) (onClick: unit -> unit) : IView =
        Button.create [
            Button.padding (Thickness(8.0, 2.0))
            Button.margin (Thickness(0.0, 0.0, 4.0, 0.0))
            Button.fontSize FontSizes.small
            Button.background (if shown then Colors.selectedBackground else Brushes.Transparent)
            Button.foreground (if shown then Colors.selectedText else Colors.muted)
            Button.borderBrush Colors.borderColor
            Button.borderThickness 1.0
            Button.content label
            ToolTip.tip ((if shown then "Shown: " else "Hidden: ") + tip)
            Button.onClick (fun _ -> onClick ())
        ]
        |> View.withKey (if shown then "shown" else "hidden")
        :> IView

    type private DragStart = { StartY: float; StartHeight: float }

    let private resizeCursor = lazy (new Cursor(StandardCursorType.SizeNorthSouth))

    /// The name of the panel's control, which its top edge resizes
    let private panelName = "relay-traffic-panel"

    let private panelOf (bar: Control) =
        bar.GetVisualAncestors ()
        |> Seq.tryPick (function :? Border as border when border.Name = panelName -> Some border | _ -> None)

    // The top edge: a drag resizes the panel, up to `maxShare` of the window
    let private resizeEdge dispatch : IView =
        let pointerY (e: PointerEventArgs) (bar: Control) = (e.GetPosition (TopLevel.GetTopLevel bar)).Y
        let finish (bar: Border) =
            match bar.Tag, panelOf bar with
            | :? DragStart, Some panel ->
                bar.Tag <- null
                dispatch (Resize panel.Height)
            | _ -> bar.Tag <- null
        Border.create [
            Border.dock Dock.Top
            Border.height 6.0
            Border.background Colors.borderColor
            Border.cursor resizeCursor.Value
            ToolTip.tip "Drag to resize"
            Border.onPointerPressed (fun e ->
                match e.Source with
                | :? Border as bar when e.GetCurrentPoint(bar).Properties.IsLeftButtonPressed ->
                    panelOf bar
                    |> Option.iter (fun panel ->
                        bar.Tag <- box { StartY = pointerY e bar; StartHeight = panel.Bounds.Height }
                        e.Pointer.Capture bar
                        e.Handled <- true)
                | _ -> ())
            Border.onPointerMoved (fun e ->
                match e.Source with
                | :? Border as bar ->
                    match bar.Tag, panelOf bar with
                    | :? DragStart as start, Some panel ->
                        let most = max minHeight ((TopLevel.GetTopLevel bar).Bounds.Height * maxShare)
                        panel.Height <- start.StartHeight - (pointerY e bar - start.StartY) |> max minHeight |> min most
                    | _ -> ()
                | _ -> ())
            Border.onPointerReleased (fun e ->
                match e.Source with
                | :? Border as bar ->
                    finish bar
                    e.Pointer.Capture null
                | _ -> ())
            Border.onPointerCaptureLost (fun e ->
                match e.Source with
                | :? Border as bar -> finish bar
                | _ -> ())
        ]

    let private header (store: DomainStore) (statuses: Map<string, Nostra.Ndk.RelayPool.RelayStatus>) (model: Model) dispatch : IView =
        let connected = statuses |> Map.filter (fun _ status -> status = Nostra.Ndk.RelayPool.Connected) |> Map.count
        let onRelays = store.RelaySubscriptions |> Map.toList |> List.collect snd
        let subscriptions = onRelays |> List.distinctBy _.Id |> List.length
        DockPanel.create [
            DockPanel.dock Dock.Top
            DockPanel.margin (Thickness(10.0, 6.0, 6.0, 0.0))
            DockPanel.children [
                StackPanel.create [
                    StackPanel.dock Dock.Right
                    StackPanel.orientation Orientation.Horizontal
                    StackPanel.verticalAlignment VerticalAlignment.Top
                    StackPanel.spacing 4.0
                    StackPanel.children [
                        Button.create (Attrs.secondaryButton @ [
                            Button.fontSize FontSizes.small
                            Button.content (if model.Paused then "Resume" else "Pause")
                            ToolTip.tip (
                                if model.Paused then "Show what came since it was paused, and what comes"
                                else "Stop the log here, to read it: what comes meanwhile is still recorded")
                            Button.onClick (fun _ -> dispatch TogglePause)
                        ])
                        Button.create (Attrs.secondaryButton @ [
                            Button.fontSize FontSizes.small
                            Button.content "Clear"
                            ToolTip.tip "Forget the messages recorded so far"
                            Button.onClick (fun _ -> dispatch Clear)
                        ])
                        Button.create (Common.iconButton None @ [
                            Button.content "✕"
                            ToolTip.tip "Close the panel (the relays' summary in the sidebar opens it again)"
                            Button.onClick (fun _ -> dispatch Close)
                        ])
                    ]
                ]
                StackPanel.create [
                    StackPanel.orientation Orientation.Horizontal
                    StackPanel.spacing 14.0
                    StackPanel.children [
                        TextBlock.create [
                            TextBlock.verticalAlignment VerticalAlignment.Top
                            TextBlock.margin (Thickness(0.0, 7.0, 0.0, 0.0))
                            TextBlock.fontWeight FontWeight.SemiBold
                            TextBlock.text "Relay traffic"
                        ]
                        Common.tabBar [] [
                            Common.tab (model.Tab = LogTab) "Log" 0 "" (fun () -> dispatch (ShowTab LogTab))
                            Common.tab (model.Tab = SubscriptionsTab) "Subscriptions" 0 ""
                                (fun () -> dispatch (ShowTab SubscriptionsTab))
                        ]
                        TextBlock.create (Attrs.caption @ [
                            TextBlock.verticalAlignment VerticalAlignment.Top
                            TextBlock.margin (Thickness(0.0, 9.0, 0.0, 0.0))
                            TextBlock.text (
                                $"""{countOf connected "relay" "relays"} connected · {countOf subscriptions "subscription" "subscriptions"} on them, {countOf onRelays.Length "request" "requests"} (REQ) in all"""
                                + (if model.Paused then " · paused" else ""))
                        ])
                    ]
                ]
            ]
        ]

    // What the log shows: the search box and the kinds of messages
    let private logTools (model: Model) (shown: int) dispatch : IView =
        DockPanel.create [
            DockPanel.dock Dock.Top
            DockPanel.margin (Thickness(0.0, 0.0, 6.0, 6.0))
            DockPanel.children [
                TextBlock.create (Attrs.caption @ [
                    TextBlock.dock Dock.Right
                    TextBlock.verticalAlignment VerticalAlignment.Center
                    TextBlock.text $"{shown:N0} of {model.Entries.Length:N0} shown"
                ])
                TextBox.create [
                    TextBox.dock Dock.Left
                    TextBox.width 260.0
                    TextBox.margin (Thickness(0.0, 0.0, 10.0, 0.0))
                    TextBox.fontSize FontSizes.small
                    TextBox.watermark "Find: a subscription, an event id, a word"
                    TextBox.text model.Search
                    // FuncUI keeps the handler of the render that made the box: it compares nothing
                    TextBox.onTextChanged (fun text -> dispatch (SearchChanged text))
                ]
                StackPanel.create [
                    StackPanel.orientation Orientation.Horizontal
                    StackPanel.verticalAlignment VerticalAlignment.Center
                    StackPanel.children [
                        for category, label, tip in categories ->
                            categoryChip (not (model.Hidden.Contains category)) label tip (fun () -> dispatch (ToggleCategory category))
                    ]
                ]
            ]
        ]

    /// The panel. `statuses` are the relays' as Ndk's pool holds them (the last relay snapshot's),
    /// and `ownerOf` says whom a subscription the app made is for.
    let view (store: DomainStore) (statuses: Map<string, Nostra.Ndk.RelayPool.RelayStatus>) (ownerOf: SubscriptionId -> string option) (model: Model) dispatch : IView =
        let rows = rowsOf store ownerOf model
        Border.create [
            Border.name panelName
            Border.height model.Height
            Border.background Colors.statusPanelBackground
            Border.child (
                DockPanel.create [
                    DockPanel.children [
                        resizeEdge dispatch
                        header store statuses model dispatch
                        relaysView store statuses model dispatch
                        match model.Tab with
                        | LogTab ->
                            DockPanel.create [
                                DockPanel.children [
                                    logTools model rows.Length dispatch
                                    logView rows dispatch
                                ]
                            ]
                        | SubscriptionsTab -> subscriptionsView store model dispatch
                    ]
                ])
        ]
