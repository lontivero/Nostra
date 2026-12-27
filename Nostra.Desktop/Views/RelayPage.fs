namespace Nostra.Desktop

open System
open Avalonia
open Avalonia.Controls
open Avalonia.Controls.Primitives
open Avalonia.FuncUI
open Avalonia.FuncUI.DSL
open Avalonia.FuncUI.Types
open Avalonia.Input
open Avalonia.Layout
open Avalonia.Media
open AsyncImageLoader
open Nostra
open Nostra.Desktop.Store
open Styles

/// A relay's page, shown in place of the feed: what its information document (NIP-11) says of
/// it (its name, owner, software, the NIPs it supports, its limitations and policies), its
/// address, and how the app gets on with it when it is one of the app's relays.
module RelayPage =

    type Model = {
        Url: string
        // The subscriptions whose request (REQ) is shown, by id
        ShownRequests: Set<string>
    }

    type Msg =
        | Back
        | ViewNotes
        /// Add it to the account's relay list (true) or take it out
        | ChangeListed of add: bool
        // Shows or hides the request (REQ) of a subscription
        | ToggleRequest of string

    // Home tells App which relay is shown: the page does not
    type ExternalMsg =
        | NoOp
        | Close
        /// Its notes are wanted, in a list of notes over the page
        | ShowNotesOn of string
        /// The account adds it to its relay list (true) or takes it out: App publishes the list
        | ChangeAccountRelay of string * add: bool

    let init (url: string) = { Url = url; ShownRequests = Set.empty }

    let isShowing (url: string) (model: Model) =
        RelayInformation.normalizeUrl url = RelayInformation.normalizeUrl model.Url

    let update (msg: Msg) (model: Model) : Model * ExternalMsg =
        match msg with
        | Back -> model, Close
        | ViewNotes -> model, ShowNotesOn model.Url
        | ChangeListed add -> model, ChangeAccountRelay (model.Url, add)
        | ToggleRequest id ->
            let shown = if model.ShownRequests.Contains id then model.ShownRequests.Remove id else model.ShownRequests.Add id
            { model with ShownRequests = shown }, NoOp

    // The limitations of NIP-11, by their names in the document. Others are named after their key.
    let private limitationNames =
        Map [
            "max_message_length", "Max message length (bytes)"
            "max_subscriptions", "Max subscriptions"
            "max_filters", "Max filters per subscription"
            "max_limit", "Max events per request"
            "default_limit", "Events per request, by default"
            "max_subid_length", "Max subscription id length"
            "max_event_tags", "Max tags per event"
            "max_content_length", "Max content length (characters)"
            "min_pow_difficulty", "Min proof of work (bits)"
            "auth_required", "Login required (NIP-42)"
            "payment_required", "Payment required"
            "restricted_writes", "Restricted writes"
            "created_at_lower_limit", "Oldest event accepted"
            "created_at_upper_limit", "Newest event accepted"
        ]

    let private limitationName (key: string) =
        limitationNames
        |> Map.tryFind key
        |> Option.defaultWith (fun () ->
            let words = key.Replace('_', ' ').Trim()
            if words = "" then key else words[0..0].ToUpperInvariant() + words[1..])

    /// A number of seconds, in its largest unit
    let private duration (seconds: int64) =
        let plural (n: int64) unit = if n = 1L then $"1 {unit}" else $"{n:N0} {unit}s"
        if seconds >= 86400L then plural (seconds / 86400L) "day"
        elif seconds >= 3600L then plural (seconds / 3600L) "hour"
        elif seconds >= 60L then plural (seconds / 60L) "minute"
        else plural seconds "second"

    let private limitText (key: string) (limit: RelayInformation.Limit) =
        match key, limit with
        | "created_at_lower_limit", RelayInformation.Number seconds -> $"{duration seconds} old"
        | "created_at_upper_limit", RelayInformation.Number seconds -> $"{duration seconds} ahead"
        | _, RelayInformation.Number n -> $"{n:N0}"
        | _, RelayInformation.Flag true -> "Yes"
        | _, RelayInformation.Flag false -> "No"
        | _, RelayInformation.Text text -> text

    let private feeText (fee: RelayInformation.Fee) =
        let amount =
            match fee.Unit with
            | "msats" when fee.Amount % 1000L = 0L -> $"{fee.Amount / 1000L:N0} sats"
            | unit -> $"{fee.Amount:N0} {unit}"
        let period = fee.Period |> Option.map (fun seconds -> $" every {duration seconds}") |> Option.defaultValue ""
        let kinds =
            match fee.Kinds with
            | [] -> ""
            | kinds -> " for events of kind " + (kinds |> List.map string |> String.concat ", ")
        amount + period + kinds

    let private isLink (text: string) =
        text.StartsWith("https://", StringComparison.OrdinalIgnoreCase) || text.StartsWith("http://", StringComparison.OrdinalIgnoreCase)

    // An email address, as relays give their contact: "someone@example.com" or a "mailto:" link
    let private emailAddress (text: string) =
        let address = text.Trim()
        let address =
            if address.StartsWith("mailto:", StringComparison.OrdinalIgnoreCase) then address.Substring "mailto:".Length
            else address
        if System.Text.RegularExpressions.Regex.IsMatch(address, @"^[^@\s:/]+@[^@\s:/]+\.[^@\s:/.]+$") then Some address else None

    let private clickableText (value: string) (tip: string) (target: string) : IView =
        TextBlock.create (Attrs.wrappedText @ [
            TextBlock.text value
            TextBlock.foreground Colors.link
            TextBlock.cursor (new Cursor(StandardCursorType.Hand))
            ToolTip.tip tip
            TextBlock.onPointerPressed (fun e -> e.Handled <- true; Feed.openUrlInBrowser target)
        ])

    // A value that is a link opens in the browser, and an email address in the mail client
    let private valueText (value: string) : IView =
        if isLink value then clickableText value "Open in the browser" value
        else
            match emailAddress value with
            | Some address -> clickableText address "Write an email (opens the mail client)" $"mailto:{address}"
            | None -> TextBlock.create (Attrs.wrappedText @ [ TextBlock.text value ])

    // A line of a card: what, in bold, then its value
    let private row (label: string) (value: IView) : IView =
        DockPanel.create [
            DockPanel.children [
                TextBlock.create [
                    TextBlock.dock Dock.Left
                    TextBlock.fontWeight FontWeight.SemiBold
                    TextBlock.margin (Thickness(0.0, 0.0, 10.0, 0.0))
                    TextBlock.text $"{label}:"
                ]
                value
            ]
        ]

    let private textRow (label: string) (value: string option) : IView list =
        value |> Option.map (fun value -> row label (valueText value)) |> Option.toList

    let private badge (text: string) (tip: string) : IView =
        Border.create [
            Border.padding (Thickness(8.0, 2.0))
            Border.cornerRadius (CornerRadius 10.0)
            Border.background Colors.cardBackground
            Border.borderBrush Colors.borderColor
            Border.borderThickness 1.0
            ToolTip.tip tip
            Border.child (TextBlock.create [ TextBlock.fontSize FontSizes.small; TextBlock.text text ])
        ]

    let private flag (key: string) (document: RelayInformation.Document) =
        document.Limitation |> List.contains (key, RelayInformation.Flag true)

    let private header dispatch =
        DockPanel.create [
            DockPanel.dock Dock.Top
            DockPanel.margin (Spacing.bottom 6.0)
            DockPanel.children [
                Button.create [
                    Button.dock Dock.Left
                    Button.content "← Back"
                    Button.margin (Thickness(0.0, 0.0, 12.0, 0.0))
                    Button.onClick (fun _ -> dispatch Back)
                ]
                TextBlock.create (Attrs.subheading @ [
                    TextBlock.verticalAlignment VerticalAlignment.Center
                    TextBlock.text "Relay"
                ])
            ]
        ]

    // Its icon, name and description, and what to know before using it
    let private summary (url: string) (relayDocument: RelayDocument option) (listed: RelayUsage option) (listBlocked: string option) dispatch : IView =
        let document = relayDocument |> Option.bind RelayDocument.document
        let name = Common.relayName url relayDocument
        let host = Common.relayHost url
        Border.create (Attrs.card @ [
            Border.child (
                DockPanel.create [
                    DockPanel.children [
                        Border.create [
                            Border.dock Dock.Left
                            Border.verticalAlignment VerticalAlignment.Top
                            Border.margin (Thickness(0.0, 0.0, 16.0, 0.0))
                            Border.child (Common.relayIcon url relayDocument 64.0)
                        ]
                        Button.create (Attrs.secondaryButton @ [
                            Button.dock Dock.Right
                            Button.verticalAlignment VerticalAlignment.Center
                            Button.margin (Thickness(16.0, 0.0, 0.0, 0.0))
                            Button.padding (Thickness(14.0, 6.0))
                            Button.content "Feed"
                            ToolTip.tip "The notes it has, whoever posted them, newest first."
                            Button.onClick (fun _ -> dispatch ViewNotes)
                        ])
                        // The account's relay list, published on its relays
                        Button.create ((if listed.IsSome then Attrs.secondaryButton else Attrs.primaryButton) @ [
                            Button.dock Dock.Right
                            Button.verticalAlignment VerticalAlignment.Center
                            Button.margin (Thickness(16.0, 0.0, 0.0, 0.0))
                            Button.padding (Thickness(14.0, 6.0))
                            Button.content (if listed.IsSome then "Remove from your relays" else "Add to your relays")
                            match listBlocked with
                            | Some reason ->
                                Button.isEnabled false
                                Builder.AttrBuilder<Button>.CreateProperty<bool>(ToolTip.ShowOnDisabledProperty, true, ValueNone)
                                ToolTip.tip reason
                            | None ->
                                Button.isEnabled true
                                ToolTip.tip (
                                    if listed.IsSome then "Take it out of your relay list, which is published on your relays."
                                    else "Add it to your relay list, to read and write: Settings > Relays changes that. The list is published on your relays.")
                            // A handler is kept from the first render unless told: the button changes its meaning
                            Button.onClick ((fun _ -> dispatch (ChangeListed listed.IsNone)), SubPatchOptions.OnChangeOf listed.IsNone)
                        ])
                        StackPanel.create [
                            StackPanel.spacing 6.0
                            StackPanel.verticalAlignment VerticalAlignment.Center
                            StackPanel.children [
                                TextBlock.create (Attrs.wrappedText @ [
                                    TextBlock.fontSize 22.0
                                    TextBlock.fontWeight FontWeight.Bold
                                    TextBlock.text name
                                ])
                                if name <> host then
                                    TextBlock.create (Attrs.caption @ [ TextBlock.text host ])
                                match relayDocument with
                                | Some (DocumentLoaded _) ->
                                    match document |> Option.bind _.Description with
                                    | Some description -> TextBlock.create (Attrs.wrappedText @ [ TextBlock.text description ])
                                    | None -> TextBlock.create (Attrs.caption @ [ TextBlock.text "It gives no description." ])
                                | Some (DocumentFailed reason) ->
                                    TextBlock.create (Attrs.caption @ Attrs.wrappedText @ [
                                        TextBlock.text $"Its information (NIP-11) could not be read: {reason}."
                                    ])
                                | Some DocumentLoading
                                | None ->
                                    TextBlock.create (Attrs.caption @ [ TextBlock.text "Asking the relay for its information (NIP-11)..." ])
                                match document with
                                | Some document when flag "payment_required" document || flag "auth_required" document || flag "restricted_writes" document ->
                                    WrapPanel.create [
                                        WrapPanel.children [
                                            if flag "payment_required" document then
                                                Border.create [
                                                    Border.margin (Thickness(0.0, 0.0, 6.0, 0.0))
                                                    Border.child (badge "Paid" "It takes notes only from those who paid it")
                                                ]
                                            if flag "auth_required" document then
                                                Border.create [
                                                    Border.margin (Thickness(0.0, 0.0, 6.0, 0.0))
                                                    Border.child (badge "Login required" "It wants clients to log in (NIP-42) before anything else")
                                                ]
                                            if flag "restricted_writes" document then
                                                badge "Restricted writes" "It takes notes only from some, such as its members"
                                        ]
                                    ]
                                | _ -> ()
                            ]
                        ]
                    ]
                ])
        ])

    // Its owner: their picture and name, which open their page
    let private owner (store: DomainStore) (feed: Feed.Model) (pubkey: string) feedDispatch : IView =
        match NostrService.parseAuthorId pubkey with
        | Error _ -> valueText pubkey
        | Ok author ->
            let profile = Feed.profileOf store feed author
            let name =
                profile
                |> Option.bind (fun p -> p.DisplayName |> Option.orElse p.Name)
                |> Option.filter (String.IsNullOrWhiteSpace >> not)
                |> Option.defaultWith (fun () -> (NostrService.formatAuthorId author)[..15] + "...")
            let hasPicture = profile |> Option.exists (fun p -> p.PictureData.IsSome || p.Picture.IsSome)
            // The image is made once: a picture that arrives later needs another one
            let pictureKey =
                profile |> Option.map (fun p -> $"{p.PictureData.IsSome}:{p.Picture}") |> Option.defaultValue ""
            Border.create (Common.opensOnClick (AuthorId.toHex author) (fun () -> feedDispatch (Feed.ViewAuthor author)) @ [
                Border.background Brushes.Transparent
                Border.horizontalAlignment HorizontalAlignment.Left
                ToolTip.tip "Show their page"
                Border.child (
                    StackPanel.create [
                        StackPanel.orientation Orientation.Horizontal
                        StackPanel.spacing 6.0
                        StackPanel.children [
                            Border.create [
                                Border.width 22.0
                                Border.height 22.0
                                Border.cornerRadius (CornerRadius 11.0)
                                Border.clipToBounds true
                                Border.background (Colors.avatarFromBytes (NostrService.authorIdToBytes author))
                                if hasPicture then
                                    Border.child (
                                        Feed.profileImage profile 22.0 22.0 Stretch.UniformToFill
                                        |> View.withKey $"owner:{pictureKey}")
                            ]
                            // The badge when the account follows them
                            |> Common.withFollowBadge (Feed.follows feed author) 22.0
                            TextBlock.create [
                                TextBlock.verticalAlignment VerticalAlignment.Center
                                TextBlock.foreground Colors.link
                                TextBlock.text name
                            ]
                        ]
                    ])
            ])

    let private basicInformation (store: DomainStore) (feed: Feed.Model) (document: RelayInformation.Document) feedDispatch : IView =
        Common.infoCard "Basic information" [] "What the relay says of itself." [
            yield! textRow "Name" document.Name
            match document.Pubkey with
            | Some pubkey -> row "Owner" (owner store feed pubkey feedDispatch)
            | None -> ()
            yield! textRow "Contact" document.Contact
            yield! textRow "Software" document.Software
            yield! textRow "Version" document.Version
        ]

    let private statusText = function
        | RelayConnected -> "Connected"
        | RelayConnecting -> "Connecting"
        | RelayDisconnected -> "Not connected"
        | RelayError error -> $"Failed: {error}"

    // An account by its name, or the start of its npub
    let private authorName (store: DomainStore) (author: AuthorId) =
        DomainStore.getCachedProfile author store
        |> Option.bind (fun cached -> Domain.Profile.displayName cached.Profile)
        |> Option.defaultWith (fun () -> (NostrService.formatAuthorId author)[..15] + "…")

    // Who logs in on it (NIP-42), and where the login stands
    let private loginText (store: DomainStore) (account: AuthorId, status: Nostra.Ndk.State.AuthStatus) =
        let name = authorName store account
        match status with
        | Nostra.Ndk.State.AwaitingChallenge -> $"As {name}: waiting for the relay's challenge"
        | Nostra.Ndk.State.Authenticating _ -> $"As {name}: logging in"
        | Nostra.Ndk.State.Authenticated -> $"As {name}"
        | Nostra.Ndk.State.AuthenticationFailed reason -> $"As {name}: failed, {reason}"

    // The app logs in (NIP-42) only on a relay that refuses something for want of a login
    let private logins (store: DomainStore) (url: string) : IView =
        let text =
            match DomainStore.relayLogins url store, DomainStore.relaySubscriptions url store with
            | [], Some _ -> "None: it has refused nothing for want of one"
            | [], None -> "None: the app is not connected to it"
            | logins, _ -> logins |> List.map (loginText store) |> String.concat "\n"
        row "Logged in" (
            TextBlock.create (Attrs.wrappedText @ [
                TextBlock.text text
                ToolTip.tip "The app logs in (NIP-42) as the account shown, with its secret key, when the relay wants a login to answer a subscription or take a note, and asks again"
            ]))

    let private connection (store: DomainStore) (url: string) (document: RelayInformation.Document option) (appRelay: RelayConfig option) (listed: RelayUsage option) : IView =
        Common.infoCard "Connection" [] "Where to reach it, and how the app gets on with it." [
            // Beside its copy button, which is taller than a line
            DockPanel.create [
                DockPanel.children [
                    TextBlock.create [
                        TextBlock.dock Dock.Left
                        TextBlock.verticalAlignment VerticalAlignment.Center
                        TextBlock.fontWeight FontWeight.SemiBold
                        TextBlock.margin (Thickness(0.0, 0.0, 10.0, 0.0))
                        TextBlock.text "Address:"
                    ]
                    Border.create [ Border.dock Dock.Right; Border.child (Common.copyButton url) ]
                    TextBlock.create (Attrs.wrappedText @ [ TextBlock.verticalAlignment VerticalAlignment.Center; TextBlock.text url ])
                ]
            ]
            match RelayInformation.documentUrl url with
            | Some page -> row "Web page" (valueText (string page))
            | None -> ()
            yield! textRow "Payments" (document |> Option.bind _.PaymentsUrl)
            match appRelay with
            | Some relay ->
                row "In this app" (
                    TextBlock.create (Attrs.wrappedText @ [
                        TextBlock.text (if relay.Enabled then statusText relay.Status else "Turned off in Settings")
                    ]))
            | None ->
                row "In this app" (TextBlock.create (Attrs.wrappedText @ [ TextBlock.text "Not one of its shared relays" ]))
            row "In your relay list" (
                TextBlock.create (Attrs.wrappedText @ [
                    TextBlock.text (
                        match listed with
                        | Some ReadWrite -> "To read and write"
                        | Some ReadOnly -> "To read"
                        | Some WriteOnly -> "To write"
                        | None -> "No")
                ]))
            logins store url
        ]

    let private nipLink (nip: int) : IView =
        let number = nip.ToString "00"
        Border.create (Common.opensOnClick $"nip-{nip}" (fun () -> Feed.openUrlInBrowser $"https://github.com/nostr-protocol/nips/blob/master/{number}.md") @ [
            Border.margin (Thickness(0.0, 0.0, 6.0, 6.0))
            Border.padding (Thickness(8.0, 3.0))
            Border.cornerRadius Radius.medium
            Border.background Colors.inputBackground
            ToolTip.tip $"Read NIP-{number}"
            Border.child (TextBlock.create [ TextBlock.fontSize FontSizes.small; TextBlock.text $"NIP-{number}" ])
        ])

    let private supportedNips (document: RelayInformation.Document) : IView =
        Common.infoCard $"Supported NIPs ({document.SupportedNips.Length})" []
            (if document.SupportedNips.IsEmpty then "It does not say which NIPs it supports."
             else "The parts of the protocol it supports. A click on one opens its text.")
            [ WrapPanel.create [
                  WrapPanel.children [ for nip in List.sort document.SupportedNips -> nipLink nip ]
              ] ]

    let private limitations (document: RelayInformation.Document) : IView =
        let listed (items: string list) = if items.IsEmpty then None else Some (String.concat ", " items)
        let rows = [
            for key, limit in document.Limitation do
                row (limitationName key) (valueText (limitText key limit))
            for what, fees in document.Fees do
                for fee in fees do
                    row $"Fee, {what}" (valueText (feeText fee))
            yield! textRow "Terms of service" document.TermsOfService
            yield! textRow "Privacy policy" document.PrivacyPolicy
            yield! textRow "Posting policy" document.PostingPolicy
            yield! textRow "Countries" (listed document.Countries)
            yield! textRow "Languages" (listed document.Languages)
            yield! textRow "Topics" (listed document.Tags)
        ]
        Common.infoCard "Limitations and policies" []
            (if rows.IsEmpty then "It states none." else "What it takes, and on what terms.")
            rows

    // When it happened: the time, and the day too when it was not today
    let private loggedAt (at: DateTime) =
        let local = DateTime.SpecifyKind(at, DateTimeKind.Utc).ToLocalTime()
        if local.Date = DateTime.Today then local.ToString "HH:mm:ss" else local.ToString "MMM d, HH:mm"

    let private logKind = function
        | LogNotice -> "Notice", Colors.link, "It sent a notice (NOTICE)"
        | LogClosed _ -> "Closed", Colors.warning, "It ended a subscription (CLOSED)"
        | LogRefused _ -> "Refused", Colors.warning, "It did not take a note published on it"
        | LogConnectionFailed -> "Failed", Colors.error, "The app could not connect to it, or lost the connection"
        | LogLoginFailed _ -> "Login", Colors.warning, "The app could not log in on it (NIP-42): it refused the login, or did not answer it"

    let private logEntry (store: DomainStore) (entry: RelayLogEntry) : IView =
        let label, color, tip = logKind entry.Kind
        let detail =
            match entry.Kind with
            | LogClosed subscription -> Some $"Subscription {subscription}"
            | LogRefused note -> Some $"Note {Shareable.encode (Note note)}"
            | LogLoginFailed account -> Some $"As {authorName store account}"
            | LogNotice | LogConnectionFailed -> None
        DockPanel.create [
            DockPanel.children [
                TextBlock.create (Attrs.caption @ [
                    TextBlock.dock Dock.Left
                    TextBlock.width 90.0
                    TextBlock.margin (Thickness(0.0, 2.0, 0.0, 0.0))
                    TextBlock.text (loggedAt entry.At)
                    ToolTip.tip (Common.fullDate entry.At)
                ])
                Border.create [
                    Border.dock Dock.Left
                    Border.width 64.0
                    Border.margin (Thickness(0.0, 0.0, 10.0, 0.0))
                    Border.padding (Thickness(0.0, 1.0))
                    Border.verticalAlignment VerticalAlignment.Top
                    Border.cornerRadius Radius.small
                    Border.borderBrush color
                    Border.borderThickness 1.0
                    ToolTip.tip tip
                    Border.child (
                        TextBlock.create [
                            TextBlock.horizontalAlignment HorizontalAlignment.Center
                            TextBlock.fontSize FontSizes.tiny
                            TextBlock.foreground color
                            TextBlock.text label
                        ])
                ]
                StackPanel.create [
                    StackPanel.spacing 2.0
                    StackPanel.children [
                        // It can be selected, to copy it
                        SelectableTextBlock.create [
                            SelectableTextBlock.textWrapping TextWrapping.Wrap
                            SelectableTextBlock.text (if String.IsNullOrWhiteSpace entry.Message then "(no reason given)" else entry.Message)
                        ]
                        match detail with
                        | Some detail ->
                            SelectableTextBlock.create [
                                SelectableTextBlock.textWrapping TextWrapping.Wrap
                                SelectableTextBlock.fontSize FontSizes.small
                                SelectableTextBlock.foreground Colors.muted
                                SelectableTextBlock.text detail
                            ]
                        | None -> ()
                    ]
                ]
            ]
        ]

    /// What the relay told the app, and what went wrong with it
    let private log (store: DomainStore) (entries: RelayLogEntry list) : IView =
        Common.infoCard $"Notices and errors ({entries.Length})" []
            (if entries.IsEmpty then
                "Nothing yet: since the app started, the relay sent no notice and nothing went wrong with it."
             else
                $"What the relay told the app, and what went wrong with it, since the app started: the latest {RelayLog.size}, newest first.")
            [ for entry in entries -> logEntry store entry ]


    let private countOf (count: int) (one: string) (many: string) =
        if count = 1 then $"1 {one}" else $"{count:N0} {many}"

    // A few named, or how many
    let private fewOrCount (names: string list) (one: string) (many: string) =
        if names.Length <= 3 then String.concat ", " names else countOf names.Length one many

    // What a filter asks for, a row for each of its fields
    let private filterRows (store: DomainStore) (filter: Client.SubscriptionFilter) : IView list =
        let text (value: string) : IView = TextBlock.create (Attrs.wrappedText @ [ TextBlock.text value ])
        let accounts (keys: AuthorId list) = fewOrCount (keys |> List.map (authorName store)) "account" "accounts"
        let date (at: DateTime) = DateTime.SpecifyKind(at, DateTimeKind.Utc).ToLocalTime().ToString "MMM d, yyyy, HH:mm:ss"
        let rows = [
            if not filter.Ids.IsEmpty then row "Ids" (text (countOf filter.Ids.Length "event" "events"))
            if not filter.Kinds.IsEmpty then
                row "Kinds" (text (filter.Kinds |> List.map (fun kind -> $"{int kind} ({Feed.kindName kind})") |> String.concat ", "))
            if not filter.Authors.IsEmpty then row "Authors" (text (accounts filter.Authors))
            if not filter.PubKeys.IsEmpty then row "Tagging (#p)" (text (accounts filter.PubKeys))
            if not filter.Events.IsEmpty then row "Tagging (#e)" (text (countOf filter.Events.Length "event" "events"))
            for Tag (name, values) in filter.Tags do
                let short = values.Length <= 3 && values |> List.forall (fun value -> value.Length <= 32)
                row $"#{name}" (text (if short then String.concat ", " values else countOf values.Length "value" "values"))
            match filter.Since with Some since -> row "Since" (text (date since)) | None -> ()
            match filter.Until with Some until -> row "Until" (text (date until)) | None -> ()
            match filter.Limit with Some limit -> row "Limit" (text (countOf limit "event" "events")) | None -> ()
        ]
        if rows.IsEmpty then [ text "Every event" ] else rows

    let private progressBadge (progress: Nostra.Ndk.State.SubscriptionProgress) : IView =
        let label, color, tip =
            match progress with
            | Nostra.Ndk.State.Sending ->
                "Sending", Colors.link, "The relay is sending the events it holds: it has not said it sent them all (EOSE)"
            | Nostra.Ndk.State.Live ->
                "Live", Colors.success, "The relay sent the events it held (EOSE), and sends the new ones as they come"
            | Nostra.Ndk.State.AwaitingAuthentication ->
                "Logging in", Colors.link, "The relay wants the app to log in (NIP-42) first: the subscription is sent again once it has"
            | Nostra.Ndk.State.Closed _ ->
                "Closed", Colors.warning, "The relay ended the subscription (CLOSED)"
        Border.create [
            Border.dock Dock.Left
            Border.width 64.0
            Border.margin (Thickness(0.0, 0.0, 10.0, 0.0))
            Border.padding (Thickness(0.0, 1.0))
            Border.verticalAlignment VerticalAlignment.Top
            Border.cornerRadius Radius.small
            Border.borderBrush color
            Border.borderThickness 1.0
            ToolTip.tip tip
            Border.child (
                TextBlock.create [
                    TextBlock.horizontalAlignment HorizontalAlignment.Center
                    TextBlock.fontSize FontSizes.tiny
                    TextBlock.foreground color
                    TextBlock.text label
                ])
        ]

    // Whom a subscription is for, and why the relay gets it
    let private ownerText (store: DomainStore) (subscription: Nostra.Ndk.State.RelaySubscription) =
        match subscription.Subscription.Owner with
        | Nostra.Ndk.RelayPool.NamedRelaysOnly -> "For this relay alone"
        | owner ->
            let forWhom =
                match owner with
                | Nostra.Ndk.RelayPool.Account account -> $"For {authorName store account}"
                | _ -> "For the app"
            if subscription.Named then $"{forWhom}, sent here as a relay it names" else forWhom

    // A subscription: what it is for, its id, its filters, what the relay did with it, and the
    // request the relay got, shown on demand
    let private subscriptionItem (store: DomainStore) (shownRequests: Set<string>) (subscription: Nostra.Ndk.State.RelaySubscription) dispatch : IView =
        let filters = subscription.Subscription.Filters
        let shown = shownRequests.Contains subscription.Id
        let purpose = NostrService.subscriptionPurpose subscription.Id
        Border.create [
            Border.padding (Thickness 10.0)
            Border.cornerRadius Radius.small
            Border.borderBrush Colors.borderColor
            Border.borderThickness 1.0
            Border.child (
                DockPanel.create [
                    DockPanel.children [
                        progressBadge subscription.Progress
                        Button.create (Attrs.secondaryButton @ [
                            Button.dock Dock.Right
                            Button.verticalAlignment VerticalAlignment.Top
                            Button.margin (Thickness(10.0, 0.0, 0.0, 0.0))
                            Button.fontSize FontSizes.small
                            Button.content (if shown then "Hide request" else "Show request")
                            ToolTip.tip "The subscription as the relay got it (REQ)"
                            Button.onClick (fun _ -> dispatch (ToggleRequest subscription.Id))
                        ])
                        StackPanel.create [
                            StackPanel.spacing 6.0
                            StackPanel.children [
                                StackPanel.create [
                                    StackPanel.spacing 2.0
                                    StackPanel.children [
                                        TextBlock.create (Attrs.wrappedText @ [
                                            TextBlock.fontWeight FontWeight.SemiBold
                                            TextBlock.text (purpose |> Option.defaultValue subscription.Id)
                                        ])
                                        // The id can be selected, to copy it
                                        SelectableTextBlock.create [
                                            SelectableTextBlock.textWrapping TextWrapping.Wrap
                                            SelectableTextBlock.fontSize FontSizes.small
                                            SelectableTextBlock.foreground Colors.muted
                                            SelectableTextBlock.text (
                                                match purpose with
                                                | Some _ -> $"{subscription.Id} · {ownerText store subscription}"
                                                | None -> ownerText store subscription)
                                        ]
                                    ]
                                ]
                                match subscription.Progress with
                                | Nostra.Ndk.State.Closed reason ->
                                    SelectableTextBlock.create [
                                        SelectableTextBlock.textWrapping TextWrapping.Wrap
                                        SelectableTextBlock.foreground Colors.warning
                                        SelectableTextBlock.text (
                                            if String.IsNullOrWhiteSpace reason then "The relay ended it, without a reason."
                                            else $"The relay ended it: {reason}")
                                    ]
                                | Nostra.Ndk.State.Sending | Nostra.Ndk.State.Live | Nostra.Ndk.State.AwaitingAuthentication -> ()
                                for index, filter in List.indexed filters do
                                    StackPanel.create [
                                        StackPanel.spacing 2.0
                                        StackPanel.children [
                                            if filters.Length > 1 then
                                                TextBlock.create (Attrs.caption @ [ TextBlock.text $"Filter {index + 1} of {filters.Length}" ])
                                            yield! filterRows store filter
                                        ]
                                    ]
                                if shown then
                                    let request = Client.Request.serialize (Client.Request.CMSubscribe (subscription.Id, filters))
                                    DockPanel.create [
                                        DockPanel.children [
                                            Border.create [
                                                Border.dock Dock.Right
                                                Border.margin (Thickness(6.0, 0.0, 0.0, 0.0))
                                                Border.verticalAlignment VerticalAlignment.Top
                                                Border.child (Common.copyButton request)
                                            ]
                                            // A follow list's authors make a long request: it scrolls
                                            TextBox.create [
                                                TextBox.text request
                                                TextBox.isReadOnly true
                                                TextBox.maxHeight 220.0
                                                TextBox.fontFamily Common.monospace
                                                TextBox.fontSize FontSizes.small
                                                TextBox.textWrapping TextWrapping.Wrap
                                            ]
                                        ]
                                    ]
                            ]
                        ]
                    ]
                ])
        ]

    /// The subscriptions the app sent the relay and has not closed, as the latest relay snapshot
    /// saw them
    let private subscriptions (store: DomainStore) (document: RelayInformation.Document option) (model: Model) dispatch : IView =
        match DomainStore.relaySubscriptions model.Url store with
        | None ->
            Common.infoCard "Subscriptions" [] "None: the app is not connected to it." []
        | Some [] ->
            Common.infoCard "Subscriptions (0)" [] "None: the app is connected to it, but asks it for nothing now." []
        | Some relaySubscriptions ->
            let limit =
                document
                |> Option.bind (fun document ->
                    document.Limitation |> List.tryPick (function "max_subscriptions", RelayInformation.Number most -> Some most | _ -> None))
                |> Option.map (fun most -> $" It takes {most:N0} at most.")
                |> Option.defaultValue ""
            Common.infoCard $"Subscriptions ({relaySubscriptions.Length})" []
                $"What the app asks of it now: each subscription (REQ) by its id, with its filters, and what the relay did with it.{limit}"
                [ for subscription in relaySubscriptions -> subscriptionItem store model.ShownRequests subscription dispatch ]

    let private raw (json: string) : IView =
        Common.infoCard "Information document" [] "The relay's information (NIP-11) as it sent it." [
            Common.copyableField "JSON" json false
        ]

    /// The page. `appRelays` are the shared relays, from Settings. `accountRelays` is the account's
    /// relay list, and `listBlocked` says why it cannot change now, if it cannot.
    let view (store: DomainStore) (feed: Feed.Model) (appRelays: RelayConfig list) (accountRelays: RelayList.Relay list) (listBlocked: string option) (model: Model) feedDispatch dispatch : IView =
        let relayDocument = DomainStore.relayDocument model.Url store
        let document = relayDocument |> Option.bind RelayDocument.document
        let appRelay = appRelays |> List.tryFind (fun relay -> isShowing relay.Url model)
        let listed = accountRelays |> List.tryFind (fun relay -> isShowing relay.Url model) |> Option.map _.Usage
        DockPanel.create [
            DockPanel.children [
                header dispatch
                ScrollViewer.create [
                    ScrollViewer.verticalScrollBarVisibility ScrollBarVisibility.Auto
                    ScrollViewer.content (
                        StackPanel.create [
                            StackPanel.orientation Orientation.Vertical
                            StackPanel.spacing 12.0
                            // Room for the scroll bar
                            StackPanel.margin (Thickness(0.0, 0.0, 16.0, 12.0))
                            StackPanel.children [
                                summary model.Url relayDocument listed listBlocked dispatch
                                match document with
                                | Some document ->
                                    Common.sideBySide (basicInformation store feed document feedDispatch) (connection store model.Url (Some document) appRelay listed)
                                    supportedNips document
                                    limitations document
                                | None ->
                                    connection store model.Url None appRelay listed
                                subscriptions store document model dispatch
                                match relayDocument with
                                | Some (DocumentLoaded (_, json)) -> raw json
                                | _ -> ()
                                // At the bottom of the page
                                log store (DomainStore.relayLog model.Url store)
                            ]
                        ]
                    )
                ]
                // A new page for each relay, which starts at the top
                |> View.withKey $"relay:{RelayInformation.normalizeUrl model.Url}"
            ]
        ]
