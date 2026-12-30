namespace Nostra.Desktop

open Avalonia
open Avalonia.Controls
open Avalonia.Controls.Shapes
open Avalonia.FuncUI.DSL
open Avalonia.FuncUI.Types
open Avalonia.Layout
open Avalonia.Media
open AsyncImageLoader
open Nostra
open Styles

module Navigation =

    /// An account whose feed is shown without being added, from its author's page. While it
    /// is shown it is the current account, read only, but it is not listed or saved.
    type Visit = {
        Account: Account
        /// The account shown before, which the app goes back to
        ReturnTo: AuthorId option
    }

    type Model = {
        // In the order they were added
        Accounts: Account list
        // The public key of the account the app shows: one of Accounts, or the one visited
        CurrentAccount: AuthorId option
        // The account visited, when the app shows it: CurrentAccount is its key
        Visit: Visit option
        ShowAccountSwitcher: bool
        // The key typed to add an account. It is cleared as soon as it is submitted, since it
        // may be an nsec. A NIP-05 address stays while it is looked up, and after a failure.
        NewAccountInput: string
        NewAccountError: string option
        // The NIP-05 address typed to add an account, while App looks up the key it names: the
        // account is added when the answer comes, unless something else was typed meanwhile
        LookingUp: string option
    }

    type Msg =
        // A page chosen in the sidebar's menu: its column of Home's opens, or shows when it is open
        | Choose of AppPage
        | ToggleAccountSwitcher
        | SwitchAccount of AuthorId
        | CloseAccountSwitcher
        | UpdateNewAccountInput of string
        | AddAccount
        // What a NIP-05 address typed to add an account names (App's answer to `LookUpAccount`)
        | AccountAddressResolved of address: string * Result<AuthorId, string>
        // Shows an author's feed without adding their account
        | VisitAccount of AuthorId
        // Goes back to the account shown before the visit
        | EndVisit
        // The relays' summary was clicked: the relay traffic panel opens or closes
        | ToggleRelayTraffic

    type ExternalMsg =
        | NoOp
        // A page chosen in the sidebar's menu: App opens its column of Home's, or shows it
        | PageChosen of AppPage
        // The app shows another account, or none
        | AccountSwitched of previous: AuthorId option * current: AuthorId option
        // The key a NIP-05 address names is wanted, to add its account: App answers `AccountAddressResolved`
        | LookUpAccount of address: string
        // The relay traffic panel opens or closes (`TrafficPanel`)
        | RelayTrafficToggled

    let init () = {
        Accounts = []
        CurrentAccount = None
        Visit = None
        ShowAccountSwitcher = false
        NewAccountInput = ""
        NewAccountError = None
        LookingUp = None
    }

    /// The saved accounts, showing the one shown last. Without accounts, Home's welcome screen
    /// has the form to add one.
    let withSavedAccounts (saved: AccountStore.Saved) (model: Model) =
        { model with
            Accounts = saved.Accounts
            CurrentAccount = saved.Current }

    /// What is saved of the accounts. During a visit, the account shown last is the one visited from.
    let savedAccounts (model: Model) : AccountStore.Saved =
        { Accounts = model.Accounts
          Current =
            match model.Visit with
            | Some visit -> visit.ReturnTo
            | None -> model.CurrentAccount }

    /// The account the app shows: one of the accounts, or the one visited
    let currentAccount (model: Model) =
        match model.Visit with
        | Some visit -> Some visit.Account
        | None ->
            model.CurrentAccount
            |> Option.bind (fun key -> model.Accounts |> List.tryFind (fun account -> AuthorId.equals account.PublicKey key))

    let isCurrentAccount (key: AuthorId) (model: Model) =
        model.CurrentAccount |> Option.exists (AuthorId.equals key)

    /// The account shown before the visit, if one is visited
    let returnAccount (model: Model) =
        model.Visit
        |> Option.bind _.ReturnTo
        |> Option.bind (fun key -> model.Accounts |> List.tryFind (fun account -> AuthorId.equals account.PublicKey key))

    /// Changes the account with that public key, if there is one: one of the accounts, or the one visited
    let updateAccount (key: AuthorId) (change: Account -> Account) (model: Model) =
        { model with
            Accounts =
                model.Accounts
                |> List.map (fun account -> if AuthorId.equals account.PublicKey key then change account else account)
            Visit =
                model.Visit
                |> Option.map (fun visit ->
                    if AuthorId.equals visit.Account.PublicKey key then { visit with Account = change visit.Account } else visit) }

    /// Adds an account. An account that is already there is kept, and gets the secret key it lacked.
    /// The account visited stays shown, as an account now: what the visit learned of it is kept.
    let addAccount (account: Account) (model: Model) =
        match model.Visit with
        | Some visit when AuthorId.equals visit.Account.PublicKey account.PublicKey ->
            { model with
                Accounts = model.Accounts @ [ { visit.Account with SecretKey = account.SecretKey } ]
                Visit = None }
        | _ when model.Accounts |> List.exists (fun known -> AuthorId.equals known.PublicKey account.PublicKey) ->
            model
            |> updateAccount account.PublicKey (fun known ->
                { known with SecretKey = known.SecretKey |> Option.orElse account.SecretKey })
        | _ ->
            { model with Accounts = model.Accounts @ [ account ] }

    /// Shows the account with that public key, ending a visit. Showing the account already shown changes nothing.
    let showAccount (key: AuthorId) (model: Model) =
        if isCurrentAccount key model then
            model, NoOp
        else
            { model with CurrentAccount = Some key; Visit = None }, AccountSwitched (model.CurrentAccount, Some key)

    /// Shows an author's feed without adding their account. One of the accounts is shown as
    /// itself, and a visit during a visit still goes back to the account shown before the first.
    let visitAccount (key: AuthorId) (model: Model) =
        if isCurrentAccount key model then
            model, NoOp
        elif model.Accounts |> List.exists (fun account -> AuthorId.equals account.PublicKey key) then
            showAccount key model
        else
            let returnTo =
                match model.Visit with
                | Some visit -> visit.ReturnTo
                | None -> model.CurrentAccount
            { model with
                CurrentAccount = Some key
                Visit = Some { Account = Account.create key None; ReturnTo = returnTo } },
            AccountSwitched (model.CurrentAccount, Some key)

    /// Goes back to the account shown before the visit
    let endVisit (model: Model) =
        match model.Visit with
        | Some visit ->
            { model with CurrentAccount = visit.ReturnTo; Visit = None },
            AccountSwitched (model.CurrentAccount, visit.ReturnTo)
        | None -> model, NoOp

    let update (msg: Msg) (model: Model) : Model * ExternalMsg =
        match msg with
        | Choose page -> { model with ShowAccountSwitcher = false }, PageChosen page
        | ToggleAccountSwitcher ->
            { model with
                ShowAccountSwitcher = not model.ShowAccountSwitcher
                NewAccountInput = ""
                NewAccountError = None
                LookingUp = None }, NoOp
        | SwitchAccount key ->
            showAccount key { model with ShowAccountSwitcher = false }
        | CloseAccountSwitcher ->
            { model with ShowAccountSwitcher = false }, NoOp
        | ToggleRelayTraffic -> model, RelayTrafficToggled
        // Typing again forgets the address looked up. A box drawn again hears the text it is
        // given, which changes nothing.
        | UpdateNewAccountInput text when text = model.NewAccountInput -> model, NoOp
        | UpdateNewAccountInput text ->
            { model with NewAccountInput = text; LookingUp = None }, NoOp
        | AddAccount when model.LookingUp.IsSome -> model, NoOp
        | AddAccount ->
            match Nostra.Nip05.parse model.NewAccountInput |> Option.map Nostra.Nip05.text with
            | Some address ->
                { model with NewAccountError = None; LookingUp = Some address }, LookUpAccount address
            | None ->
                match Account.parseKey model.NewAccountInput with
                | Ok (publicKey, secretKey) ->
                    { model with ShowAccountSwitcher = false; NewAccountInput = ""; NewAccountError = None }
                    |> addAccount (Account.create publicKey secretKey)
                    |> showAccount publicKey
                | Error reason ->
                    { model with NewAccountInput = ""; NewAccountError = Some reason }, NoOp
        // An address names a public key only: its account is read only
        | AccountAddressResolved (address, Ok publicKey) when model.LookingUp = Some address ->
            { model with ShowAccountSwitcher = false; NewAccountInput = ""; NewAccountError = None; LookingUp = None }
            |> addAccount (Account.create publicKey None)
            |> showAccount publicKey
        | AccountAddressResolved (address, Error reason) when model.LookingUp = Some address ->
            { model with LookingUp = None; NewAccountError = Some $"{reason.TrimEnd '.'}." }, NoOp
        | AccountAddressResolved _ -> model, NoOp
        | VisitAccount key ->
            visitAccount key { model with ShowAccountSwitcher = false }
        | EndVisit ->
            endVisit model

    /// A menu item: its icon, its label, and a badge at its right end. `compact`: its icon alone,
    /// the badge over its corner and the label in its tip.
    let private menuItemWith (compact: bool) (isOpen: AppPage -> bool) (page: AppPage) (icon: IView) (label: string) (badge: IView option) dispatch =
        let isSelected = isOpen page
        let iconBox =
            Border.create [
                Border.width 20.0
                Border.verticalAlignment VerticalAlignment.Center
                Border.child icon
            ]
        Button.create [
            Button.classes (if isSelected then ["nav-item"; "selected"] else ["nav-item"])
            Button.horizontalAlignment HorizontalAlignment.Stretch
            Button.horizontalContentAlignment HorizontalAlignment.Stretch
            Button.padding (Thickness(15.0, 10.0))
            Button.background (if isSelected then Colors.selectedBackground else Brushes.Transparent)
            if compact then ToolTip.tip label
            Button.onClick (fun _ -> dispatch (Choose page))
            Button.content (
                if compact then
                    Panel.create [
                        Panel.children [
                            iconBox
                            match badge with
                            | Some badge ->
                                Border.create [
                                    Border.horizontalAlignment HorizontalAlignment.Right
                                    Border.verticalAlignment VerticalAlignment.Top
                                    // Over the icon's top right corner, into the padding
                                    Border.margin (Thickness(0.0, -8.0, -13.0, 0.0))
                                    Border.child badge
                                ]
                            | None -> ()
                        ]
                    ] :> IView
                else
                    DockPanel.create [
                        DockPanel.children [
                            match badge with
                            | Some badge -> Border.create [ Border.dock Dock.Right; Border.child badge ]
                            | None -> ()
                            StackPanel.create [
                                StackPanel.orientation Orientation.Horizontal
                                StackPanel.spacing 12.0
                                StackPanel.children [
                                    iconBox
                                    TextBlock.create [
                                        TextBlock.text label
                                        TextBlock.fontSize FontSizes.normal
                                        TextBlock.verticalAlignment VerticalAlignment.Center
                                        TextBlock.foreground (if isSelected then Colors.selectedText else Colors.normalText)
                                    ]
                                ]
                            ]
                        ]
                    ]
            )
        ]

    let private menuItem (compact: bool) (isOpen: AppPage -> bool) (page: AppPage) (icon: string) (label: string) dispatch =
        let emoji =
            TextBlock.create [
                TextBlock.text icon
                TextBlock.fontSize FontSizes.medium
            ]
        menuItemWith compact isOpen page emoji label None dispatch

    // A bell, drawn with round strokes in a box of 16 by 16: its dome and flared rim, the knob on
    // top and the clapper under it. A path, unlike an emoji, takes a color.
    let private bellIcon =
        lazy (Geometry.Parse "M 2.5,12 H 13.5 L 12,10 V 6.8 A 4,4 0 0 0 4,6.8 V 10 Z M 8,1.3 V 2.8 M 6.5,13.6 A 1.5,1.5 0 0 0 9.5,13.6")

    /// Notifications, with a bell that turns amber and a count of the new ones while there are any
    let private notificationsItem (compact: bool) (isOpen: AppPage -> bool) (unread: int) dispatch =
        let brush = if unread > 0 then Colors.notification else Colors.normalText
        let bell =
            Path.create [
                Path.data bellIcon.Value
                Path.width 17.0
                Path.height 17.0
                Path.stretch Stretch.Uniform
                Path.stroke brush
                Path.strokeThickness 1.5
                Path.strokeLineCap PenLineCap.Round
                Path.strokeJoin PenLineJoin.Round
                if unread > 0 then Path.fill brush
            ]
        let badge = if unread = 0 then None else Some (Common.countBadge unread (if unread = 1 then "1 new notification" else $"{unread} new notifications"))
        menuItemWith compact isOpen NotificationsPage bell "Notifications" badge dispatch

    // An envelope and its flap, drawn as the bell is
    let private envelopeIcon =
        lazy (Geometry.Parse "M 2,4 H 14 V 12.5 H 2 Z M 2.5,4.5 L 8,9 L 13.5,4.5")

    /// Messages, with an envelope that turns the notifications' color and a count of the unread
    /// messages while there are any
    let private messagesItem (compact: bool) (isOpen: AppPage -> bool) (unread: int) dispatch =
        let brush = if unread > 0 then Colors.notification else Colors.normalText
        let envelope =
            Path.create [
                Path.data envelopeIcon.Value
                Path.width 17.0
                Path.height 17.0
                Path.stretch Stretch.Uniform
                Path.stroke brush
                Path.strokeThickness 1.5
                Path.strokeLineCap PenLineCap.Round
                Path.strokeJoin PenLineJoin.Round
            ]
        let badge = if unread = 0 then None else Some (Common.countBadge unread (if unread = 1 then "1 unread message" else $"{unread} unread messages"))
        menuItemWith compact isOpen MessagesPage envelope "Messages" badge dispatch

    // An account's picture: the URL of its profile's, and its name, which the accounts file keeps
    let private accountPicture (showsPictures: bool) (size: float) (account: Account) =
        Feed.profilePictureOf size (Some account.PublicKey) (Some account.Name) None (account.Picture |> Option.filter (fun _ -> showsPictures)) []

    // An account to switch to. `followed`: the account shown follows it, and its picture has the badge.
    let private accountItem (account: Account) (isCurrentAccount: bool) (followed: bool) (showsPictures: bool) dispatch =
        Button.create [
            Button.classes ["account-item"]
            Button.horizontalAlignment HorizontalAlignment.Stretch
            Button.horizontalContentAlignment HorizontalAlignment.Left
            Button.padding (Thickness(10.0, 8.0))
            Button.background (if isCurrentAccount then Colors.selectedBackground else Brushes.Transparent)
            Button.onClick (fun _ -> dispatch (SwitchAccount account.PublicKey))
            Button.content (
                StackPanel.create [
                    StackPanel.orientation Orientation.Horizontal
                    StackPanel.spacing 10.0
                    StackPanel.children [
                        accountPicture showsPictures 32.0 account |> Common.withFollowBadge followed 32.0
                        StackPanel.create [
                            StackPanel.orientation Orientation.Vertical
                            StackPanel.verticalAlignment VerticalAlignment.Center
                            StackPanel.children [
                                TextBlock.create (Attrs.ellipsisText @ [
                                    TextBlock.text account.Name
                                    TextBlock.fontSize FontSizes.normal
                                    TextBlock.foreground Colors.normalText
                                    TextBlock.maxWidth 120.0
                                ])
                                if account.SecretKey.IsNone then
                                    TextBlock.create [
                                        TextBlock.text "Read only"
                                        TextBlock.fontSize FontSizes.small
                                        TextBlock.foreground Colors.mutedText
                                    ]
                            ]
                        ]
                    ]
                ]
            )
        ]

    /// Adds an account from what is typed: an nsec, which can publish, or an npub, hex public
    /// key or NIP-05 address, which can only read. In the account switcher, and on Home's
    /// welcome screen while there is no account (`placeholder`: what the box says while empty).
    let addAccountForm (placeholder: string) (model: Model) dispatch =
        StackPanel.create [
            StackPanel.orientation Orientation.Vertical
            StackPanel.spacing 6.0
            StackPanel.children [
                TextBox.create [
                    TextBox.placeHolderText placeholder
                    // An nsec is a secret: it is hidden as it is typed
                    TextBox.passwordChar (if TypedKey.holdsSecret model.NewAccountInput then '•' else '\000')
                    TextBox.text model.NewAccountInput
                    TextBox.onTextChanged (UpdateNewAccountInput >> dispatch)
                    TextBox.onKeyDown (fun args ->
                        if args.Key = Avalonia.Input.Key.Enter then
                            args.Handled <- true
                            dispatch AddAccount)
                ]
                Button.create (Attrs.primaryButton @ [
                    Button.horizontalAlignment HorizontalAlignment.Stretch
                    Button.horizontalContentAlignment HorizontalAlignment.Center
                    Button.content (if model.LookingUp.IsSome then "Looking up the address…" else "Add account")
                    Button.isEnabled (model.NewAccountInput.Trim().Length > 0 && model.LookingUp.IsNone)
                    Button.onClick (fun _ -> dispatch AddAccount)
                ])
                match model.NewAccountError with
                | Some error ->
                    TextBlock.create (Attrs.wrappedText @ [
                        TextBlock.fontSize FontSizes.small
                        TextBlock.foreground Colors.error
                        TextBlock.text error
                    ])
                | None -> ()
            ]
        ]

    /// Opens above the current account: the accounts to switch to, and a form to add one
    let private accountSwitcher (model: Model) (showsPictures: bool) dispatch =
        Border.create [
            Border.dock Dock.Bottom
            Border.margin (Thickness(5.0))
            Border.background Colors.popupBackground
            Border.cornerRadius (CornerRadius(8.0))
            Border.padding (Thickness(5.0))
            Border.child (
                StackPanel.create [
                    StackPanel.orientation Orientation.Vertical
                    StackPanel.spacing 2.0
                    StackPanel.children [
                        // Whom the account shown follows: those of the accounts have the badge
                        let follows =
                            currentAccount model
                            |> Option.map (fun shown -> shown.Following |> List.map AuthorId.toBytes |> Set.ofList)
                            |> Option.defaultValue Set.empty
                        for account in model.Accounts do
                            let isCurrent = isCurrentAccount account.PublicKey model
                            let followed = not isCurrent && follows.Contains (AuthorId.toBytes account.PublicKey)
                            accountItem account isCurrent followed showsPictures dispatch
                        Border.create [
                            Border.margin (Thickness(5.0, 8.0, 5.0, 5.0))
                            Border.child (addAccountForm "nsec, npub, hex or NIP-05" model dispatch)
                        ]
                    ]
                ]
            )
        ]

    /// The account shown, which opens the account switcher. `compact`: its picture alone, its
    /// name in its tip.
    let private currentAccountView (compact: bool) (model: Model) (showsPictures: bool) dispatch : IView =
        match currentAccount model with
        | Some account ->
            let detail =
                if model.Visit.IsSome then
                    "Visiting, read only"
                else
                    let npub = Shareable.encodeNpub account.PublicKey
                    $"{npub.[0..12]}..."
            Button.create [
                Button.classes ["current-account"]
                Button.horizontalAlignment HorizontalAlignment.Stretch
                Button.horizontalContentAlignment (if compact then HorizontalAlignment.Center else HorizontalAlignment.Left)
                Button.padding (Thickness(10.0, 12.0))
                Button.background Brushes.Transparent
                if compact then ToolTip.tip $"{account.Name}\n{detail}"
                Button.onClick (fun _ -> dispatch ToggleAccountSwitcher)
                Button.content (
                    StackPanel.create [
                        StackPanel.orientation Orientation.Horizontal
                        StackPanel.spacing 10.0
                        StackPanel.children [
                            accountPicture showsPictures 40.0 account
                            StackPanel.create [
                                StackPanel.orientation Orientation.Vertical
                                StackPanel.verticalAlignment VerticalAlignment.Center
                                StackPanel.isVisible (not compact)
                                StackPanel.children [
                                    TextBlock.create [
                                        TextBlock.text account.Name
                                        TextBlock.fontSize FontSizes.normal
                                        TextBlock.foreground Colors.normalText
                                        TextBlock.fontWeight FontWeight.SemiBold
                                    ]
                                    TextBlock.create [
                                        TextBlock.text detail
                                        TextBlock.fontSize FontSizes.small
                                        TextBlock.foreground Colors.mutedText
                                    ]
                                ]
                            ]
                        ]
                    ]
                )
            ]
        | None ->
            Button.create [
                Button.horizontalAlignment HorizontalAlignment.Stretch
                Button.horizontalContentAlignment (if compact then HorizontalAlignment.Center else HorizontalAlignment.Left)
                Button.padding (Thickness(10.0))
                Button.background Brushes.Transparent
                if compact then ToolTip.tip "No account: add one"
                Button.onClick (fun _ -> dispatch ToggleAccountSwitcher)
                Button.content (
                    TextBlock.create [
                        TextBlock.text (if compact then "+" else "No account: add one")
                        TextBlock.fontSize (if compact then FontSizes.large else FontSizes.small)
                        TextBlock.foreground Colors.mutedText
                    ]
                )
            ]

    /// Above every page during a visit: whose feed is shown, and the way back to the account
    /// shown before. None when no account is visited.
    let visitBar (model: Model) dispatch : IView option =
        model.Visit
        |> Option.map (fun visit ->
            let back =
                match visit.ReturnTo, returnAccount model with
                | _, Some account -> $"Back to {account.Name}"
                | Some _, None -> "Back to your account"
                | None, None -> "Close"
            Border.create [
                Border.background Colors.selectedBackground
                Border.borderBrush Colors.borderColor
                Border.borderThickness (Thickness(0.0, 0.0, 0.0, 1.0))
                Border.padding (Thickness(16.0, 8.0))
                Border.child (
                    DockPanel.create [
                        DockPanel.children [
                            Button.create (Attrs.primaryButton @ [
                                Button.dock Dock.Right
                                Button.verticalAlignment VerticalAlignment.Center
                                Button.padding (Thickness(14.0, 6.0))
                                Button.content back
                                Button.onClick (fun _ -> dispatch EndVisit)
                            ])
                            StackPanel.create [
                                StackPanel.verticalAlignment VerticalAlignment.Center
                                StackPanel.margin (Thickness(0.0, 0.0, 12.0, 0.0))
                                StackPanel.children [
                                    TextBlock.create (Attrs.ellipsisText @ [
                                        TextBlock.fontWeight FontWeight.SemiBold
                                        TextBlock.text $"Viewing {visit.Account.Name}'s feed"
                                    ])
                                    TextBlock.create (Attrs.caption @ Attrs.wrappedText @ [
                                        TextBlock.text "The notes of the accounts they follow, as if their account were added: read only, and not added to your accounts."
                                    ])
                                ]
                            ]
                        ]
                    ])
            ]
            :> IView)

    /// `showsPictures`: whether profile pictures are shown (Settings > Content). `unread`: how
    /// many notifications are new, and `unreadMessages` how many private messages are unread.
    /// `trafficShown`: whether the relay traffic panel is open, which the relays' summary toggles.
    /// `isOpen`: whether a page of the menu has its column in Home: its item is lit.
    /// `compact`: the sidebar shows its icons alone, narrower (`Dimensions.compactSidebarWidth`),
    /// their names in their tips, as Home's columns want the room; not while the account switcher
    /// is open, which needs it.
    let view (model: Model) (stats: ConnectionStats) (showsPictures: bool) (unread: int) (unreadMessages: int) (trafficShown: bool) (isOpen: AppPage -> bool) (compact: bool) dispatch =
        let compact = compact && not model.ShowAccountSwitcher
        let statsLines =
            [ $"EVENTS RECV {stats.EventsReceived}"
              $"EVENTS STOR {stats.EventsStored}"
              $"RELAYS CONN {stats.RelaysConnected}"
              $"SUBSCRIPTIONS {stats.ActiveSubscriptions}" ]
        let trafficTip =
            if trafficShown then "Hide the relay traffic"
            else "Show the relay traffic: what the app sends to its relays and what they answer, as it goes"
        DockPanel.create [
            DockPanel.dock Dock.Left
            DockPanel.width (if compact then Dimensions.compactSidebarWidth else Dimensions.sidebarWidth)
            DockPanel.background Colors.sidebarBackground
            DockPanel.children [
                // Current account at bottom
                Border.create [
                    Border.dock Dock.Bottom
                    Border.borderThickness (Thickness(0.0, 1.0, 0.0, 0.0))
                    Border.borderBrush Colors.borderColor
                    Border.child (currentAccountView compact model showsPictures dispatch)
                ]

                if model.ShowAccountSwitcher then
                    accountSwitcher model showsPictures dispatch

                // Stats panel above account: a click opens or closes the relay traffic panel, and
                // it is lit while the panel is open. Compact, the relays connected alone, and
                // the rest in its tip.
                Button.create [
                    Button.dock Dock.Bottom
                    Button.horizontalAlignment HorizontalAlignment.Stretch
                    Button.horizontalContentAlignment (if compact then HorizontalAlignment.Center else HorizontalAlignment.Left)
                    Button.padding Spacing.small
                    Button.cornerRadius (CornerRadius 0.0)
                    Button.background (if trafficShown then Colors.selectedBackground else Colors.statusPanelBackground)
                    ToolTip.tip (if compact then String.concat "\n" statsLines + "\n\n" + trafficTip else trafficTip)
                    Button.onClick (fun _ -> dispatch ToggleRelayTraffic)
                    Button.content (
                        StackPanel.create [
                            StackPanel.orientation Orientation.Vertical
                            StackPanel.spacing 3.0
                            StackPanel.children [
                                if compact then
                                    TextBlock.create (Attrs.statsText @ [
                                        TextBlock.horizontalAlignment HorizontalAlignment.Center
                                        TextBlock.text "RELAYS"
                                    ])
                                    TextBlock.create (Attrs.statsText @ [
                                        TextBlock.horizontalAlignment HorizontalAlignment.Center
                                        TextBlock.text (string stats.RelaysConnected)
                                    ])
                                else
                                    for line in statsLines do
                                        TextBlock.create (Attrs.statsText @ [ TextBlock.text line ])
                            ]
                        ]
                    )
                ]

                // Navigation menu
                StackPanel.create [
                    StackPanel.orientation Orientation.Vertical
                    StackPanel.margin (Thickness(0.0, 10.0, 0.0, 0.0))
                    StackPanel.children [
                        menuItem compact isOpen HomePage "🏠" "Home" dispatch
                        menuItem compact isOpen ArticlesPage "📰" "Articles" dispatch
                        notificationsItem compact isOpen unread dispatch
                        messagesItem compact isOpen unreadMessages dispatch
                        menuItem compact isOpen BookmarksPage "🔖" "Bookmarks" dispatch
                        menuItem compact isOpen SearchPage "🔍" "Search" dispatch
                        menuItem compact isOpen SettingsPage "⚙" "Settings" dispatch
                    ]
                ]
            ]
        ]
