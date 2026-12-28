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
        CurrentPage: AppPage
        // The pages shown before the current one, the latest first: Back goes to the first
        History: AppPage list
        // How many times each page was chosen in the menu while another was shown. A page
        // chosen is drawn anew, from its start, even one kept hidden (see App's contentView).
        Choices: Map<AppPage, int>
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
        | NavigateTo of AppPage
        // A page chosen in the sidebar's menu: shown from its start (the list of chats, not the
        // chat shown last)
        | Choose of AppPage
        // Goes to the page shown before the current one
        | GoBack
        // Goes back to a page shown before, as when a page Home opened over it closes
        | GoBackTo of AppPage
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

    type ExternalMsg =
        | NoOp
        | PageChanged of AppPage
        // A page chosen in the sidebar's menu, shown from its start
        | PageChosen of AppPage
        // The app shows another account, or none
        | AccountSwitched of previous: AuthorId option * current: AuthorId option
        // The key a NIP-05 address names is wanted, to add its account: App answers `AccountAddressResolved`
        | LookUpAccount of address: string

    let init () = {
        CurrentPage = HomePage
        History = []
        Choices = Map.empty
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

    /// How many pages Back can go through
    let historyLimit = 20

    /// Back on `page`, the latest time it was shown: what was shown before it is what Back goes
    /// to next. A page the history lost is shown, and the history kept.
    let private goBackTo (page: AppPage) (model: Model) =
        let history =
            match List.tryFindIndex ((=) page) model.History with
            | Some index -> List.skip (index + 1) model.History
            | None -> model.History
        { model with CurrentPage = page; History = history; ShowAccountSwitcher = false }, PageChanged page

    let rec update (msg: Msg) (model: Model) : Model * ExternalMsg =
        match msg with
        | NavigateTo page when page = model.CurrentPage ->
            { model with ShowAccountSwitcher = false }, PageChanged page
        | NavigateTo page ->
            { model with
                CurrentPage = page
                History = model.CurrentPage :: model.History |> List.truncate historyLimit
                ShowAccountSwitcher = false }, PageChanged page
        | Choose page ->
            let model =
                if page = model.CurrentPage then model
                else { model with Choices = model.Choices.Change(page, fun n -> Some (Option.defaultValue 0 n + 1)) }
            match update (NavigateTo page) model with
            | chosen, PageChanged page -> chosen, PageChosen page
            | chosen, other -> chosen, other
        // Home, where the app starts, when the history is empty
        | GoBack -> goBackTo (List.tryHead model.History |> Option.defaultValue HomePage) model
        | GoBackTo page -> goBackTo page model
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
        // Typing again forgets the address looked up. A box drawn again hears the text it is
        // given, which changes nothing.
        | UpdateNewAccountInput text when text = model.NewAccountInput -> model, NoOp
        | UpdateNewAccountInput text ->
            { model with NewAccountInput = text; LookingUp = None }, NoOp
        | AddAccount when model.LookingUp.IsSome -> model, NoOp
        | AddAccount ->
            match NostrService.tryNip05Address model.NewAccountInput with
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

    /// A menu item: its icon, its label, and a badge at its right end
    let private menuItemWith (currentPage: AppPage) (page: AppPage) (icon: IView) (label: string) (badge: IView option) dispatch =
        let isSelected = currentPage = page
        Button.create [
            Button.classes (if isSelected then ["nav-item"; "selected"] else ["nav-item"])
            Button.horizontalAlignment HorizontalAlignment.Stretch
            Button.horizontalContentAlignment HorizontalAlignment.Stretch
            Button.padding (Thickness(15.0, 10.0))
            Button.background (if isSelected then Colors.selectedBackground else Brushes.Transparent)
            Button.onClick (fun _ -> dispatch (Choose page))
            Button.content (
                DockPanel.create [
                    DockPanel.children [
                        match badge with
                        | Some badge -> Border.create [ Border.dock Dock.Right; Border.child badge ]
                        | None -> ()
                        StackPanel.create [
                            StackPanel.orientation Orientation.Horizontal
                            StackPanel.spacing 12.0
                            StackPanel.children [
                                Border.create [
                                    Border.width 20.0
                                    Border.verticalAlignment VerticalAlignment.Center
                                    Border.child icon
                                ]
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

    let private menuItem (currentPage: AppPage) (page: AppPage) (icon: string) (label: string) dispatch =
        let emoji =
            TextBlock.create [
                TextBlock.text icon
                TextBlock.fontSize FontSizes.medium
            ]
        menuItemWith currentPage page emoji label None dispatch

    // A bell, drawn with round strokes in a box of 16 by 16: its dome and flared rim, the knob on
    // top and the clapper under it. A path, unlike an emoji, takes a color.
    let private bellIcon =
        lazy (Geometry.Parse "M 2.5,12 H 13.5 L 12,10 V 6.8 A 4,4 0 0 0 4,6.8 V 10 Z M 8,1.3 V 2.8 M 6.5,13.6 A 1.5,1.5 0 0 0 9.5,13.6")

    /// Notifications, with a bell that turns amber and a count of the new ones while there are any
    let private notificationsItem (currentPage: AppPage) (unread: int) dispatch =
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
        let badge =
            if unread = 0 then None
            else
                Some (
                    Border.create [
                        Border.minWidth 20.0
                        Border.height 18.0
                        Border.padding (Thickness(6.0, 0.0))
                        Border.cornerRadius (CornerRadius 9.0)
                        Border.verticalAlignment VerticalAlignment.Center
                        Border.background Colors.notificationBadge
                        ToolTip.tip (if unread = 1 then "1 new notification" else $"{unread} new notifications")
                        Border.child (
                            TextBlock.create [
                                TextBlock.text (if unread > 99 then "99+" else string unread)
                                TextBlock.fontSize FontSizes.tiny
                                TextBlock.fontWeight FontWeight.Bold
                                TextBlock.foreground Brushes.White
                                TextBlock.horizontalAlignment HorizontalAlignment.Center
                                TextBlock.verticalAlignment VerticalAlignment.Center
                            ])
                    ]
                    :> IView)
        menuItemWith currentPage NotificationsPage bell "Notifications" badge dispatch

    // An envelope and its flap, drawn as the bell is
    let private envelopeIcon =
        lazy (Geometry.Parse "M 2,4 H 14 V 12.5 H 2 Z M 2.5,4.5 L 8,9 L 13.5,4.5")

    /// Messages, with an envelope that turns the notifications' color and a count of the unread
    /// messages while there are any
    let private messagesItem (currentPage: AppPage) (unread: int) dispatch =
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
        let badge =
            if unread = 0 then None
            else
                Some (
                    Border.create [
                        Border.minWidth 20.0
                        Border.height 18.0
                        Border.padding (Thickness(6.0, 0.0))
                        Border.cornerRadius (CornerRadius 9.0)
                        Border.verticalAlignment VerticalAlignment.Center
                        Border.background Colors.notificationBadge
                        ToolTip.tip (if unread = 1 then "1 unread message" else $"{unread} unread messages")
                        Border.child (
                            TextBlock.create [
                                TextBlock.text (if unread > 99 then "99+" else string unread)
                                TextBlock.fontSize FontSizes.tiny
                                TextBlock.fontWeight FontWeight.Bold
                                TextBlock.foreground Brushes.White
                                TextBlock.horizontalAlignment HorizontalAlignment.Center
                                TextBlock.verticalAlignment VerticalAlignment.Center
                            ])
                    ]
                    :> IView)
        menuItemWith currentPage MessagesPage envelope "Messages" badge dispatch

    let private avatarImage (url: string) (size: float) =
        let imageView =
            Image.create [
                Image.width size
                Image.height size
                Image.stretch Stretch.UniformToFill
                Image.init (fun img -> ImageLoader.SetSource(img, url))
            ]
        Border.create [
            Border.width size
            Border.height size
            Border.cornerRadius (CornerRadius(size / 2.0))
            Border.clipToBounds true
            Border.child imageView
        ]
        // The picture is loaded when the image is created, so another picture needs another image
        |> View.withKey url

    let private avatarPlaceholder (name: string) (size: float) =
        let initial = if name.Length > 0 then name.[0..0].ToUpper() else "?"
        Border.create [
            Border.width size
            Border.height size
            Border.cornerRadius (CornerRadius(size / 2.0))
            Border.background Colors.avatarPlaceholder
            Border.child (
                TextBlock.create [
                    TextBlock.text initial
                    TextBlock.foreground Brushes.White
                    TextBlock.fontSize (size / 2.5)
                    TextBlock.horizontalAlignment HorizontalAlignment.Center
                    TextBlock.verticalAlignment VerticalAlignment.Center
                ]
            )
        ]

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
                        match account.Picture with
                        | Some url when showsPictures -> avatarImage url 32.0 |> Common.withFollowBadge followed 32.0
                        | _ -> avatarPlaceholder account.Name 32.0 |> Common.withFollowBadge followed 32.0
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
                    TextBox.passwordChar (if model.NewAccountInput.TrimStart().StartsWith "nsec" then '•' else '\000')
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

    let private currentAccountView (model: Model) (showsPictures: bool) dispatch : IView =
        match currentAccount model with
        | Some account ->
            Button.create [
                Button.classes ["current-account"]
                Button.horizontalAlignment HorizontalAlignment.Stretch
                Button.horizontalContentAlignment HorizontalAlignment.Left
                Button.padding (Thickness(10.0, 12.0))
                Button.background Brushes.Transparent
                Button.onClick (fun _ -> dispatch ToggleAccountSwitcher)
                Button.content (
                    StackPanel.create [
                        StackPanel.orientation Orientation.Horizontal
                        StackPanel.spacing 10.0
                        StackPanel.children [
                            match account.Picture with
                            | Some url when showsPictures -> avatarImage url 40.0
                            | _ -> avatarPlaceholder account.Name 40.0
                            StackPanel.create [
                                StackPanel.orientation Orientation.Vertical
                                StackPanel.verticalAlignment VerticalAlignment.Center
                                StackPanel.children [
                                    TextBlock.create [
                                        TextBlock.text account.Name
                                        TextBlock.fontSize FontSizes.normal
                                        TextBlock.foreground Colors.normalText
                                        TextBlock.fontWeight FontWeight.SemiBold
                                    ]
                                    TextBlock.create [
                                        TextBlock.text (
                                            if model.Visit.IsSome then
                                                "Visiting, read only"
                                            else
                                                let npub = Shareable.encodeNpub account.PublicKey
                                                $"{npub.[0..12]}..."
                                        )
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
                Button.horizontalContentAlignment HorizontalAlignment.Left
                Button.padding (Thickness(10.0))
                Button.background Brushes.Transparent
                Button.onClick (fun _ -> dispatch ToggleAccountSwitcher)
                Button.content (
                    TextBlock.create [
                        TextBlock.text "No account: add one"
                        TextBlock.fontSize FontSizes.small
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
    let view (model: Model) (stats: ConnectionStats) (showsPictures: bool) (unread: int) (unreadMessages: int) dispatch =
        DockPanel.create [
            DockPanel.dock Dock.Left
            DockPanel.width Dimensions.sidebarWidth
            DockPanel.background Colors.sidebarBackground
            DockPanel.children [
                // Current account at bottom
                Border.create [
                    Border.dock Dock.Bottom
                    Border.borderThickness (Thickness(0.0, 1.0, 0.0, 0.0))
                    Border.borderBrush Colors.borderColor
                    Border.child (currentAccountView model showsPictures dispatch)
                ]

                if model.ShowAccountSwitcher then
                    accountSwitcher model showsPictures dispatch

                // Stats panel above account
                Border.create [
                    Border.dock Dock.Bottom
                    Border.padding Spacing.small
                    Border.background Colors.statusPanelBackground
                    Border.child (
                        StackPanel.create [
                            StackPanel.orientation Orientation.Vertical
                            StackPanel.spacing 3.0
                            StackPanel.children [
                                TextBlock.create (Attrs.statsText @ [
                                    TextBlock.text $"EVENTS RECV {stats.EventsReceived}"
                                ])
                                TextBlock.create (Attrs.statsText @ [
                                    TextBlock.text $"EVENTS STOR {stats.EventsStored}"
                                ])
                                TextBlock.create (Attrs.statsText @ [
                                    TextBlock.text $"RELAYS CONN {stats.RelaysConnected}"
                                ])
                                TextBlock.create (Attrs.statsText @ [
                                    TextBlock.text $"SUBSCRIPTIONS {stats.ActiveSubscriptions}"
                                ])
                            ]
                        ]
                    )
                ]

                // Navigation menu
                StackPanel.create [
                    StackPanel.orientation Orientation.Vertical
                    StackPanel.margin (Thickness(0.0, 10.0, 0.0, 0.0))
                    StackPanel.children [
                        menuItem model.CurrentPage HomePage "🏠" "Home" dispatch
                        menuItem model.CurrentPage ArticlesPage "📰" "Articles" dispatch
                        notificationsItem model.CurrentPage unread dispatch
                        messagesItem model.CurrentPage unreadMessages dispatch
                        menuItem model.CurrentPage BookmarksPage "🔖" "Bookmarks" dispatch
                        menuItem model.CurrentPage SearchPage "🔍" "Search" dispatch
                        menuItem model.CurrentPage SettingsPage "⚙" "Settings" dispatch
                    ]
                ]
            ]
        ]
