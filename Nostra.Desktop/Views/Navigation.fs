namespace Nostra.Desktop

open Avalonia
open Avalonia.Controls
open Avalonia.FuncUI.DSL
open Avalonia.FuncUI.Types
open Avalonia.Layout
open Avalonia.Media
open AsyncImageLoader
open Nostra
open Styles

module Navigation =

    type Model = {
        CurrentPage: AppPage
        // In the order they were added
        Accounts: Account list
        // The public key of the account the app shows, one of Accounts
        CurrentAccount: AuthorId option
        ShowAccountSwitcher: bool
        // The key typed to add an account. It is cleared as soon as it is submitted, since it
        // may be an nsec.
        NewAccountInput: string
        NewAccountError: string option
    }

    type Msg =
        | NavigateTo of AppPage
        | ToggleAccountSwitcher
        | SwitchAccount of AuthorId
        | CloseAccountSwitcher
        | UpdateNewAccountInput of string
        | AddAccount

    type ExternalMsg =
        | NoOp
        | PageChanged of AppPage
        // The app shows another account
        | AccountSwitched of previous: AuthorId option * current: AuthorId

    let init () = {
        CurrentPage = HomePage
        Accounts = []
        CurrentAccount = None
        ShowAccountSwitcher = false
        NewAccountInput = ""
        NewAccountError = None
    }

    /// The account the app shows
    let currentAccount (model: Model) =
        model.CurrentAccount
        |> Option.bind (fun key -> model.Accounts |> List.tryFind (fun account -> AuthorId.equals account.PublicKey key))

    let isCurrentAccount (key: AuthorId) (model: Model) =
        model.CurrentAccount |> Option.exists (AuthorId.equals key)

    /// Changes the account with that public key, if there is one
    let updateAccount (key: AuthorId) (change: Account -> Account) (model: Model) =
        { model with
            Accounts =
                model.Accounts
                |> List.map (fun account -> if AuthorId.equals account.PublicKey key then change account else account) }

    /// Adds an account. An account that is already there is kept, and gets the secret key it lacked.
    let addAccount (account: Account) (model: Model) =
        if model.Accounts |> List.exists (fun known -> AuthorId.equals known.PublicKey account.PublicKey) then
            model
            |> updateAccount account.PublicKey (fun known ->
                { known with SecretKey = known.SecretKey |> Option.orElse account.SecretKey })
        else
            { model with Accounts = model.Accounts @ [ account ] }

    /// Shows the account with that public key. Showing the account already shown changes nothing.
    let showAccount (key: AuthorId) (model: Model) =
        if isCurrentAccount key model then
            model, NoOp
        else
            { model with CurrentAccount = Some key }, AccountSwitched (model.CurrentAccount, key)

    let update (msg: Msg) (model: Model) : Model * ExternalMsg =
        match msg with
        | NavigateTo page ->
            { model with CurrentPage = page; ShowAccountSwitcher = false }, PageChanged page
        | ToggleAccountSwitcher ->
            { model with
                ShowAccountSwitcher = not model.ShowAccountSwitcher
                NewAccountInput = ""
                NewAccountError = None }, NoOp
        | SwitchAccount key ->
            showAccount key { model with ShowAccountSwitcher = false }
        | CloseAccountSwitcher ->
            { model with ShowAccountSwitcher = false }, NoOp
        | UpdateNewAccountInput text ->
            { model with NewAccountInput = text }, NoOp
        | AddAccount ->
            match Account.parseKey model.NewAccountInput with
            | Ok (publicKey, secretKey) ->
                { model with ShowAccountSwitcher = false; NewAccountInput = ""; NewAccountError = None }
                |> addAccount (Account.create publicKey secretKey)
                |> showAccount publicKey
            | Error reason ->
                { model with NewAccountInput = ""; NewAccountError = Some reason }, NoOp

    let private menuItem (currentPage: AppPage) (page: AppPage) (icon: string) (label: string) dispatch =
        let isSelected = currentPage = page
        Button.create [
            Button.classes (if isSelected then ["nav-item"; "selected"] else ["nav-item"])
            Button.horizontalAlignment HorizontalAlignment.Stretch
            Button.horizontalContentAlignment HorizontalAlignment.Left
            Button.padding (Thickness(15.0, 10.0))
            Button.background (if isSelected then Colors.selectedBackground else Brushes.Transparent)
            Button.onClick (fun _ -> dispatch (NavigateTo page))
            Button.content (
                StackPanel.create [
                    StackPanel.orientation Orientation.Horizontal
                    StackPanel.spacing 12.0
                    StackPanel.children [
                        TextBlock.create [
                            TextBlock.text icon
                            TextBlock.fontSize FontSizes.medium
                            TextBlock.width 20.0
                        ]
                        TextBlock.create [
                            TextBlock.text label
                            TextBlock.fontSize FontSizes.normal
                            TextBlock.foreground (if isSelected then Colors.selectedText else Colors.normalText)
                        ]
                    ]
                ]
            )
        ]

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

    let private accountItem (account: Account) (isCurrentAccount: bool) dispatch =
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
                        | Some url -> avatarImage url 32.0
                        | None -> avatarPlaceholder account.Name 32.0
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

    /// Adds an account from the key typed: an nsec, which can publish, or an npub or hex public
    /// key, which can only read
    let private newAccountForm (model: Model) dispatch =
        StackPanel.create [
            StackPanel.orientation Orientation.Vertical
            StackPanel.spacing 6.0
            StackPanel.margin (Thickness(5.0, 8.0, 5.0, 5.0))
            StackPanel.children [
                TextBox.create [
                    TextBox.placeHolderText "nsec, npub or hex key"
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
                    Button.content "Add account"
                    Button.isEnabled (model.NewAccountInput.Trim().Length > 0)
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
    let private accountSwitcher (model: Model) dispatch =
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
                        for account in model.Accounts do
                            accountItem account (isCurrentAccount account.PublicKey model) dispatch
                        newAccountForm model dispatch
                    ]
                ]
            )
        ]

    let private currentAccountView (model: Model) dispatch : IView =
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
                            | Some url -> avatarImage url 40.0
                            | None -> avatarPlaceholder account.Name 40.0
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

    let view (model: Model) (stats: ConnectionStats) dispatch =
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
                    Border.child (currentAccountView model dispatch)
                ]

                if model.ShowAccountSwitcher then
                    accountSwitcher model dispatch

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
                        menuItem model.CurrentPage NotificationsPage "🔔" "Notifications" dispatch
                        menuItem model.CurrentPage BookmarksPage "🔖" "Bookmarks" dispatch
                        menuItem model.CurrentPage SearchPage "🔍" "Search" dispatch
                        menuItem model.CurrentPage SettingsPage "⚙" "Settings" dispatch
                    ]
                ]
            ]
        ]
