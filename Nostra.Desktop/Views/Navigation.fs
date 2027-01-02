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

    /// The sidebar: every account, each of which opens its feed and lists its pages under it
    /// when expanded, a form to add one, the app's settings and the relays' summary. Every
    /// account is live at once: there is no account shown.
    type Model = {
        // In the order they were added
        Accounts: Account list
        // The accounts whose pages are listed under them, by the hex of their key
        Expanded: Set<string>
        // Whether the form to add an account is open
        ShowAddAccount: bool
        // The key typed to add an account. It is cleared as soon as it is submitted, since it
        // may be an nsec. A NIP-05 address stays while it is looked up, and after a failure.
        NewAccountInput: string
        NewAccountError: string option
        // The NIP-05 address typed to add an account, while App looks up the key it names: the
        // account is added when the answer comes, unless something else was typed meanwhile
        LookingUp: string option
        // The passwords typed under a secret key (`KeyPasswords.wanted`): twice for an nsec to
        // save encrypted, once for an ncryptsec. Cleared with the key.
        NewAccountPassword: string
        NewAccountPasswordAgain: string
        // While App encrypts or opens the key submitted (`ResolveAccountKey`)
        ResolvingKey: bool
        // The public key (hex) of the secret key "New key" made, while the box holds it: the
        // account added from it is a new one (`AccountCreated`). Typing forgets it.
        Generated: string option
    }

    type Msg =
        // An account's page chosen in the sidebar: its column of Home's opens, or shows when it is
        // open. Its Home is its feed.
        | Choose of AuthorId * AppPage
        // The app's settings chosen, as a page is
        | ChooseAppSettings
        // An account's pages are listed under it, or no longer
        | ToggleExpanded of AuthorId
        | ToggleAddAccount
        | UpdateNewAccountInput of string
        | UpdateNewAccountPassword of string
        | UpdateNewAccountPasswordAgain of string
        | AddAccount
        // "New key": a new secret key, made here, is put in the box, to add its account as any
        // nsec typed is (with a password or not)
        | GenerateKey
        // What a NIP-05 address typed to add an account names (App's answer to `LookUpAccount`)
        | AccountAddressResolved of address: string * Result<AuthorId, string>
        // The key submitted to add an account, and how it is saved, or why not (App's answer to
        // `ResolveAccountKey`)
        | AccountKeyResolved of Result<SecretKey * EncryptedSecretKey option, string>
        // The relays' summary was clicked: the relay traffic panel opens or closes
        | ToggleRelayTraffic
        // A locked account's lock was clicked: the prompt for passwords shows
        | UnlockClicked
        // A right click on an account chose what its Home shows: the accounts it follows (None),
        // or one of its tag feeds, by the "d" tag of its set
        | ChooseFeed of AuthorId * identifier: string option
        // Its menu's "Tag feeds…": Settings > Feeds, where they are made
        | EditTagFeeds of AuthorId

    type ExternalMsg =
        | NoOp
        // An account's page chosen in the sidebar: App opens its column of Home's, or shows it
        | PageChosen of AuthorId * AppPage
        // The app's settings chosen: App opens their column, or shows it
        | AppSettingsChosen
        // An account was added, or one already there given the secret key it lacked: App opens
        // its session if it has none, and its feed
        | AccountAdded of AuthorId
        // A new account was added, from the key "New key" made: App opens its session, and its
        // Settings > Account, where its key can be copied and its profile written
        | AccountCreated of AuthorId
        // The key a NIP-05 address names is wanted, to add its account: App answers `AccountAddressResolved`
        | LookUpAccount of address: string
        // An nsec to encrypt with its password, or an ncryptsec to open with its: App does it off
        // the UI thread and answers `AccountKeyResolved`
        | ResolveAccountKey of KeyPasswords.Submission
        // The relay traffic panel opens or closes (`TrafficPanel`)
        | RelayTrafficToggled
        // The prompt that unlocks the locked accounts is wanted
        | UnlockWanted
        // What the account's Home shows was chosen: its column shows it, or opens on it
        | FeedChosen of AuthorId * identifier: string option
        // The account's Settings > Feeds is wanted
        | TagFeedsWanted of AuthorId

    /// What an account's Home can show, which a right click on it chooses from: its tag feeds,
    /// by the "d" tag of their sets and their titles, and the one it shows (None: the accounts
    /// it follows)
    type AccountFeeds = {
        Tagged: (string * string) list
        Shown: string option
    }

    let init () = {
        Accounts = []
        Expanded = Set.empty
        ShowAddAccount = false
        NewAccountInput = ""
        NewAccountError = None
        LookingUp = None
        NewAccountPassword = ""
        NewAccountPasswordAgain = ""
        ResolvingKey = false
        Generated = None
    }

    /// The saved accounts, the first expanded. Without accounts, Home's welcome screen has the
    /// form to add one.
    let withSavedAccounts (saved: AccountStore.Saved) (model: Model) =
        { model with
            Accounts = saved.Accounts
            Expanded = saved.Accounts |> List.tryHead |> Option.map (_.PublicKey >> AuthorId.toHex) |> Option.toList |> Set.ofList }

    /// What is saved of the accounts, with the one the compose box wrote as last (`current`)
    let savedAccounts (current: AuthorId option) (model: Model) : AccountStore.Saved =
        { Accounts = model.Accounts; Current = current }

    /// The account with that public key, if it is one of the accounts
    let account (key: AuthorId) (model: Model) =
        model.Accounts |> List.tryFind (fun account -> AuthorId.equals account.PublicKey key)

    /// Changes the account with that public key, if there is one
    let updateAccount (key: AuthorId) (change: Account -> Account) (model: Model) =
        { model with
            Accounts =
                model.Accounts
                |> List.map (fun account -> if AuthorId.equals account.PublicKey key then change account else account) }

    /// Adds an account, expanded. An account that is already there is kept, and gets the secret
    /// key it lacked.
    let addAccount (added: Account) (model: Model) =
        let model =
            match account added.PublicKey model with
            | Some _ ->
                model
                |> updateAccount added.PublicKey (fun known ->
                    { known with
                        SecretKey = known.SecretKey |> Option.orElse added.SecretKey
                        Encrypted = known.Encrypted |> Option.orElse added.Encrypted })
            | None -> { model with Accounts = model.Accounts @ [ added ] }
        { model with Expanded = model.Expanded.Add (AuthorId.toHex added.PublicKey) }, AccountAdded added.PublicKey

    /// Without the account with that public key: its row, and its secret key with it
    let removeAccount (key: AuthorId) (model: Model) =
        { model with
            Accounts = model.Accounts |> List.filter (fun account -> not (AuthorId.equals account.PublicKey key))
            Expanded = model.Expanded.Remove (AuthorId.toHex key) }

    let private formClosed (model: Model) =
        { model with
            ShowAddAccount = false; NewAccountInput = ""; NewAccountError = None; LookingUp = None
            NewAccountPassword = ""; NewAccountPasswordAgain = ""; ResolvingKey = false; Generated = None }

    /// `addAccount` from the form, which closes: an account of the key "New key" made is a new one
    let private addFromForm (added: Account) (model: Model) =
        let isNew = model.Generated = Some (AuthorId.toHex added.PublicKey)
        match formClosed model |> addAccount added with
        | model, AccountAdded key when isNew -> model, AccountCreated key
        | added -> added

    let update (msg: Msg) (model: Model) : Model * ExternalMsg =
        match msg with
        | Choose (account, page) -> model, PageChosen (account, page)
        | ChooseAppSettings -> model, AppSettingsChosen
        | UnlockClicked -> model, UnlockWanted
        | ChooseFeed (account, identifier) -> model, FeedChosen (account, identifier)
        | EditTagFeeds account -> model, TagFeedsWanted account
        | ToggleExpanded account ->
            let key = AuthorId.toHex account
            { model with Expanded = if model.Expanded.Contains key then model.Expanded.Remove key else model.Expanded.Add key }, NoOp
        | ToggleAddAccount ->
            { formClosed model with ShowAddAccount = not model.ShowAddAccount }, NoOp
        | ToggleRelayTraffic -> model, RelayTrafficToggled
        // Typing again forgets the address looked up, and the key "New key" made. A box drawn
        // again hears the text it is given, which changes nothing.
        | UpdateNewAccountInput text when text = model.NewAccountInput -> model, NoOp
        | UpdateNewAccountInput text ->
            { model with NewAccountInput = text; LookingUp = None; Generated = None }, NoOp
        | UpdateNewAccountPassword text -> { model with NewAccountPassword = text }, NoOp
        | UpdateNewAccountPasswordAgain text -> { model with NewAccountPasswordAgain = text }, NoOp
        | GenerateKey when model.LookingUp.IsSome || model.ResolvingKey -> model, NoOp
        // In the box as an nsec typed would be, hidden: it goes no further until it is added,
        // with the password typed under it or none
        | GenerateKey ->
            let secret = SecretKey.createNewRandom ()
            { model with
                NewAccountInput = Shareable.encodeNsec secret
                NewAccountError = None
                NewAccountPassword = ""
                NewAccountPasswordAgain = ""
                Generated = Some (AuthorId.toHex (SecretKey.getPubKey secret)) }, NoOp
        | AddAccount when model.LookingUp.IsSome || model.ResolvingKey -> model, NoOp
        | AddAccount ->
            let typed = TypedKey.read model.NewAccountInput
            match Nostra.Nip05.parse model.NewAccountInput |> Option.map Nostra.Nip05.text with
            | Some address ->
                { model with NewAccountError = None; LookingUp = Some address }, LookUpAccount address
            | None when KeyPasswords.wanted typed <> KeyPasswords.NoPassword ->
                match KeyPasswords.submission typed model.NewAccountPassword model.NewAccountPasswordAgain with
                | Ok (KeyPasswords.Plain secret) ->
                    model |> addFromForm (Account.create (SecretKey.getPubKey secret) (Some secret))
                | Ok submission ->
                    { model with NewAccountError = None; ResolvingKey = true }, ResolveAccountKey submission
                | Error reason ->
                    { model with NewAccountError = Some reason; NewAccountPassword = ""; NewAccountPasswordAgain = "" }, NoOp
            | None ->
                match Account.parseKey model.NewAccountInput with
                | Ok (publicKey, secretKey) -> model |> addFromForm (Account.create publicKey secretKey)
                | Error reason ->
                    { model with NewAccountInput = ""; NewAccountError = Some reason; NewAccountPassword = ""; NewAccountPasswordAgain = "" }, NoOp
        // Saved encrypted when it came with a password: its nsec is never written
        | AccountKeyResolved (Ok (secret, encrypted)) when model.ResolvingKey ->
            model |> addFromForm { Account.create (SecretKey.getPubKey secret) (Some secret) with Encrypted = encrypted }
        | AccountKeyResolved (Error reason) when model.ResolvingKey ->
            { model with ResolvingKey = false; NewAccountError = Some reason; NewAccountPassword = ""; NewAccountPasswordAgain = "" }, NoOp
        | AccountKeyResolved _ -> model, NoOp
        // An address names a public key only: its account is read only
        | AccountAddressResolved (address, Ok publicKey) when model.LookingUp = Some address ->
            model |> addFromForm (Account.create publicKey None)
        | AccountAddressResolved (address, Error reason) when model.LookingUp = Some address ->
            { model with LookingUp = None; NewAccountError = Some $"{reason.TrimEnd '.'}." }, NoOp
        | AccountAddressResolved _ -> model, NoOp

    /// A menu item: its icon, its label, and a badge at its right end; lit while its page is
    /// open (`isSelected`), and `choose` on a click. `compact`: its icon alone, the badge over its
    /// corner and the label in its tip. `indent`: how far right it starts, under its account.
    let private menuItemWith (compact: bool) (indent: float) (isSelected: bool) (choose: Msg) (icon: IView) (label: string) (badge: IView option) dispatch =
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
            Button.padding (if compact then Thickness(15.0, 8.0) else Thickness(15.0 + indent, 8.0, 15.0, 8.0))
            Button.background (if isSelected then Colors.selectedBackground else Brushes.Transparent)
            if compact then ToolTip.tip label
            // The item at a place may choose another page at the next render
            Button.onClick ((fun _ -> dispatch choose), SubPatchOptions.OnChangeOf choose)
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

    let private emojiIcon (icon: string) : IView =
        TextBlock.create [
            TextBlock.text icon
            TextBlock.fontSize FontSizes.medium
        ]

    // How far an account's pages start right of it
    let private pageIndent = 22.0

    let private menuItem (compact: bool) (isOpen: AppPage -> bool) (account: AuthorId) (page: AppPage) (icon: string) (label: string) dispatch =
        menuItemWith compact pageIndent (isOpen page) (Choose (account, page)) (emojiIcon icon) label None dispatch

    // A bell, drawn with round strokes in a box of 16 by 16: its dome and flared rim, the knob on
    // top and the clapper under it. A path, unlike an emoji, takes a color.
    let private bellIcon =
        lazy (Geometry.Parse "M 2.5,12 H 13.5 L 12,10 V 6.8 A 4,4 0 0 0 4,6.8 V 10 Z M 8,1.3 V 2.8 M 6.5,13.6 A 1.5,1.5 0 0 0 9.5,13.6")

    /// Notifications, with a bell that turns amber and a count of the new ones while there are any
    let private notificationsItem (compact: bool) (isOpen: AppPage -> bool) (account: AuthorId) (unread: int) dispatch =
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
        menuItemWith compact pageIndent (isOpen NotificationsPage) (Choose (account, NotificationsPage)) bell "Notifications" badge dispatch

    // An envelope and its flap, drawn as the bell is
    let private envelopeIcon =
        lazy (Geometry.Parse "M 2,4 H 14 V 12.5 H 2 Z M 2.5,4.5 L 8,9 L 13.5,4.5")

    /// Messages, with an envelope that turns the notifications' color and a count of the unread
    /// messages while there are any
    let private messagesItem (compact: bool) (isOpen: AppPage -> bool) (account: AuthorId) (unread: int) dispatch =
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
        menuItemWith compact pageIndent (isOpen MessagesPage) (Choose (account, MessagesPage)) envelope "Messages" badge dispatch

    // An account's picture: the URL of its profile's, and its name, which the accounts file keeps
    let private accountPicture (showsPictures: bool) (size: float) (account: Account) =
        Pictures.profilePictureOf size (Some account.PublicKey) (Some account.Name) None (account.Picture |> Option.filter (fun _ -> showsPictures)) []

    /// Adds an account from what is typed: an nsec or an ncryptsec (NIP-49), which can publish,
    /// or an npub, hex public key or NIP-05 address, which can only read. An nsec can be given a
    /// password, typed twice: it is then saved encrypted, and never as it is. An ncryptsec needs
    /// the password that opens it, and stays saved as it is. "Generate a new key" puts a new
    /// nsec in the box, for a new account, added the same way. In the sidebar, and on Home's
    /// welcome screen while there is no account (`placeholder`: what the box says while empty).
    let addAccountForm (placeholder: string) (model: Model) dispatch =
        let wanted = KeyPasswords.wanted (TypedKey.read model.NewAccountInput)
        let busy = model.LookingUp.IsSome || model.ResolvingKey
        StackPanel.create [
            StackPanel.orientation Orientation.Vertical
            StackPanel.spacing 6.0
            StackPanel.children [
                TextBox.create [
                    TextBox.placeHolderText placeholder
                    // An nsec is a secret, an ncryptsec nearly one: they are hidden as they are typed
                    TextBox.passwordChar (if TypedKey.holdsSecret model.NewAccountInput then '•' else '\000')
                    TextBox.text model.NewAccountInput
                    TextBox.onTextChanged (UpdateNewAccountInput >> dispatch)
                    TextBox.onKeyDown (fun args ->
                        if args.Key = Avalonia.Input.Key.Enter then
                            args.Handled <- true
                            dispatch AddAccount)
                ]
                Common.note Colors.mutedText (
                    model.Generated
                    |> Option.map (fun _ ->
                        "A new secret key, made here: no one else has it. Add the account, with a password or none, then keep a copy of the key (its Settings > Account shows it): it cannot be recovered."))
                yield! Common.keyPasswordBoxes wanted model.NewAccountPassword model.NewAccountPasswordAgain
                    (UpdateNewAccountPassword >> dispatch) (UpdateNewAccountPasswordAgain >> dispatch) (fun () -> dispatch AddAccount)
                Button.create (Attrs.primaryButton @ [
                    Button.horizontalAlignment HorizontalAlignment.Stretch
                    Button.horizontalContentAlignment HorizontalAlignment.Center
                    Button.content (
                        if model.LookingUp.IsSome then "Looking up the address…"
                        elif model.ResolvingKey && wanted = KeyPasswords.ItsPassword then "Opening the key…"
                        elif model.ResolvingKey then "Encrypting the key…"
                        else "Add account")
                    Button.isEnabled (model.NewAccountInput.Trim().Length > 0 && not busy)
                    Button.onClick (fun _ -> dispatch AddAccount)
                ])
                Button.create [
                    Button.horizontalAlignment HorizontalAlignment.Stretch
                    Button.horizontalContentAlignment HorizontalAlignment.Center
                    Button.content "Generate a new key"
                    ToolTip.tip "Make a secret key for a new account, which no one else has. Nothing is published until the account publishes its profile or a note."
                    Button.isEnabled (not busy)
                    Button.onClick (fun _ -> dispatch GenerateKey)
                ]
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

    /// An account's row: its picture, its name, and "Read only" without its secret key or
    /// "Locked" while its password is not typed, or the new notifications and unread messages
    /// while its pages are not listed. A click opens its feed, lit while it is open; the chevron
    /// lists its pages under it, or hides them; a locked account's 🔒 shows the prompt that
    /// unlocks it. `compact`: its picture alone, its name in its tip, the count over the
    /// picture's corner.
    /// The title of the tag feed an account's Home shows, if it shows one
    let private shownTagFeed (feeds: AccountFeeds) =
        feeds.Shown
        |> Option.bind (fun shown -> feeds.Tagged |> List.tryFind (fst >> (=) shown))
        |> Option.map snd

    /// An account's right click: what its Home shows, the one shown checked, then its tag feeds'
    /// Settings. FuncUI matches the items by position and keeps their handlers: each is patched
    /// when the feed it chooses changes.
    let private feedsMenu (account: AuthorId) (feeds: AccountFeeds) dispatch : IView<ContextMenu> =
        let key = AuthorId.toHex account
        let item (identifier: string option) (title: string) (tip: string) =
            MenuItem.create ([
                MenuItem.header title
                ToolTip.tip tip
                MenuItem.onClick ((fun _ -> dispatch (ChooseFeed (account, identifier))), SubPatchOptions.OnChangeOf (key, identifier))
            ] @ Common.menuChecked (feeds.Shown = identifier)) :> IView
        ContextMenu.create [
            ContextMenu.viewItems [
                item None "Followed" "The notes of the accounts it follows, and its own"
                for identifier, title in feeds.Tagged do
                    item (Some identifier) title $"Its tag feed {title}: the notes tagged with its hashtags, whoever wrote them"
                Separator.create []
                MenuItem.create [
                    MenuItem.header (if feeds.Tagged.IsEmpty then "New tag feed…" else "Tag feeds…")
                    ToolTip.tip "Its Settings > Feeds: the feeds of the notes tagged with hashtags, made and changed there"
                    MenuItem.onClick ((fun _ -> dispatch (EditTagFeeds account)), SubPatchOptions.OnChangeOf key)
                ]
            ]
        ]

    let private accountRow (compact: bool) (account: Account) (feeds: AccountFeeds) (expanded: bool) (feedOpen: bool) (unread: int) (showsPictures: bool) dispatch : IView =
        let shownUnread = if expanded then 0 else unread
        let badge = Common.countBadge shownUnread (if shownUnread = 1 then "1 new notification or message" else $"{shownUnread} new notifications and messages")
        let signing = Account.signing account
        let tip =
            let npub = Shareable.encodeNpub account.PublicKey
            [ account.Name
              $"{npub.[0..12]}..."
              match signing with
              | Signing.Ready -> ()
              | Signing.Locked -> "Locked: its secret key is saved encrypted with a password, not typed yet"
              | Signing.NoKey -> "Read only: this account has no secret key here"
              match shownTagFeed feeds with
              | Some title -> $"A click opens its Home: its tag feed {title}"
              | None -> "A click opens its Home: the notes of the accounts it follows"
              "A right click chooses what it shows: the accounts it follows, or a tag feed" ]
            |> String.concat "\n"
        DockPanel.create [
            DockPanel.margin (Thickness(0.0, 4.0, 0.0, 0.0))
            DockPanel.children [
                // Always there, hidden when compact: the row keeps its controls
                Button.create [
                    Button.dock Dock.Right
                    Button.verticalAlignment VerticalAlignment.Center
                    Button.margin (Thickness(0.0, 0.0, 6.0, 0.0))
                    Button.padding (Thickness(6.0, 2.0))
                    Button.background Brushes.Transparent
                    Button.isVisible (not compact)
                    ToolTip.tip (if expanded then "Hide its pages" else "Show its pages: Articles, Notifications, Messages, Bookmarks, Search and Settings")
                    Button.onClick ((fun _ -> dispatch (ToggleExpanded account.PublicKey)), SubPatchOptions.OnChangeOf (AuthorId.toHex account.PublicKey))
                    Button.content (
                        TextBlock.create (Attrs.caption @ [
                            TextBlock.text (if expanded then "▾" else "▸")
                        ]))
                ]
                // Always there, hidden unless the account is locked
                Button.create [
                    Button.dock Dock.Right
                    Button.verticalAlignment VerticalAlignment.Center
                    Button.padding (Thickness(4.0, 2.0))
                    Button.background Brushes.Transparent
                    Button.isVisible (signing = Signing.Locked && not compact)
                    ToolTip.tip "Locked: type its password to unlock it"
                    Button.onClick (fun _ -> dispatch UnlockClicked)
                    Button.content (
                        TextBlock.create (Attrs.caption @ [
                            TextBlock.text "🔒"
                        ]))
                ]
                Button.create [
                    Button.classes (if feedOpen then ["nav-item"; "selected"] else ["nav-item"])
                    Button.horizontalAlignment HorizontalAlignment.Stretch
                    Button.horizontalContentAlignment (if compact then HorizontalAlignment.Center else HorizontalAlignment.Stretch)
                    Button.padding (Thickness(10.0, 6.0))
                    Button.background (if feedOpen then Colors.selectedBackground else Brushes.Transparent)
                    ToolTip.tip tip
                    Button.onClick ((fun _ -> dispatch (Choose (account.PublicKey, HomePage))), SubPatchOptions.OnChangeOf (AuthorId.toHex account.PublicKey))
                    Button.contextMenu (feedsMenu account.PublicKey feeds dispatch)
                    Button.content (
                        if compact then
                            Panel.create [
                                Panel.children [
                                    accountPicture showsPictures 34.0 account
                                    Border.create [
                                        Border.horizontalAlignment HorizontalAlignment.Right
                                        Border.verticalAlignment VerticalAlignment.Top
                                        Border.margin (Thickness(0.0, -6.0, -10.0, 0.0))
                                        Border.child badge
                                    ]
                                ]
                            ] :> IView
                        else
                            DockPanel.create [
                                DockPanel.children [
                                    Border.create [ Border.dock Dock.Right; Border.child badge ]
                                    StackPanel.create [
                                        StackPanel.orientation Orientation.Horizontal
                                        StackPanel.spacing 10.0
                                        StackPanel.children [
                                            accountPicture showsPictures 34.0 account
                                            StackPanel.create [
                                                StackPanel.orientation Orientation.Vertical
                                                StackPanel.verticalAlignment VerticalAlignment.Center
                                                StackPanel.children [
                                                    TextBlock.create (Attrs.ellipsisText @ [
                                                        TextBlock.text account.Name
                                                        TextBlock.fontSize FontSizes.normal
                                                        TextBlock.fontWeight FontWeight.SemiBold
                                                        TextBlock.foreground (if feedOpen then Colors.selectedText else Colors.normalText)
                                                        TextBlock.maxWidth 110.0
                                                    ])
                                                    TextBlock.create (Attrs.ellipsisText @ [
                                                        TextBlock.text (match signing with Signing.Ready -> (match shownTagFeed feeds with Some title -> $"Home: {title}" | None -> "Home") | Signing.Locked -> "Locked" | Signing.NoKey -> "Read only")
                                                        TextBlock.fontSize FontSizes.small
                                                        TextBlock.foreground Colors.mutedText
                                                        TextBlock.maxWidth 110.0
                                                    ])
                                                ]
                                            ]
                                        ]
                                    ]
                                ]
                            ]
                    )
                ]
            ]
        ]

    /// An account's pages, under its row while it is expanded
    let private accountPages (compact: bool) (account: AuthorId) (isOpen: AppPage -> bool) (unread: int) (unreadMessages: int) dispatch : IView =
        StackPanel.create [
            StackPanel.orientation Orientation.Vertical
            StackPanel.children [
                menuItem compact isOpen account ArticlesPage "📰" "Articles" dispatch
                notificationsItem compact isOpen account unread dispatch
                messagesItem compact isOpen account unreadMessages dispatch
                menuItem compact isOpen account BookmarksPage "🔖" "Bookmarks" dispatch
                menuItem compact isOpen account SearchPage "🔍" "Search" dispatch
                menuItem compact isOpen account SettingsPage "⚙" "Settings" dispatch
            ]
        ]

    /// `showsPictures`: whether profile pictures are shown (the app's settings, Content).
    /// `unreadOf` gives an account's new notifications and unread private messages, `feedsOf`
    /// what its Home can show (its right click's menu).
    /// `trafficShown`: whether the relay traffic panel is open, which the relays' summary toggles.
    /// `isOpen`: whether an account's page has its column in Home: its item is lit, and its row
    /// for its Home. `appSettingsOpen`: whether the app's settings have theirs.
    /// `compact`: the sidebar shows its icons alone, narrower (`Dimensions.compactSidebarWidth`),
    /// their names in their tips, as Home's columns want the room; not while the form to add an
    /// account is open, which needs it.
    let view (model: Model) (stats: ConnectionStats) (showsPictures: bool) (unreadOf: AuthorId -> int * int) (feedsOf: AuthorId -> AccountFeeds) (trafficShown: bool) (isOpen: AuthorId -> AppPage -> bool) (appSettingsOpen: bool) (compact: bool) dispatch =
        let compact = compact && not model.ShowAddAccount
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
                // Stats panel at the bottom: a click opens or closes the relay traffic panel, and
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

                // The app's settings, the same for every account, above it
                Border.create [
                    Border.dock Dock.Bottom
                    Border.borderThickness (Thickness(0.0, 1.0, 0.0, 0.0))
                    Border.borderBrush Colors.borderColor
                    Border.child (
                        menuItemWith compact 0.0 appSettingsOpen ChooseAppSettings (emojiIcon "🛠") "App settings" None dispatch)
                ]

                // The accounts, each with its pages when expanded, then the form to add one
                ScrollViewer.create [
                    ScrollViewer.horizontalScrollBarVisibility Primitives.ScrollBarVisibility.Disabled
                    ScrollViewer.verticalScrollBarVisibility Primitives.ScrollBarVisibility.Auto
                    ScrollViewer.content (
                        StackPanel.create [
                            StackPanel.orientation Orientation.Vertical
                            StackPanel.margin (Thickness(0.0, 6.0, 0.0, 6.0))
                            StackPanel.children [
                                for index, account in List.indexed model.Accounts do
                                    let key = account.PublicKey
                                    let expanded = model.Expanded.Contains (AuthorId.toHex key)
                                    let unread, unreadMessages = unreadOf key
                                    // Each account's controls are its own, however many are expanded
                                    // above it. A line in its color on their left, while there are
                                    // several, as its columns' heads and its cards have it.
                                    Border.create [
                                        Border.borderThickness (Thickness(3.0, 0.0, 0.0, 0.0))
                                        Border.borderBrush (
                                            if model.Accounts.Length > 1 then Colors.accountColorAt index (AuthorId.toBytes key)
                                            else Brushes.Transparent)
                                        Border.child (
                                            StackPanel.create [
                                                StackPanel.orientation Orientation.Vertical
                                                StackPanel.children [
                                                    accountRow compact account (feedsOf key) expanded (isOpen key HomePage) (unread + unreadMessages) showsPictures dispatch
                                                    if expanded then
                                                        accountPages compact key (isOpen key) unread unreadMessages dispatch
                                                ]
                                            ])
                                    ]
                                    |> View.withKey (AuthorId.toHex key)
                                Button.create [
                                    Button.horizontalAlignment HorizontalAlignment.Stretch
                                    Button.horizontalContentAlignment (if compact then HorizontalAlignment.Center else HorizontalAlignment.Left)
                                    Button.margin (Thickness(0.0, 8.0, 0.0, 0.0))
                                    Button.padding (Thickness(15.0, 8.0))
                                    Button.background Brushes.Transparent
                                    ToolTip.tip "Add an account: an nsec, which can publish, or an npub, nprofile, hex public key or NIP-05 address, which can only read; or a new key, made here"
                                    Button.onClick (fun _ -> dispatch ToggleAddAccount)
                                    Button.content (
                                        TextBlock.create [
                                            TextBlock.text (if compact then "+" elif model.ShowAddAccount then "× Add account" else "+ Add account")
                                            TextBlock.fontSize (if compact then FontSizes.large else FontSizes.normal)
                                            TextBlock.foreground Colors.mutedText
                                        ])
                                ]
                                if model.ShowAddAccount then
                                    Border.create [
                                        Border.margin (Thickness(10.0, 4.0, 10.0, 8.0))
                                        Border.child (addAccountForm "nsec, npub, hex or NIP-05" model dispatch)
                                    ]
                            ]
                        ])
                ]
            ]
        ]
