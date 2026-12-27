namespace Nostra.Desktop

open System
open Avalonia
open Avalonia.Controls
open Avalonia.Controls.Primitives
open Avalonia.FuncUI
open Avalonia.FuncUI.DSL
open Avalonia.FuncUI.Types
open Avalonia.Layout
open Avalonia.Media
open Nostra
open Styles

/// The lists an author publishes as events, drawn the same wherever they show: follow lists
/// (NIP-02, kind 3), relay lists (NIP-65, kind 10002) and lists of media servers (BUD-03, kind
/// 10063). Settings changes the account's; a list's own page (ListPage.fs) shows anyone's. A row
/// looks the same in both, with its buttons only where the list can change.
module EventLists =

    // ---- Authors ----

    let nameOf (profile: UserProfile option) =
        profile
        |> Option.bind (fun p -> p.DisplayName |> Option.orElse p.Name)
        |> Option.filter (String.IsNullOrWhiteSpace >> not)

    let shortNpub (author: AuthorId) = (NostrService.formatAuthorId author)[..15] + "…"

    /// What an author is called in a list: their name, or the start of their npub
    let displayName (author: AuthorId) (profile: UserProfile option) =
        nameOf profile |> Option.defaultWith (fun () -> shortNpub author)

    /// Their NIP-05 address, the domain alone for "_@"
    let addressOf (profile: UserProfile option) =
        profile
        |> Option.bind _.Nip05
        |> Option.filter (String.IsNullOrWhiteSpace >> not)
        |> Option.map (fun nip05 -> if nip05.StartsWith "_@" then nip05.Substring 2 else nip05)

    /// A round picture, or the initial of the name on the author's color, with the badge when the
    /// account shown follows them (`followed`: `Feed.follows`)
    let avatar (followed: bool) (size: float) (author: AuthorId) (profile: UserProfile option) : IView =
        let hasPicture = profile |> Option.exists (fun p -> p.PictureData.IsSome || p.Picture.IsSome)
        Border.create [
            Border.width size
            Border.height size
            Border.cornerRadius (CornerRadius (size / 2.0))
            Border.clipToBounds true
            // Under the picture too, which shows it while the picture downloads, or if it fails
            Border.background (Colors.avatarFromBytes (NostrService.authorIdToBytes author))
            Border.child (
                if hasPicture then
                    // The image is made once: a picture that arrives later needs another one
                    let source =
                        profile
                        |> Option.map (fun p -> $"{p.PictureData.IsSome}:{p.Picture}")
                        |> Option.defaultValue ""
                    Feed.profileImage profile size size Stretch.UniformToFill
                    |> View.withKey $"picture:{size}:{source}"
                    :> IView
                else
                    // Attrs.avatarText without its size: of two sizes, a redraw could keep the other
                    TextBlock.create [
                        TextBlock.horizontalAlignment HorizontalAlignment.Center
                        TextBlock.verticalAlignment VerticalAlignment.Center
                        TextBlock.foreground Colors.buttonText
                        TextBlock.fontWeight FontWeight.Bold
                        TextBlock.fontSize (size * 0.42)
                        TextBlock.text (
                            nameOf profile
                            |> Option.map (fun name -> name[0..0].ToUpper())
                            |> Option.defaultValue "?")
                    ])
        ]
        |> Common.withFollowBadge followed size

    // ---- Pieces every list has ----

    /// The kinds of list drawn with these rows: follow lists (NIP-02), relay lists (NIP-65) and
    /// lists of media servers (BUD-03). A page of their own shows them as they read (ListPage.fs).
    let isList (kind: Kind) =
        kind = Kind.Contacts || kind = Kind.RelayList || kind = Kind.BlossomServerList

    /// The card a row of a list is drawn on
    let rowCard (attrs: IAttr<Border> list) (child: IView) : IView<Border> =
        Border.create ([
            Border.padding Spacing.small
            Border.cornerRadius Radius.medium
            Border.background Colors.cardBackground
            Border.child child
        ] @ attrs)

    /// The rows of a short list, one under the other
    let rows (views: IView list) : IView =
        StackPanel.create [
            StackPanel.orientation Orientation.Vertical
            StackPanel.spacing 8.0
            StackPanel.isVisible (not views.IsEmpty)
            StackPanel.children views
        ]

    /// "Info" on a list: the list is an event its author signed, which Event Info shows, with its
    /// ids, the relays it was seen on and its JSON. `key` names what it shows: FuncUI keeps the
    /// handler a button was created with.
    let infoButton (key: string) (enabled: bool) (onClick: unit -> unit) : IView =
        Button.create [
            Button.content "Info"
            Button.isEnabled enabled
            Builder.AttrBuilder<Button>.CreateProperty<bool>(ToolTip.ShowOnDisabledProperty, true, ValueNone)
            ToolTip.tip (
                if enabled then "The list is an event its author signed: show its ids, the relays it was seen on and its JSON."
                else "No version of this list has arrived yet.")
            Button.onClick ((fun _ -> onClick ()), SubPatchOptions.OnChangeOf key)
        ]

    /// The title of one of the account's lists in Settings, with its buttons on its right: Info,
    /// and Broadcast where it has one.
    let settingsHeader (title: string) (actions: IView list) : IView =
        DockPanel.create [
            DockPanel.children [
                StackPanel.create [
                    StackPanel.dock Dock.Right
                    StackPanel.orientation Orientation.Horizontal
                    StackPanel.spacing 6.0
                    StackPanel.children actions
                ]
                TextBlock.create (Attrs.subheading @ [
                    TextBlock.verticalAlignment VerticalAlignment.Center
                    TextBlock.text title
                ])
            ]
        ]

    /// ✕ at the end of a row: takes it out of the list. `key` names the row, as the rows are
    /// matched by position.
    let private removeButton (key: string) (tip: string) (onClick: unit -> unit) : IView =
        Button.create [
            Button.content "✕"
            Button.padding (Thickness(8.0, 4.0))
            Button.margin (Thickness(5.0, 0.0, 0.0, 0.0))
            Button.verticalAlignment VerticalAlignment.Center
            ToolTip.tip tip
            Button.onClick ((fun _ -> onClick ()), SubPatchOptions.OnChangeOf key)
        ]

    // A small box of text, the size of the buttons of a row, in the color of a chosen one
    let tag (text: string) (tip: string) (lit: bool) : IView =
        Border.create [
            Border.verticalAlignment VerticalAlignment.Center
            Border.padding (Thickness(10.0, 5.0))
            Border.margin (Thickness(5.0, 0.0, 0.0, 0.0))
            Border.cornerRadius Radius.small
            Border.background (if lit then Colors.primaryButton else Colors.cardBackgroundAlt)
            ToolTip.tip tip
            Border.child (
                TextBlock.create [
                    TextBlock.text text
                    TextBlock.foreground (if lit then Colors.buttonText else Colors.muted)
                ])
        ]

    // ---- Follow lists ----

    /// The room a follow row leaves on its right for the scroll bar of its list. A list draws its
    /// scroll area that much past its other controls, so that its rows end where they do.
    let rowRoom = 16.0

    /// A row of a follow list: everything it draws, as a VirtualList row must hold
    type FollowRow = {
        Key: string
        Follow: FollowList.Follow
        Profile: UserProfile option
        /// It is the account's own list, and it can change: the row has Unfollow
        CanUnfollow: bool
        /// The account shown follows them too, on someone else's list: the row says so
        FollowedByYou: bool
        /// The account shown follows them, on any list: their picture has the badge
        Followed: bool
    }

    let private sameFollowRow (a: FollowRow) (b: FollowRow) =
        a.Key = b.Key
        && a.Follow.Relay = b.Follow.Relay
        && a.Follow.Petname = b.Follow.Petname
        && a.CanUnfollow = b.CanUnfollow
        && a.FollowedByYou = b.FollowedByYou
        && a.Followed = b.Followed
        && Feed.sameOption Feed.sameProfile a.Profile b.Profile

    /// Whether the filter typed finds an author: in their names, address, petname or key
    let private matches (filter: string) (follow: FollowList.Follow) (profile: UserProfile option) =
        let filter = filter.Trim()
        filter = ""
        || [ yield! profile |> Option.bind _.DisplayName |> Option.toList
             yield! profile |> Option.bind _.Name |> Option.toList
             yield! profile |> Option.bind _.Nip05 |> Option.toList
             yield! follow.Petname |> Option.toList
             NostrService.formatAuthorId follow.Author
             AuthorId.toHex follow.Author ]
           |> List.exists (fun text -> text.Contains(filter, StringComparison.OrdinalIgnoreCase))

    /// at its end. `profileOf` gives the profile an author is drawn with. `followedByYou`: the row
    /// says "You follow" (on someone else's list); `followed`: the picture has the badge (`Feed.follows`).
    /// at its end. `profileOf` gives the profile an author is drawn with.
    let followRows (follows: FollowList.Follow list) (profileOf: AuthorId -> UserProfile option) (filter: string) (canUnfollow: bool) (followedByYou: AuthorId -> bool) (followed: AuthorId -> bool) =
        follows
        |> List.rev
        |> List.map (fun follow -> follow, profileOf follow.Author)
        |> List.filter (fun (follow, profile) -> matches filter follow profile)
        |> List.map (fun (follow, profile) ->
            { Key = AuthorId.toHex follow.Author
              Follow = follow
              Profile = profile
              CanUnfollow = canUnfollow
              FollowedByYou = followedByYou follow.Author
              Followed = followed follow.Author })

    // A followed author: their picture, name (and petname) and address, which open their page,
    // and Unfollow on the account's own list
    let private followRowView (onOpen: AuthorId -> unit) (onUnfollow: AuthorId -> unit) (row: FollowRow) : IView<Border> =
        let author = row.Follow.Author
        let name = displayName author row.Profile
        let petname = row.Follow.Petname |> Option.filter (fun petname -> petname <> name)
        rowCard [
            // Room for the scroll bar on the right
            Border.margin (Thickness(0.0, 0.0, rowRoom, 8.0))
        ] (
            DockPanel.create [
                DockPanel.children [
                    if row.CanUnfollow then
                        Button.create [
                            Button.dock Dock.Right
                            Button.content "Unfollow"
                            Button.padding (Thickness(10.0, 4.0))
                            Button.margin (Thickness(10.0, 0.0, 0.0, 0.0))
                            Button.verticalAlignment VerticalAlignment.Center
                            ToolTip.tip "Take them out of your follow list: your feed no longer asks for their notes."
                            Button.onClick (fun _ -> onUnfollow author)
                        ]
                    elif row.FollowedByYou then
                        Border.create [
                            Border.dock Dock.Right
                            Border.margin (Thickness(10.0, 0.0, 0.0, 0.0))
                            Border.child (tag "You follow" "You follow them too" false)
                        ]
                    Border.create (Common.opensOnClick row.Key (fun () -> onOpen author) @ [
                        // Clicks between the texts open the page too
                        Border.background Brushes.Transparent
                        ToolTip.tip (
                            match row.Follow.Relay with
                            | Some relay -> $"Open their page. The list says they can be found on {relay}."
                            | None -> "Open their page")
                        Border.child (
                            DockPanel.create [
                                DockPanel.children [
                                    Border.create [
                                        Border.dock Dock.Left
                                        Border.verticalAlignment VerticalAlignment.Center
                                        Border.margin (Thickness(0.0, 0.0, 10.0, 0.0))
                                        Border.child (avatar row.Followed 40.0 author row.Profile)
                                    ]
                                    StackPanel.create [
                                        StackPanel.verticalAlignment VerticalAlignment.Center
                                        StackPanel.children [
                                            TextBlock.create (Attrs.ellipsisText @ [
                                                TextBlock.fontWeight FontWeight.SemiBold
                                                TextBlock.text (
                                                    match petname with
                                                    | Some petname -> $"{name} ({petname})"
                                                    | None -> name)
                                            ])
                                            TextBlock.create (Attrs.caption @ Attrs.ellipsisText @ [
                                                TextBlock.text (addressOf row.Profile |> Option.defaultWith (fun () -> NostrService.formatAuthorId author))
                                            ])
                                        ]
                                    ]
                                ]
                            ])
                    ])
                ]
            ])

    /// The rows of a follow list, which makes controls only for those on screen: a list can name
    /// thousands. Wrap it in a ScrollViewer. The handlers are kept from the first render, as
    /// VirtualList keeps its item view.
    let followRowsView (onOpen: AuthorId -> unit) (onUnfollow: AuthorId -> unit) (rows: FollowRow list) =
        VirtualList.create _.Key sameFollowRow (followRowView onOpen onUnfollow) rows

    /// The box that filters a follow list
    let followFilter (text: string) (visible: bool) (onChange: string -> unit) : IView =
        TextBox.create [
            TextBox.placeHolderText "Filter by name, address or key"
            TextBox.text text
            TextBox.isVisible visible
            TextBox.onTextChanged onChange
        ]

    // ---- Relay lists ----

    let private reads = function ReadWrite | ReadOnly -> true | WriteOnly -> false
    let private writes = function ReadWrite | WriteOnly -> true | ReadOnly -> false

    let usageText = function
        | ReadWrite -> "Read and write"
        | ReadOnly -> "Read"
        | WriteOnly -> "Write"

    /// The relays of a list that its author writes to: where their notes and lists are
    let writeRelays (relays: RelayList.Relay list) =
        relays |> List.filter (_.Usage >> writes) |> List.map _.Url

    let private readTip = "Read: where others send what mentions its author, and where they look for it."
    let private writeTip = "Write: where its author publishes, and where others look for what they post."

    // Read or Write, lit when the relay is used so. A click turns the use on or off, but not the
    // only one: a relay is used to read, to write or both. The rows are matched by position and a
    // handler is kept from the first render unless told: `key` names the relay and its use.
    let private usageButton (key: string) (label: string) (on: bool) (onlyUse: bool) (tip: string) (toggle: unit -> unit) : IView =
        Button.create [
            Button.content label
            Button.padding (Thickness(10.0, 4.0))
            Button.margin (Thickness(5.0, 0.0, 0.0, 0.0))
            Button.verticalAlignment VerticalAlignment.Center
            Button.background (if on then Colors.primaryButton else Colors.cardBackgroundAlt)
            Button.foreground (if on then Colors.buttonText else Colors.muted)
            ToolTip.tip (if onlyUse then $"{tip} Its only use: to stop using it, remove it." else tip)
            Button.onClick ((fun _ -> if not onlyUse then toggle ()), SubPatchOptions.OnChangeOf key)
            // The theme gives a hovered or pressed button its own background: a lit one keeps its
            // color, so that it still says the relay is used so. Set once, as the button is made.
            Button.init (fun button ->
                if on then
                    button.Resources["ButtonBackgroundPointerOver"] <- Colors.primaryButton
                    button.Resources["ButtonBackgroundPressed"] <- Colors.primaryButton
                    button.Resources["ButtonForegroundPointerOver"] <- Colors.buttonText
                    button.Resources["ButtonForegroundPressed"] <- Colors.buttonText)
        ]
        // A new button when it is turned on or off, for the colors above
        |> View.withKey $"{label}:{on}"
        :> IView

    /// How a relay is used, as Read and Write, lit or not: buttons where `change` can change it,
    /// boxes of the same look where the list cannot change
    let private usageControls (url: string) (usage: RelayUsage) (change: (RelayUsage -> unit) option) : IView list =
        match change with
        | Some change ->
            let key = $"{url} {usage}"
            [ usageButton key "Read" (reads usage) (usage = ReadOnly) readTip
                  (fun () -> change (if reads usage then WriteOnly else ReadWrite))
              usageButton key "Write" (writes usage) (usage = WriteOnly) writeTip
                  (fun () -> change (if writes usage then ReadOnly else ReadWrite)) ]
        | None ->
            [ tag "Read" readTip (reads usage)
              tag "Write" writeTip (writes usage) ]

    /// How the app gets on with a relay, as a dot
    let statusDot (status: RelayStatus) : IView =
        TextBlock.create (Attrs.relayStatusDot status @ [
            TextBlock.verticalAlignment VerticalAlignment.Center
            TextBlock.margin (Thickness(0.0, 0.0, 8.0, 0.0))
            ToolTip.tip (
                match status with
                | RelayConnected -> "Connected"
                | RelayConnecting -> "Connecting"
                | RelayDisconnected -> "Not connected"
                | RelayError error -> error)
            TextBlock.text (
                match status with
                | RelayConnected -> "●"
                | RelayConnecting -> "◐"
                | RelayDisconnected -> "○"
                | RelayError _ -> "✕")
        ])

    /// A relay of a relay list: how the app gets on with it, where it keeps it connected
    /// (`status`), its icon, name and address, which open its page, then how it is used. Where the
    /// list can change, `change` sets its use and `remove` takes it out, with ✕.
    let relayRow (relay: RelayList.Relay) (document: RelayDocument option) (status: RelayStatus option) (openPage: unit -> unit) (change: (RelayUsage -> unit) option) (remove: (unit -> unit) option) : IView =
        let controls = [
            yield! usageControls relay.Url relay.Usage change
            match remove with
            | Some remove -> removeButton relay.Url "Take it out of the relay list" remove
            | None -> ()
        ]
        rowCard [] (
            DockPanel.create [
                DockPanel.children [
                    match status with
                    | Some status -> Border.create [ Border.dock Dock.Left; Border.child (statusDot status) ]
                    | None -> ()
                    Common.relayRow relay.Url document openPage controls
                ]
            ])

    /// A relay of a list of "relay" tags (NIP-51), as the relays someone receives private messages
    /// on (NIP-17, kind 10050) or searches on (kind 10007): they have no use to show, as all are for that
    let listedRelayRow (url: string) (document: RelayDocument option) (status: RelayStatus option) (openPage: unit -> unit) (remove: (unit -> unit) option) : IView =
        let controls = [
            match remove with
            | Some remove -> removeButton url "Take it out of the list" remove
            | None -> ()
        ]
        rowCard [] (
            DockPanel.create [
                DockPanel.children [
                    match status with
                    | Some status -> Border.create [ Border.dock Dock.Left; Border.child (statusDot status) ]
                    | None -> ()
                    Common.relayRow url document openPage controls
                ]
            ])

    // ---- Media servers ----

    /// How a server is named in a list: its host, and its path if it has one
    let serverName (server: Uri) =
        Common.relayHost (string server)

    // The site's icon: its favicon, or its first letter on a color of its own
    let private serverIcon (server: Uri) =
        let favicon = server.GetLeftPart UriPartial.Authority + "/favicon.ico"
        Common.siteIcon server.Host (serverName server) (Some favicon) 28.0

    /// A server of a list of media servers, drawn as a relay of a relay list: its icon, name and
    /// address, and Default on the first, which uploads go to first. Where the list can change,
    /// the others have "Make default" (`makeDefault`), and each has ✕ (`remove`).
    let serverRow (server: Uri) (isDefault: bool) (makeDefault: (unit -> unit) option) (remove: (unit -> unit) option) : IView =
        rowCard [] (
            DockPanel.create [
                DockPanel.children [
                    match remove with
                    | Some remove ->
                        Border.create [ Border.dock Dock.Right; Border.child (removeButton (string server) "Take it out of the list" remove) ]
                    | None -> ()
                    if isDefault then
                        Border.create [ Border.dock Dock.Right; Border.child (tag "Default" "Uploads go to this server first" true) ]
                    else
                        match makeDefault with
                        | Some makeDefault ->
                            Button.create [
                                Button.dock Dock.Right
                                Button.content "Make default"
                                Button.padding (Thickness(10.0, 4.0))
                                Button.verticalAlignment VerticalAlignment.Center
                                ToolTip.tip "Put it first: uploads go to it before the others"
                                // The rows are matched by position: a handler is kept from the first render unless told
                                Button.onClick ((fun _ -> makeDefault ()), SubPatchOptions.OnChangeOf (string server))
                            ]
                        | None -> ()
                    Border.create [
                        Border.dock Dock.Left
                        Border.verticalAlignment VerticalAlignment.Center
                        Border.margin (Thickness(0.0, 0.0, 10.0, 0.0))
                        Border.child (serverIcon server)
                    ]
                    StackPanel.create [
                        StackPanel.verticalAlignment VerticalAlignment.Center
                        StackPanel.children [
                            TextBlock.create (Attrs.ellipsisText @ [
                                TextBlock.fontWeight FontWeight.SemiBold
                                TextBlock.text (serverName server)
                            ])
                            TextBlock.create (Attrs.caption @ Attrs.ellipsisText @ [ TextBlock.text (Blossom.serverText server) ])
                        ]
                    ]
                ]
            ])
