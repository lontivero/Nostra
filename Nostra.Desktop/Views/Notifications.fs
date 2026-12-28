namespace Nostra.Desktop

open System
open Avalonia
open Avalonia.Controls
open Avalonia.Controls.Primitives
open Avalonia.Controls.Shapes
open Avalonia.FuncUI
open Avalonia.FuncUI.DSL
open Avalonia.FuncUI.Types
open Avalonia.Interactivity
open Avalonia.Layout
open Avalonia.Media
open Nostra
open Nostra.Desktop.Store
open Styles

/// What others did that concerns the account shown (see `Notification`): replies, comments,
/// quotes and mentions of it, reactions to its notes, zaps, and NIP-04 direct messages, which the app
/// cannot read yet. Those that came after it last looked at the page are new: the sidebar's bell
/// counts them.
module Notifications =

    /// How many are kept, the newest
    let limit = 300

    type Model = {
        /// Newest first, each once
        Items: Notification list
        /// When the account last looked at them. None: never, here.
        Seen: NotificationsSeen option
        /// When it had looked before the page was opened this time: the page marks the
        /// notifications new since then
        SeenBefore: NotificationsSeen option
        /// The notes the notifications are about that were asked for, by id (hex)
        NotesAsked: Set<string>
    }

    type Msg =
        /// Notifications of the account, from the relays or from Ndk's store
        | Received of Notification list
        /// The page was opened at this time: what it shows is seen
        | Opened of DateTime
        /// The page was left at this time: what came while it was open was seen too
        | Left of DateTime
        /// A click on a notification: the note it is about
        | OpenNote of EventId
        /// A click on who did it
        | OpenAuthor of AuthorId

    type ExternalMsg =
        | NoOp
        /// The notes these notifications are about are wanted, to show them
        | NotesWanted of EventId list
        /// The account looked at its notifications: App saves it
        | SeenChanged of NotificationsSeen
        | ShowNote of EventId
        | ShowAuthor of AuthorId

    /// The notifications of an account that last looked at them as `seen` says
    let init (seen: NotificationsSeen option) =
        { Items = []; Seen = seen; SeenBefore = seen; NotesAsked = Set.empty }

    /// How long before the account looked a notification can be dated and still come after:
    /// relays deliver late
    let private margin (_: Notification) = TimeSpan.FromHours 1.0

    /// Whether a notification is new since the account looked as `seen` says: it is dated after,
    /// or close enough before to have come after, and was not among those it saw then
    let isNewSince (seen: NotificationsSeen option) (notification: Notification) =
        match seen with
        | None -> true
        | Some seen ->
            notification.CreatedAt > seen.At - margin notification
            && not (seen.Ids.Contains (EventId.toHex notification.Id))

    /// The notifications the account's mute list does not hide (`Mutes.hidesNotification`)
    let shown (mutes: Mutes) (model: Model) =
        if mutes = Mutes.none then model.Items
        else model.Items |> List.filter (Mutes.hidesNotification mutes >> not)

    /// How many notifications are new since the account last looked, of those the mute list does
    /// not hide
    let unread (mutes: Mutes) (model: Model) =
        shown mutes model |> List.filter (isNewSince model.Seen) |> List.length

    // What the account sees, looking at these at `now`: the time, and the ones dated close
    // enough to it to count as new otherwise
    let private seenAt (now: DateTime) (items: Notification list) : NotificationsSeen =
        { At = now
          Ids =
            items
            |> List.filter (fun notification -> notification.CreatedAt > now - margin notification)
            |> List.map (fun notification -> EventId.toHex notification.Id)
            |> Set.ofList }

    let update (msg: Msg) (model: Model) : Model * ExternalMsg =
        match msg with
        | Received notifications ->
            let known = model.Items |> List.map (fun notification -> EventId.toHex notification.Id) |> Set.ofList
            let added =
                notifications
                |> List.distinctBy (fun notification -> EventId.toHex notification.Id)
                |> List.filter (fun notification -> not (known.Contains (EventId.toHex notification.Id)))
            if added.IsEmpty then model, NoOp
            else
                let wanted =
                    added
                    |> List.choose _.About
                    |> List.distinctBy EventId.toHex
                    |> List.filter (fun eventId -> not (model.NotesAsked.Contains (EventId.toHex eventId)))
                { model with
                    Items = added @ model.Items |> List.sortByDescending _.CreatedAt |> List.truncate limit
                    NotesAsked = wanted |> List.fold (fun asked eventId -> Set.add (EventId.toHex eventId) asked) model.NotesAsked },
                if wanted.IsEmpty then NoOp else NotesWanted wanted
        | Opened now ->
            let seen = seenAt now model.Items
            { model with Seen = Some seen; SeenBefore = model.Seen }, SeenChanged seen
        | Left now ->
            let seen = seenAt now model.Items
            { model with Seen = Some seen }, SeenChanged seen
        | OpenNote eventId -> model, ShowNote eventId
        | OpenAuthor author -> model, ShowAuthor author

    // ---- View ----

    /// A notification as the page draws it, with what it shows
    type private Card = {
        Key: string
        Notification: Notification
        /// New since the page was opened before
        IsNew: bool
        /// Who did it, and whether the account follows them: their picture has the badge
        From: UserProfile option
        FromFollowed: bool
        /// The card of the note that replies, comments, quotes or mentions
        Note: Feed.FeedRow option
        /// The note it is about, once loaded, and its author's profile
        About: FeedEvent option
        AboutAuthor: UserProfile option
        /// Whether the note it is about is the account's
        AboutIsYours: bool
        /// Whether note pictures are displayed, and cached: a reaction's custom emoji is drawn as one
        Pictures: PictureChoice
        /// What its menu opens its event with ("Open with")
        Applications: ExternalApp list
    }

    let private sameCard (a: Card) (b: Card) =
        a.Key = b.Key
        && (obj.ReferenceEquals(a.Notification, b.Notification) || a.Notification = b.Notification)
        && a.IsNew = b.IsNew
        && Feed.sameOption Feed.sameProfile a.From b.From
        && a.FromFollowed = b.FromFollowed
        && Feed.sameOption Feed.sameRow a.Note b.Note
        && Feed.sameOption Feed.sameEvent a.About b.About
        && Feed.sameOption Feed.sameProfile a.AboutAuthor b.AboutAuthor
        && a.AboutIsYours = b.AboutIsYours
        && a.Pictures = b.Pictures
        && a.Applications = b.Applications

    let private cards (store: DomainStore) (feed: Feed.Model) (account: AuthorId option) (model: Model) =
        let profileOf = Feed.profileOf store feed
        // The cached copy has the author's name and every relay it came from
        let cached (note: FeedEvent) = feed.EventCache |> Map.tryFind (EventId.toBytes note.Id) |> Option.defaultValue note
        shown feed.Mutes model
        |> List.map (fun notification ->
            let about = notification.About |> Option.bind (fun eventId -> feed.EventCache |> Map.tryFind (EventId.toBytes eventId))
            { Key = EventId.toHex notification.Id
              Notification = notification
              IsNew = isNewSince model.SeenBefore notification
              From = notification.From |> Option.bind profileOf
              FromFollowed = notification.From |> Option.exists (Feed.follows feed)
              Note = Notification.note notification |> Option.map (cached >> Feed.feedRow store feed)
              About = about
              AboutAuthor = about |> Option.bind (fun note -> profileOf note.Author)
              AboutIsYours =
                match about, account with
                | Some note, Some account -> AuthorId.equals note.Author account
                | _ -> false
              Pictures = feed.Pictures.NotePictures
              Applications = feed.Applications })

    let private nameOf (author: AuthorId option) (profile: UserProfile option) =
        match author with
        | None -> "Someone"
        | Some author ->
            profile
            |> Option.bind (fun profile -> profile.DisplayName |> Option.orElse profile.Name)
            |> Option.filter (String.IsNullOrWhiteSpace >> not)
            |> Option.defaultWith (fun () -> (NostrService.formatAuthorId author)[..15] + "...")

    /// A picture, which opens its author's page when clicked, with the badge when the account follows
    /// them (`followed`)
    let private avatar dispatch (followed: bool) (size: float) (author: AuthorId option) (profile: UserProfile option) =
        let hasPicture = profile |> Option.exists (fun p -> p.PictureData.IsSome || p.Picture.IsSome)
        let opensPage =
            match author with
            | Some author -> Common.opensOnClick (AuthorId.toHex author) (fun () -> dispatch (OpenAuthor author))
            | None -> []
        Border.create (opensPage @ [
            Border.width size
            Border.height size
            Border.cornerRadius (CornerRadius (size / 2.0))
            Border.clipToBounds true
            Border.verticalAlignment VerticalAlignment.Center
            Border.background (
                match author with
                | _ when hasPicture -> Brushes.Transparent :> IBrush
                | Some author -> Colors.avatarFromBytes (NostrService.authorIdToBytes author)
                | None -> Colors.borderColor)
            Border.child (
                if hasPicture then
                    Feed.profileImage profile size size Stretch.UniformToFill :> IView
                else
                    TextBlock.create [
                        TextBlock.horizontalAlignment HorizontalAlignment.Center
                        TextBlock.verticalAlignment VerticalAlignment.Center
                        TextBlock.foreground Colors.buttonText
                        TextBlock.fontSize (size * 0.45)
                        TextBlock.fontWeight FontWeight.Bold
                        // The name's initial; "?" until the profile is known, or for no one known
                        TextBlock.text (
                            profile
                            |> Option.bind (fun p -> p.DisplayName |> Option.orElse p.Name)
                            |> Option.filter (String.IsNullOrWhiteSpace >> not)
                            |> Option.map (fun name -> name.Trim().Substring(0, 1).ToUpper())
                            |> Option.defaultValue "?")
                    ]
            )
        ])
        |> Common.withFollowBadge followed size

    // Icons of the notifications, drawn with round strokes in a box of 16 by 16
    // A lightning bolt, drawn filled
    let private zapIcon = lazy (Geometry.Parse "M 9.5,1.5 L 3.5,9 H 7.5 L 6.5,14.5 L 12.5,7 H 8.5 Z")
    // An envelope and its flap
    let private messageIcon = lazy (Geometry.Parse "M 2,4 H 14 V 12.5 H 2 Z M 2.5,4.5 L 8,9 L 13.5,4.5")

    let private replyColor = Colors.link
    let private quoteColor = SolidColorBrush(Color.FromRgb(87uy, 187uy, 138uy)) :> IBrush
    let private mentionColor = SolidColorBrush(Color.FromRgb(124uy, 135uy, 245uy)) :> IBrush
    let private messageColor = SolidColorBrush(Color.FromRgb(180uy, 142uy, 250uy)) :> IBrush

    /// What a notification is, at its left: an icon, or a reaction's emoji, or the picture of its
    /// custom emoji (NIP-30), drawn as note pictures are (`pictures`)
    let private actionIcon (pictures: PictureChoice) (action: NotificationAction) : IView =
        let glyph (text: string) (brush: IBrush) (tip: string) =
            TextBlock.create [
                TextBlock.text text
                TextBlock.fontSize FontSizes.large
                TextBlock.fontWeight FontWeight.Bold
                TextBlock.foreground brush
                TextBlock.textTrimming TextTrimming.CharacterEllipsis
                TextBlock.horizontalAlignment HorizontalAlignment.Center
                ToolTip.tip tip
            ]
            :> IView
        match action with
        | Replied _ | Commented _ -> Feed.icon Feed.replyIcon replyColor 18.0 false :> IView
        | Quoted _ -> Feed.icon Feed.quoteIcon quoteColor 18.0 true
        | Mentioned _ -> glyph "@" mentionColor "A mention"
        | Reacted (emoji, Some picture) when pictures <> DoNotDisplay ->
            Border.create [
                Border.horizontalAlignment HorizontalAlignment.Center
                ToolTip.tip $"A reaction: {emoji}"
                Border.child (Common.customEmoji pictures 22.0 0.0 (emoji.Trim ':') picture)
            ]
        | Reacted (emoji, _) -> glyph emoji Colors.normalText $"A reaction: {emoji}"
        | Reposted -> Feed.icon Feed.repostIcon Feed.repostColor 18.0 false
        | Zapped _ -> Feed.icon zapIcon Colors.proofOfWork 18.0 true
        | DirectMessage -> Feed.icon messageIcon messageColor 18.0 false

    /// What the notification says it is, after the name of who did it in a short card
    let private actionText (card: Card) =
        let about (yours: string) (inThread: string) (unknown: string) =
            match card.About with
            | Some _ when card.AboutIsYours -> yours
            | Some _ -> inThread
            | None -> unknown
        // What it is about: a note, or an article or a comment (NIP-23, NIP-22)
        let what =
            match card.About with
            | Some about when about.Kind = Kind.Article -> "article"
            | Some about when about.Kind = Kind.Comment -> "comment"
            | _ -> "note"
        match card.Notification.Action with
        | Replied _ -> about $"Replied to your {what}" "Replied in a thread you are in" "Replied to you"
        | Commented _ -> about $"Commented on your {what}" "Commented in a thread you are in" "Commented"
        | Quoted _ -> "Quoted your note"
        | Mentioned _ -> "Mentioned you"
        | Reacted _ -> $"reacted to your {what}"
        | Reposted -> $"reposted your {what}"
        | Zapped _ when card.Notification.About.IsSome -> $"zapped your {what}"
        | Zapped _ -> "zapped you"
        | DirectMessage -> "sent you a direct message"

    // A dot after a notification that is new since the page was opened before
    let private newDot (isNew: bool) : IView list =
        if isNew then
            [ Ellipse.create [
                  Ellipse.dock Dock.Right
                  Ellipse.width 8.0
                  Ellipse.height 8.0
                  Ellipse.margin (Thickness(8.0, 0.0, 2.0, 0.0))
                  Ellipse.verticalAlignment VerticalAlignment.Center
                  Ellipse.fill Colors.notification
                  ToolTip.tip "New"
              ] ]
        else []

    let private ageOf (notification: Notification) : IView =
        TextBlock.create (Attrs.tinyText @ [
            TextBlock.margin (Thickness(8.0, 0.0, 0.0, 0.0))
            TextBlock.verticalAlignment VerticalAlignment.Center
            Common.ageText notification.CreatedAt
            ToolTip.tip (Common.fullDate notification.CreatedAt)
        ])

    /// A reply, comment, quote or mention: what it is, over the note's card, which has its author
    let private noteNotification feedDispatch (card: Card) (row: Feed.FeedRow) : IView =
        StackPanel.create [
            StackPanel.spacing 2.0
            StackPanel.children [
                DockPanel.create [
                    DockPanel.margin (Thickness(2.0, 0.0, 0.0, 0.0))
                    DockPanel.children [
                        yield! newDot card.IsNew
                        Border.create [
                            Border.dock Dock.Left
                            Border.width 24.0
                            Border.child (actionIcon card.Pictures card.Notification.Action)
                        ]
                        TextBlock.create [
                            TextBlock.margin (Thickness(8.0, 0.0, 0.0, 0.0))
                            TextBlock.verticalAlignment VerticalAlignment.Center
                            TextBlock.fontWeight FontWeight.SemiBold
                            TextBlock.foreground Colors.normalText
                            TextBlock.textTrimming TextTrimming.CharacterEllipsis
                            TextBlock.text (actionText card)
                        ]
                    ]
                ]
                Feed.noteCard feedDispatch row 0 row.Author None row.Event
            ]
        ]

    // Opens what a short card is about on a left click that nothing in it took. FuncUI's handler
    // also runs on the tunnel phase, before the picture in it would see the press.
    let private opensOnClick (key: string) (action: (unit -> unit) option) : IAttr<Border> list =
        match action with
        | None -> []
        | Some action ->
            [ Border.cursor (new Avalonia.Input.Cursor(Avalonia.Input.StandardCursorType.Hand))
              Border.onPointerPressed (
                  (fun e ->
                      match e.Source with
                      | :? Visual as source when e.Route = RoutingStrategies.Bubble && not e.Handled && e.GetCurrentPoint(source).Properties.IsLeftButtonPressed ->
                          e.Handled <- true
                          action ()
                      | _ -> ()),
                  SubPatchOptions.OnChangeOf key) ]

    /// A reaction, a zap or a direct message: who, what, and the note it is about. A click opens
    /// that note's thread, once it is loaded.
    let private shortNotification dispatch (card: Card) : IView =
        let notification = card.Notification
        let opens =
            card.About |> Option.map (fun note -> fun () -> dispatch (OpenNote note.Id))
        let body =
            match notification.Action with
            | Zapped (_, comment) when not (String.IsNullOrWhiteSpace comment) -> Some comment
            | DirectMessage -> Some "An old kind of direct message (NIP-04), which Nostra does not read. Private messages (NIP-17) are under Messages."
            | _ -> None
        Border.create (opensOnClick $"{card.Key}-{card.About.IsSome}" opens @ [
            Border.background Brushes.Transparent
            Border.child (
                DockPanel.create [
                    DockPanel.children [
                        Border.create [
                            Border.dock Dock.Left
                            Border.width 24.0
                            Border.margin (Thickness(2.0, 4.0, 8.0, 0.0))
                            Border.verticalAlignment VerticalAlignment.Top
                            Border.child (actionIcon card.Pictures notification.Action)
                        ]
                        StackPanel.create [
                            StackPanel.spacing 6.0
                            StackPanel.children [
                                DockPanel.create [
                                    DockPanel.children [
                                        yield! newDot card.IsNew
                                        Border.create [
                                            Border.dock Dock.Left
                                            Border.margin (Thickness(0.0, 0.0, 8.0, 0.0))
                                            Border.child (avatar dispatch card.FromFollowed 28.0 notification.From card.From)
                                        ]
                                        StackPanel.create [
                                            StackPanel.orientation Orientation.Horizontal
                                            StackPanel.verticalAlignment VerticalAlignment.Center
                                            StackPanel.children [
                                                TextBlock.create [
                                                    TextBlock.fontWeight FontWeight.SemiBold
                                                    TextBlock.textTrimming TextTrimming.CharacterEllipsis
                                                    TextBlock.maxWidth 260.0
                                                    TextBlock.text (nameOf notification.From card.From)
                                                ]
                                                TextBlock.create [
                                                    TextBlock.margin (Thickness(5.0, 0.0, 0.0, 0.0))
                                                    TextBlock.foreground Colors.normalText
                                                    TextBlock.text (actionText card)
                                                ]
                                                match notification.Action with
                                                | Zapped (sats, _) ->
                                                    TextBlock.create [
                                                        TextBlock.margin (Thickness(6.0, 0.0, 0.0, 0.0))
                                                        TextBlock.fontWeight FontWeight.Bold
                                                        TextBlock.foreground Colors.proofOfWork
                                                        TextBlock.text $"""{sats.ToString("N0")} sats"""
                                                    ]
                                                | _ -> ()
                                                ageOf notification
                                            ]
                                        ]
                                    ]
                                ]
                                match body with
                                | Some text ->
                                    TextBlock.create (Attrs.wrappedText @ [
                                        TextBlock.foreground (match notification.Action with Zapped _ -> Colors.normalText | _ -> Colors.muted)
                                        TextBlock.fontSize (match notification.Action with Zapped _ -> FontSizes.normal | _ -> FontSizes.small)
                                        TextBlock.text text
                                    ])
                                | None -> ()
                                match notification.About with
                                | Some eventId -> Feed.shortQuoteCard (fun _ -> card.AboutAuthor) card.About (Content.EventPart (eventId, [], None)) 2
                                | None -> ()
                            ]
                        ]
                    ]
                ])
        ])

    /// The code the notification's event is known by, for "Open with" (`NostrService.codeFor`)
    let private codeOf (card: Card) =
        let notification = card.Notification
        match card.Note, notification.Action with
        | Some row, _ -> NostrService.codeOf row.Event
        | None, Reacted _ -> NostrService.codeFor notification.Id Kind.Reaction notification.From (fun () -> "") []
        | None, Reposted -> NostrService.codeFor notification.Id Kind.Repost notification.From (fun () -> "") []
        // A zap receipt is signed by the recipient's wallet service, not by who paid
        | None, Zapped _ -> NostrService.codeFor notification.Id Kind.ZapReceipt None (fun () -> "") []
        | None, DirectMessage -> NostrService.codeFor notification.Id Kind.Encrypted notification.From (fun () -> "") []
        | None, _ -> NostrService.codeFor notification.Id Kind.Text notification.From (fun () -> "") []

    // The list keeps the view of its first render, and draws its rows as one kind of control
    let private rowView feedDispatch dispatch (card: Card) =
        Border.create [
            Border.margin (Thickness(0.0, 3.0))
            Border.padding (Thickness(8.0, 8.0))
            Border.cornerRadius Radius.large
            Border.background (if card.IsNew then Colors.newNotificationBackground else Colors.feedEventBackground)
            // The note card inside has its own menu, with "Open with" too
            Border.contextMenu (Feed.openWithMenu card.Applications (codeOf card))
            Border.child (
                match card.Note with
                | Some row -> noteNotification feedDispatch card row
                | None -> shortNotification dispatch card)
        ]

    let private emptyView (text: string) (caption: string) : IView =
        StackPanel.create [
            StackPanel.verticalAlignment VerticalAlignment.Center
            StackPanel.horizontalAlignment HorizontalAlignment.Center
            StackPanel.maxWidth 420.0
            StackPanel.spacing 6.0
            StackPanel.children [
                TextBlock.create [
                    TextBlock.text text
                    TextBlock.fontSize FontSizes.medium
                    TextBlock.foreground Colors.normalText
                    TextBlock.horizontalAlignment HorizontalAlignment.Center
                ]
                TextBlock.create (Attrs.caption @ Attrs.wrappedText @ [
                    TextBlock.textAlignment TextAlignment.Center
                    TextBlock.text caption
                ])
            ]
        ]

    /// The page, for `account`. The note cards send the feed's messages to `feedDispatch`.
    let view (store: DomainStore) (feed: Feed.Model) (account: AuthorId option) (model: Model) (onBack: unit -> unit) feedDispatch dispatch : IView =
        let newCount = shown feed.Mutes model |> List.filter (isNewSince model.SeenBefore) |> List.length
        DockPanel.create [
            DockPanel.margin Spacing.medium
            DockPanel.children [
                DockPanel.create [
                    DockPanel.dock Dock.Top
                    DockPanel.margin (Spacing.bottom 10.0)
                    DockPanel.children [
                        Common.backButton onBack
                        StackPanel.create [
                            StackPanel.verticalAlignment VerticalAlignment.Center
                            StackPanel.spacing 2.0
                            StackPanel.children [
                                TextBlock.create (Attrs.heading @ [ TextBlock.text "Notifications" ])
                                if not model.Items.IsEmpty then
                                    TextBlock.create (Attrs.caption @ [
                                        TextBlock.text (
                                            match newCount with
                                            | 0 -> "Nothing new since you last looked."
                                            | 1 -> "1 new since you last looked."
                                            | count -> $"{count} new since you last looked.")
                                    ])
                            ]
                        ]
                    ]
                ]
                match account with
                | None ->
                    emptyView "No account" "Add an account to see its notifications."
                | Some _ when model.Items.IsEmpty ->
                    emptyView "No notifications yet"
                        "Replies, comments, quotes, mentions, reposts, reactions, zaps and direct messages to you show here as your relays send them."
                | Some account ->
                    ScrollViewer.create [
                        ScrollViewer.verticalScrollBarVisibility ScrollBarVisibility.Auto
                        ScrollViewer.content (
                            VirtualList.create _.Key sameCard (rowView feedDispatch dispatch) (cards store feed (Some account) model))
                    ]
                    // Each account's list starts at the top
                    |> View.withKey (AuthorId.toHex account)
            ]
        ]
        :> IView
