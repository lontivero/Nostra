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
open AsyncImageLoader
open Nostra
open Nostra.Desktop.Store
open Styles

/// An author's page, shown in place of the feed: their banner, picture, name, NIP-05 and about,
/// whether they follow the current account, the accounts they follow that it follows too, their
/// public key, their nprofile, their relay list and the events of their profile and lists, whose
/// Info shows a list as it reads (ListPage.fs). Settings > Account shows the account's own page
/// (`content`), with its secret key and what edits its profile (`Own`, ProfileEditor.fs).
module Author =

    /// One of the events the page lists: their profile and their lists (replaceable events,
    /// NIP-01), the latest Ndk holds of each kind
    type PublishedEvent = {
        Id: EventId
        Kind: Kind
        CreatedAt: DateTime
    }

    /// What the page shows beyond the profile the feed keeps. App reads it from Ndk when the page
    /// opens, and again every second while it is open, as the relays answer.
    type Details = {
        Banner: string option
        /// Their relay list (NIP-65): each relay, and whether they read, write or both there
        Relays: (string * RelayUsage) list
        /// How many accounts their follow list names: 0 while it is not known
        FollowCount: int
        /// Whether their follow list names the current account. None without a current account
        /// or a follow list, and on the current account's own page.
        FollowsYou: bool option
        /// The accounts they follow that the current account follows too
        CommonFollows: AuthorId list
        /// The page is the current account's own
        IsYou: bool
        /// Their profile and lists, by kind
        Events: PublishedEvent list
    }

    module Details =
        /// Whether both show the same. Public keys are compared by their bytes.
        let same (a: Details) (b: Details) =
            a.Banner = b.Banner
            && a.Relays = b.Relays
            && a.FollowCount = b.FollowCount
            && a.FollowsYou = b.FollowsYou
            && a.IsYou = b.IsYou
            && List.map AuthorId.toBytes a.CommonFollows = List.map AuthorId.toBytes b.CommonFollows
            && List.map (_.Id >> EventId.toBytes) a.Events = List.map (_.Id >> EventId.toBytes) b.Events

    type Model = {
        Author: AuthorId
        /// The authors shown before, latest first: Back goes to them
        History: AuthorId list
        /// None until App has read them
        Details: Details option
        /// The relays are still being asked for the author's profile, follow list and relay list
        Searching: bool
    }

    type Msg =
        | Back
        /// A picture of an account they follow was clicked
        | ShowAuthor of AuthorId
        | DetailsFound of AuthorId * Details
        /// Every relay answered, or some took too long
        | SearchEnded of AuthorId
        /// Follow them (true) or unfollow them: the account's follow list changes
        | ChangeFollow of follow: bool
        /// Mute them (true) or unmute them: the account's mute list changes
        | ChangeMute of mute: bool
        /// Their feed is wanted: the notes of the accounts they follow
        | ViewFeed
        /// A private message to them: their room with the account
        | WriteMessage
        /// The notes they posted are wanted
        | ViewNotes
        /// The articles they published are wanted (NIP-23)
        | ViewArticles

    // Home tells App which author is shown: the page does not
    type ExternalMsg =
        | NoOp
        | Close
        /// The account follows them (true) or no longer: App publishes its follow list
        | FollowChanged of AuthorId * follow: bool
        /// The account mutes them (true) or no longer: App publishes its mute list
        | MuteChanged of AuthorId * mute: bool
        /// Show their feed as if their account were added, without adding it
        | ShowFeedOf of AuthorId
        /// Open the account's private messages with them
        | MessageTo of AuthorId
        /// Show a list of their notes: those they posted (`ByAuthor`), or their articles (`ArticlesBy`)
        | ShowNotes of NoteSource

    /// The account's profile being edited, on its own page: the page draws its picture, banner,
    /// name and NIP-05 as they will be, and the form in place of the about
    type Editing = {
        Profile: UserProfile
        Banner: string option
        Form: IView
    }

    /// What Settings > Account adds to the account's own page (`content`)
    type Own = {
        /// After Notes, or in place of every button while the profile is edited (`Editing`)
        Buttons: IView list
        /// Under the about: what became of the profile published from here
        Lines: IView list
        Editing: Editing option
    }

    let isShowing (author: AuthorId) (model: Model) = AuthorId.equals author model.Author

    /// The search ended without a follow list: their home feed would be empty
    let followsNobody (model: Model) =
        not model.Searching && model.Details |> Option.forall (fun details -> details.FollowCount = 0)

    let init (author: AuthorId) =
        { Author = author; History = []; Details = None; Searching = true }

    /// Another author, after the one shown, which Back goes back to
    let show (author: AuthorId) (model: Model) =
        if isShowing author model then model
        else { init author with History = model.Author :: model.History }

    let update (msg: Msg) (model: Model) : Model * ExternalMsg =
        match msg with
        | Back ->
            match model.History with
            | previous :: earlier -> { init previous with History = earlier }, NoOp
            | [] -> model, Close
        | ShowAuthor author -> show author model, NoOp
        | DetailsFound (author, details) when isShowing author model -> { model with Details = Some details }, NoOp
        | SearchEnded author when isShowing author model -> { model with Searching = false }, NoOp
        | DetailsFound _
        | SearchEnded _ -> model, NoOp
        | ChangeFollow follow -> model, FollowChanged (model.Author, follow)
        | ChangeMute mute -> model, MuteChanged (model.Author, mute)
        | ViewFeed -> model, ShowFeedOf model.Author
        | ViewNotes -> model, ShowNotes (ByAuthor model.Author)
        | ViewArticles -> model, ShowNotes (ArticlesBy model.Author)
        | WriteMessage -> model, MessageTo model.Author

    // ---- View ----

    /// How many pictures of the accounts both follow are drawn: a follow list can name thousands
    let private maxCommonFollows = 120

    let private bannerHeight = 200.0
    let private pictureSize = 104.0
    // The ring of the content's color around the picture, which sits over the banner's lower edge
    let private ring = 4.0
    let private overlap = 56.0

    let private nameOf = EventLists.nameOf
    let private shortNpub = EventLists.shortNpub
    let private avatar = EventLists.avatar

    /// Two colors of the public key, for a banner that is missing or still loading
    let private keyColors (author: AuthorId) : IBrush =
        let bytes = NostrService.authorIdToBytes author
        let brush =
            LinearGradientBrush(
                StartPoint = RelativePoint(0.0, 0.0, RelativeUnit.Relative),
                EndPoint = RelativePoint(1.0, 1.0, RelativeUnit.Relative),
                Opacity = 0.5)
        brush.GradientStops.Add(GradientStop(Color.FromRgb(bytes[0], bytes[1], bytes[2]), 0.0))
        brush.GradientStops.Add(GradientStop(Color.FromRgb(bytes[3], bytes[4], bytes[5]), 1.0))
        brush

    /// The banner of the author's profile, shown and cached as profile pictures are
    let private banner (author: AuthorId) (choice: PictureChoice) (url: string option) : IView =
        Border.create [
            Border.height bannerHeight
            Border.cornerRadius Radius.large
            Border.clipToBounds true
            Border.background (keyColors author)
            match url with
            | Some url when choice <> DoNotDisplay ->
                let source = PictureSource.ofChoice choice PictureCache.banners url
                Border.child (
                    Image.create [
                        Image.stretch Stretch.UniformToFill
                        Image.init (fun image -> ImageLoader.SetSource(image, source))
                    ]
                    |> View.withKey $"banner:{source}")
            | _ -> ()
        ]

    // Colors.connected is too dark to read on the badge
    let private followsYouColor = SolidColorBrush(Color.FromRgb(87uy, 242uy, 135uy)) :> IBrush

    let private badge (text: string) (foreground: IBrush) : IView =
        Border.create [
            Border.padding (Thickness(8.0, 2.0))
            Border.cornerRadius (CornerRadius 10.0)
            Border.background Colors.cardBackground
            Border.borderBrush Colors.borderColor
            Border.borderThickness 1.0
            Border.child (
                TextBlock.create [
                    TextBlock.fontSize FontSizes.small
                    TextBlock.foreground foreground
                    TextBlock.text text
                ])
        ]

    /// The picture over the banner's lower edge, then the name, NIP-05, whether they follow the
    /// current account, and the buttons to view their notes and their feed, and to follow them.
    /// `followBlocked`: why the account's follow list cannot change now, if it cannot. `own`: what
    /// Settings > Account adds to the account's own page. `canPublish`: the account has its secret
    /// key here, which a message needs.
    let private head (model: Model) (profile: UserProfile option) (isFollowed: bool) (followBlocked: string option) (isMuted: bool) (muteBlocked: string option) (canPublish: bool) (own: Own option) dispatch : IView =
        let details = model.Details
        let isYou = details |> Option.exists _.IsYou
        let isEditing = own |> Option.exists _.Editing.IsSome
        Grid.create [
            Grid.columnDefinitions "Auto,*,Auto"
            Grid.margin (Thickness(20.0, -overlap, 20.0, 0.0))
            Grid.children [
                Border.create [
                    Grid.column 0
                    Border.verticalAlignment VerticalAlignment.Top
                    Border.padding ring
                    Border.cornerRadius (CornerRadius (pictureSize / 2.0 + ring))
                    Border.background Colors.contentBackground
                    // The badge when the account follows them, never on its own page
                    Border.child (avatar (isFollowed && not isYou) pictureSize model.Author profile)
                ]
                StackPanel.create [
                    Grid.column 1
                    // Under the banner
                    StackPanel.margin (Thickness(16.0, overlap + 8.0, 12.0, 0.0))
                    StackPanel.spacing 4.0
                    StackPanel.children [
                        TextBlock.create (Attrs.ellipsisText @ [
                            TextBlock.fontSize 22.0
                            TextBlock.fontWeight FontWeight.Bold
                            TextBlock.text (nameOf profile |> Option.defaultWith (fun () -> shortNpub model.Author))
                        ])
                        match profile |> Option.bind _.Nip05 with
                        | Some nip05 ->
                            TextBlock.create (Attrs.ellipsisText @ [
                                TextBlock.foreground Colors.link
                                TextBlock.text nip05
                            ])
                        | None -> ()
                        StackPanel.create [
                            StackPanel.orientation Orientation.Horizontal
                            StackPanel.spacing 6.0
                            StackPanel.margin (Spacing.top 4.0)
                            StackPanel.children [
                                if isYou then badge "You" Colors.normalText
                                match details |> Option.bind _.FollowsYou with
                                | Some true -> badge "Follows you" followsYouColor
                                | Some false -> badge "Does not follow you" Colors.mutedText
                                | None -> ()
                            ]
                        ]
                    ]
                ]
                StackPanel.create [
                    Grid.column 2
                    StackPanel.orientation Orientation.Horizontal
                    StackPanel.verticalAlignment VerticalAlignment.Top
                    StackPanel.margin (Spacing.top (overlap + 8.0))
                    StackPanel.spacing 8.0
                    StackPanel.children [
                        // The notes they posted, on your own page too. Hidden rather than left out
                        // while the profile is edited: the buttons after it keep their places.
                        Button.create (Attrs.secondaryButton @ [
                            Button.padding (Thickness(14.0, 6.0))
                            Button.content "Notes"
                            Button.isVisible (not isEditing)
                            ToolTip.tip "The notes they posted, newest first."
                            Button.onClick (fun _ -> dispatch ViewNotes)
                        ])
                        // Their long-form posts (NIP-23)
                        Button.create (Attrs.secondaryButton @ [
                            Button.padding (Thickness(14.0, 6.0))
                            Button.content "Articles"
                            Button.isVisible (not isEditing)
                            ToolTip.tip "The articles they published (long-form posts, NIP-23), newest first."
                            Button.onClick (fun _ -> dispatch ViewArticles)
                        ])
                        yield! own |> Option.map _.Buttons |> Option.defaultValue []
                        if not isYou then
                            Button.create (Attrs.secondaryButton @ [
                                Button.padding (Thickness(14.0, 6.0))
                                Button.content "Feed"
                                yield! Common.blockedBy
                                    (if followsNobody model then
                                        Some "No follow list was found for them: their home feed, the notes of the accounts they follow, would be empty. Their own notes are under Notes."
                                     else None)
                                    "Their home feed, the notes of the accounts they follow, as if their account were added. Read only, and not added to your accounts."
                                Button.onClick (fun _ -> dispatch ViewFeed)
                            ])
                            // A private message (NIP-17): only they and the account can read it.
                            // It is sealed and signed with the account's secret key.
                            Button.create (Attrs.secondaryButton @ [
                                Button.padding (Thickness(14.0, 6.0))
                                Button.content "Message"
                                yield! Common.blockedBy (Common.needsSecretKey canPublish "send private messages")
                                    "Send them a private message (NIP-17): only they can read it, and no one else can tell you wrote to them."
                                Button.onClick (fun _ -> dispatch WriteMessage)
                            ])
                            // Whom the account follows: its follow list, published on its relays
                            Button.create ((if isFollowed then Attrs.secondaryButton else Attrs.primaryButton) @ [
                                Button.padding (Thickness(14.0, 6.0))
                                Button.content (if isFollowed then "Unfollow" else "Follow")
                                yield! Common.blockedBy followBlocked (
                                    if isFollowed then "Take them out of your follow list: your feed no longer asks for their notes."
                                    else "Add them to your follow list, which is published on your relays: your feed shows their notes.")
                                // A handler is kept from the first render unless told: the button changes its meaning
                                Button.onClick ((fun _ -> dispatch (ChangeFollow (not isFollowed))), SubPatchOptions.OnChangeOf isFollowed)
                            ])
                            // What the account does not want to see: its mute list, private
                            Button.create (Attrs.secondaryButton @ [
                                Button.padding (Thickness(14.0, 6.0))
                                Button.content (if isMuted then "Unmute" else "Mute")
                                yield! Common.blockedBy muteBlocked (
                                    if isMuted then "Take them out of your mute list: their notes show again."
                                    else "Add them to your mute list, privately: only you can read it. Their notes, replies and notifications no longer show.")
                                Button.onClick ((fun _ -> dispatch (ChangeMute (not isMuted))), SubPatchOptions.OnChangeOf isMuted)
                            ])
                    ]
                ]
            ]
        ]

    /// A picture of an account they follow, which opens its page
    let private followed (store: DomainStore) (feed: Feed.Model) (author: AuthorId) dispatch : IView =
        let profile = Feed.profileOf store feed author
        Border.create (Common.opensOnClick (AuthorId.toHex author) (fun () -> dispatch (ShowAuthor author)) @ [
            Border.margin (Thickness(0.0, 0.0, 6.0, 6.0))
            ToolTip.tip (nameOf profile |> Option.defaultWith (fun () -> shortNpub author))
            // Accounts the account follows too: each has the badge
            Border.child (avatar (Feed.follows feed author) 44.0 author profile)
        ])

    let private follows (store: DomainStore) (feed: Feed.Model) (model: Model) dispatch : IView =
        let details = model.Details
        let count = details |> Option.map _.FollowCount |> Option.defaultValue 0
        let common = details |> Option.map _.CommonFollows |> Option.defaultValue []
        let accounts n = if n = 1 then "1 account" else $"{n} accounts"
        let description =
            match count, common with
            | 0, _ when model.Searching -> "Their follow list has not arrived yet: the relays are being asked for it."
            | 0, _ -> "No follow list was found for them."
            | _ when details |> Option.exists _.IsYou -> $"You follow {accounts count}."
            | _, [] -> $"They follow {accounts count}, none of which you follow."
            | _, common -> $"They follow {accounts count}. You follow {common.Length} of them too:"
        Common.infoCard "Follows" [] description [
            if not common.IsEmpty && not (details |> Option.exists _.IsYou) then
                WrapPanel.create [
                    WrapPanel.children [
                        for author in List.truncate maxCommonFollows common do
                            followed store feed author dispatch
                    ]
                ]
                if common.Length > maxCommonFollows then
                    TextBlock.create (Attrs.caption @ [ TextBlock.text $"And {common.Length - maxCommonFollows} more." ])
        ]

    let private usageText = function
        | ReadWrite -> "read and write"
        | ReadOnly -> "read"
        | WriteOnly -> "write"

    let private relays (store: DomainStore) (model: Model) feedDispatch : IView =
        let relays = model.Details |> Option.map _.Relays |> Option.defaultValue []
        let description =
            match relays with
            | [] when model.Searching -> "Their relay list has not arrived yet: the relays are being asked for it."
            | [] -> "No relay list (NIP-65) was found for them."
            | _ when model.Details |> Option.exists _.IsYou ->
                "Your relay list (NIP-65): you publish to the relays you write to, and others reach you at the relays you read. Settings > Relays changes it. A click on one shows its page."
            | _ -> "Their relay list (NIP-65): they publish to the relays they write to, and others reach them at the relays they read. A click on one shows its page."
        Common.infoCard $"Relays ({relays.Length})" [] description [
            for url, usage in relays do
                Common.relayRow url (DomainStore.relayDocument url store) (fun () -> feedDispatch (Feed.ViewRelay url)) [
                    TextBlock.create (Attrs.caption @ [
                        TextBlock.width 100.0
                        TextBlock.verticalAlignment VerticalAlignment.Center
                        TextBlock.text (usageText usage)
                    ])
                    Common.copyButton url
                ]
        ]

    // Their profile and lists, each with its Info: a page of the list as it reads for their
    // follows, relays and media servers (ListPage.fs), whose own Info shows the event; Event Info
    // for the others
    // Each event's menu opens it with Settings > Content's applications (`apps`)
    let private publishedEvents (apps: ExternalApp list) (model: Model) feedDispatch : IView =
        let events = model.Details |> Option.map _.Events |> Option.defaultValue []
        let description =
            match events with
            | [] when model.Searching -> "Their profile and lists have not arrived yet: the relays are being asked for them."
            | [] -> "None of their profile and lists was found."
            | _ -> "Their profile and lists are events they signed, which a newer one of the same kind replaces (NIP-01). Info shows their follows, relays and media servers as a list, and the others as they were signed: their ids, the relays they were seen on and their JSON."
        Common.infoCard $"Events ({events.Length})" [] description [
            for event in events do
                let isList = EventLists.isList event.Kind
                DockPanel.create [
                    // Its menu is opened anywhere on the row, not on its texts alone
                    DockPanel.background Brushes.Transparent
                    // Their profile and lists only: replaceable events, which no "d" tag names
                    DockPanel.contextMenu (Feed.openWithMenu apps (NostrService.codeFor event.Id event.Kind (Some model.Author) (fun () -> "") []))
                    DockPanel.children [
                        Button.create [
                            Button.dock Dock.Right
                            Button.content "Info"
                            ToolTip.tip (
                                if isList then "Show the list: its entries, then its own Info for the event as it was signed."
                                else "Show the event as it was signed: its ids, the relays it was seen on and its JSON.")
                            // A handler is kept from the first render unless told: the rows can change
                            Button.onClick (
                                (fun _ -> feedDispatch (if isList then Feed.ShowList event.Id else Feed.InspectEvent event.Id)),
                                SubPatchOptions.OnChangeOf (EventId.toHex event.Id))
                        ]
                        TextBlock.create (Attrs.tinyText @ [
                            TextBlock.dock Dock.Right
                            TextBlock.margin (Thickness(0.0, 0.0, 12.0, 0.0))
                            TextBlock.verticalAlignment VerticalAlignment.Center
                            Common.ageText event.CreatedAt
                            ToolTip.tip (Common.fullDate event.CreatedAt)
                        ])
                        StackPanel.create [
                            StackPanel.orientation Orientation.Horizontal
                            StackPanel.spacing 8.0
                            StackPanel.verticalAlignment VerticalAlignment.Center
                            StackPanel.children [
                                TextBlock.create [
                                    TextBlock.fontWeight FontWeight.SemiBold
                                    TextBlock.text (Feed.kindName event.Kind)
                                ]
                                TextBlock.create (Attrs.caption @ [
                                    TextBlock.verticalAlignment VerticalAlignment.Center
                                    TextBlock.text $"kind {int event.Kind}"
                                ])
                            ]
                        ]
                    ]
                ]
        ]

    let private publicKey (model: Model) : IView =
        let author = model.Author
        let npub = Shareable.encodeNpub author
        let description =
            if model.Details |> Option.exists _.IsYou then "Who you are. Share it so others can find and follow you."
            else "Who they are. Share it so others can find and follow them."
        Common.infoCard "Public key" [] description [
            Common.withQrCode npub [
                Common.copyableField "npub (bech32)" npub false
                Common.copyableField "Hex" (AuthorId.toHex author) false
            ]
        ]

    /// Their public key with relays to find them on (NIP-19 nprofile). Its hex is the TLV data
    /// that the bech32 text encodes.
    let private profilePointer (model: Model) : IView =
        // The relays they write to, where their notes and profile are. Few keep the QR code readable.
        let relays =
            model.Details
            |> Option.map (fun details ->
                details.Relays |> List.choose (function url, (ReadWrite | WriteOnly) -> Some url | _ -> None))
            |> Option.defaultValue []
            |> List.truncate 3
        let nprofile = Shareable.encodeNprofile (model.Author, relays)
        let tlv = Bech32.decode nprofile |> Option.map (snd >> Utils.toHex) |> Option.defaultValue ""
        let isYou = model.Details |> Option.exists _.IsYou
        let description =
            match relays with
            | [] when isYou -> "Your public key with relays to find you on. Your relay list names no relay you write to, so it names none."
            | [] when model.Searching ->
                "Their public key with relays to find them on. Their relay list has not arrived yet, so it names none for now."
            | [] -> "Their public key with relays to find them on. No relay list was found for them, so it names none."
            | relays when isYou ->
                let names = String.concat ", " relays
                $"Your public key with relays to find you on, from the relays you write to: {names}."
            | relays ->
                let names = String.concat ", " relays
                $"Their public key with relays to find them on, from the relays they write to: {names}."
        Common.infoCard "Profile" [] description [
            Common.withQrCode nprofile [
                Common.copyableField "nprofile (bech32)" nprofile false
                Common.copyableField "Hex (TLV: public key and relays)" tlv false
            ]
        ]

    let private header dispatch : IView =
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
                    TextBlock.text "Profile"
                ])
            ]
        ]

    /// What the page shows, without its title and outside a ScrollViewer: Settings > Account shows
    /// the account's own, with what it adds (`own`). `followed` holds the accounts the current
    /// account follows, by public key bytes, and `followBlocked` says why its follow list cannot
    /// change now, if it cannot. `keyCards` go after the public key and the nprofile, such as the
    /// account's secret key.
    let content (store: DomainStore) (feed: Feed.Model) (followed: Set<byte[]>) (followBlocked: string option) (muteBlocked: string option) (own: Own option) (keyCards: IView list) (model: Model) feedDispatch dispatch : IView =
        let editing = own |> Option.bind _.Editing
        let profile =
            match editing with
            | Some editing -> Some editing.Profile
            | None -> Feed.profileOf store feed model.Author
        let bannerUrl =
            match editing with
            | Some editing -> editing.Banner
            | None -> model.Details |> Option.bind _.Banner
        let isFollowed = followed.Contains (NostrService.authorIdToBytes model.Author)
        StackPanel.create [
            StackPanel.orientation Orientation.Vertical
            // "Open with" opens the profile (its npub) with Settings > Content's applications, from
            // anywhere on the page that has no menu of its own
            StackPanel.background Brushes.Transparent
            StackPanel.contextMenu (Feed.openWithMenu feed.Applications (Shareable.encodeNpub model.Author))
            StackPanel.children [
                banner model.Author feed.Pictures.ProfilePictures bannerUrl
                head model profile isFollowed followBlocked (Mutes.hidesAuthor model.Author feed.Mutes) muteBlocked feed.CanPublish own dispatch
                // Always there, so the cards after it keep their controls
                StackPanel.create [
                    StackPanel.orientation Orientation.Vertical
                    StackPanel.spacing 8.0
                    StackPanel.margin (Thickness(20.0, 12.0, 20.0, 0.0))
                    StackPanel.children [
                        match editing, profile |> Option.bind _.About with
                        | Some editing, _ -> editing.Form
                        | None, Some about when not (String.IsNullOrWhiteSpace about) ->
                            SelectableTextBlock.create [
                                SelectableTextBlock.textWrapping TextWrapping.Wrap
                                SelectableTextBlock.text about
                            ]
                        | None, _ -> ()
                        yield! own |> Option.map _.Lines |> Option.defaultValue []
                    ]
                ]
                StackPanel.create [
                    StackPanel.orientation Orientation.Vertical
                    StackPanel.spacing 12.0
                    StackPanel.margin (Spacing.top 18.0)
                    StackPanel.children [
                        follows store feed model dispatch
                        publicKey model
                        profilePointer model
                        yield! keyCards
                        relays store model feedDispatch
                        publishedEvents feed.Applications model feedDispatch
                    ]
                ]
            ]
        ]

    /// The page. `followed` holds the accounts the current account follows, by public key bytes, and
    /// `followBlocked` says why its follow list cannot change now, if it cannot.
    let view (store: DomainStore) (feed: Feed.Model) (followed: Set<byte[]>) (followBlocked: string option) (muteBlocked: string option) (model: Model) feedDispatch dispatch : IView =
        DockPanel.create [
            DockPanel.children [
                header dispatch
                ScrollViewer.create [
                    ScrollViewer.verticalScrollBarVisibility ScrollBarVisibility.Auto
                    ScrollViewer.content (
                        Border.create [
                            // Room for the scroll bar
                            Border.margin (Thickness(0.0, 0.0, 16.0, 12.0))
                            Border.child (content store feed followed followBlocked muteBlocked None [] model feedDispatch dispatch)
                        ]
                    )
                ]
                // A new page for each author, which starts at the top
                |> View.withKey (AuthorId.toHex model.Author)
            ]
        ]
        :> IView
