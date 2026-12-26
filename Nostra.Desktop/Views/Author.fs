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
/// public key, their nprofile, their relay list and the events of their profile and lists.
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
        | Subscribe
        /// Their feed is wanted: the notes of the accounts they follow
        | ViewFeed
        /// The notes they posted are wanted
        | ViewNotes

    // Home tells App which author is shown: the page does not
    type ExternalMsg =
        | NoOp
        | Close
        | SubscribeTo of AuthorId
        /// Show their feed as if their account were added, without adding it
        | ShowFeedOf of AuthorId
        /// Show the notes they posted
        | ShowNotesOf of AuthorId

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
        | Subscribe -> model, SubscribeTo model.Author
        | ViewFeed -> model, ShowFeedOf model.Author
        | ViewNotes -> model, ShowNotesOf model.Author

    // ---- View ----

    /// How many pictures of the accounts both follow are drawn: a follow list can name thousands
    let private maxCommonFollows = 120

    let private bannerHeight = 200.0
    let private pictureSize = 104.0
    // The ring of the content's color around the picture, which sits over the banner's lower edge
    let private ring = 4.0
    let private overlap = 56.0

    let private nameOf (profile: UserProfile option) =
        profile
        |> Option.bind (fun p -> p.DisplayName |> Option.orElse p.Name)
        |> Option.filter (String.IsNullOrWhiteSpace >> not)

    let private shortNpub (author: AuthorId) = (NostrService.formatAuthorId author)[..15] + "..."

    /// A round picture, or the initial of the name on the author's color
    let private avatar (size: float) (author: AuthorId) (profile: UserProfile option) : IView =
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
                    TextBlock.create (Attrs.avatarText @ [
                        TextBlock.fontSize (size * 0.42)
                        TextBlock.text (
                            nameOf profile
                            |> Option.map (fun name -> name[0..0].ToUpper())
                            |> Option.defaultValue "?")
                    ]))
        ]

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
    /// current account, and the buttons to view their notes and their feed, and to subscribe to them
    let private head (model: Model) (profile: UserProfile option) (isFollowed: bool) dispatch : IView =
        let details = model.Details
        let isYou = details |> Option.exists _.IsYou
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
                    Border.child (avatar pictureSize model.Author profile)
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
                        // The notes they posted, on your own page too
                        Button.create (Attrs.secondaryButton @ [
                            Button.padding (Thickness(14.0, 6.0))
                            Button.content "Notes"
                            ToolTip.tip "The notes they posted, newest first."
                            Button.onClick (fun _ -> dispatch ViewNotes)
                        ])
                        if not isYou then
                            Button.create (Attrs.secondaryButton @ [
                                Button.padding (Thickness(14.0, 6.0))
                                Button.content "Feed"
                                if followsNobody model then
                                    Button.isEnabled false
                                    Builder.AttrBuilder<Button>.CreateProperty<bool>(ToolTip.ShowOnDisabledProperty, true, ValueNone)
                                    ToolTip.tip "No follow list was found for them: their home feed, the notes of the accounts they follow, would be empty. Their own notes are under Notes."
                                else
                                    ToolTip.tip "Their home feed, the notes of the accounts they follow, as if their account were added. Read only, and not added to your accounts."
                                Button.onClick (fun _ -> dispatch ViewFeed)
                            ])
                            Button.create (Attrs.primaryButton @ [
                                Button.padding (Thickness(14.0, 6.0))
                                Button.content (if isFollowed then "Already Following" else "Subscribe")
                                Button.isEnabled (not isFollowed)
                                Button.onClick (fun _ -> dispatch Subscribe)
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
            Border.child (avatar 44.0 author profile)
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

    // Their profile and lists, each with its Info
    let private publishedEvents (model: Model) feedDispatch : IView =
        let events = model.Details |> Option.map _.Events |> Option.defaultValue []
        let description =
            match events with
            | [] when model.Searching -> "Their profile and lists have not arrived yet: the relays are being asked for them."
            | [] -> "None of their profile and lists was found."
            | _ -> "Their profile and lists are events they signed, which a newer one of the same kind replaces (NIP-01). Info shows one: its ids, the relays it was seen on and its JSON."
        Common.infoCard $"Events ({events.Length})" [] description [
            for event in events do
                DockPanel.create [
                    DockPanel.children [
                        Button.create [
                            Button.dock Dock.Right
                            Button.content "Info"
                            Button.onClick (fun _ -> feedDispatch (Feed.InspectEvent event.Id))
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

    let private publicKey (author: AuthorId) : IView =
        let npub = Shareable.encodeNpub author
        Common.infoCard "Public key" [] "Who they are. Share it so others can find and follow them." [
            Common.withQrCode npub [
                Common.copyableField "npub (bech32)" npub false
                Common.copyableField "Hex" (AuthorId.toHex author) false
            ]
        ]

    /// Their public key with relays to find them on (NIP-19 nprofile), as Settings shows the
    /// account's. Its hex is the TLV data that the bech32 text encodes.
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
        let description =
            match relays with
            | [] when model.Searching ->
                "Their public key with relays to find them on. Their relay list has not arrived yet, so it names none for now."
            | [] -> "Their public key with relays to find them on. No relay list was found for them, so it names none."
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

    /// The page. `followed` holds the accounts the current account follows, by public key bytes.
    let view (store: DomainStore) (feed: Feed.Model) (followed: Set<byte[]>) (model: Model) feedDispatch dispatch : IView =
        let profile = Feed.profileOf store feed model.Author
        let isFollowed = followed.Contains (NostrService.authorIdToBytes model.Author)
        DockPanel.create [
            DockPanel.children [
                header dispatch
                ScrollViewer.create [
                    ScrollViewer.verticalScrollBarVisibility ScrollBarVisibility.Auto
                    ScrollViewer.content (
                        StackPanel.create [
                            StackPanel.orientation Orientation.Vertical
                            // Room for the scroll bar
                            StackPanel.margin (Thickness(0.0, 0.0, 16.0, 12.0))
                            StackPanel.children [
                                banner model.Author feed.Pictures.ProfilePictures (model.Details |> Option.bind _.Banner)
                                head model profile isFollowed dispatch
                                match profile |> Option.bind _.About with
                                | Some about when not (String.IsNullOrWhiteSpace about) ->
                                    SelectableTextBlock.create [
                                        SelectableTextBlock.margin (Thickness(20.0, 12.0, 20.0, 0.0))
                                        SelectableTextBlock.textWrapping TextWrapping.Wrap
                                        SelectableTextBlock.text about
                                    ]
                                | _ -> ()
                                StackPanel.create [
                                    StackPanel.orientation Orientation.Vertical
                                    StackPanel.spacing 12.0
                                    StackPanel.margin (Spacing.top 18.0)
                                    StackPanel.children [
                                        follows store feed model dispatch
                                        publicKey model.Author
                                        profilePointer model
                                        relays store model feedDispatch
                                        publishedEvents model feedDispatch
                                    ]
                                ]
                            ]
                        ]
                    )
                ]
                // A new page for each author, which starts at the top
                |> View.withKey (AuthorId.toHex model.Author)
            ]
        ]
        :> IView
