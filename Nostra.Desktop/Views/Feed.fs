namespace Nostra.Desktop

open System.Diagnostics
open System.IO
open Avalonia
open Avalonia.Controls
open Avalonia.Controls.Primitives
open Avalonia.FuncUI
open Avalonia.FuncUI.DSL
open Avalonia.Input
open Avalonia.Layout
open Avalonia.Media
open Avalonia.Media.Imaging
open AsyncImageLoader
open Nostra
open Nostra.Desktop.Infrastructure
open Nostra.Desktop.Store
open Styles

module Feed =

    // Decoded profile pictures, per picture and width. A note's controls are built again each
    // time it scrolls into view, and FuncUI runs Image.init on every redraw; decoding a picture
    // (some are several MB) at full size each time made both slow.
    let private decodedPictures =
        System.Runtime.CompilerServices.ConditionalWeakTable<byte[], System.Collections.Concurrent.ConcurrentDictionary<int, Bitmap option>>()

    let private decodedPicture (bytes: byte[]) (width: float) =
        // Twice the width it is shown at, so it stays sharp on high-density screens
        let pixels = int (width * 2.0)
        decodedPictures.GetOrCreateValue(bytes).GetOrAdd(pixels, fun pixels ->
            try
                use stream = new MemoryStream(bytes)
                Some (Bitmap.DecodeToWidth(stream, pixels))
            with _ -> None)

    /// Create an image from a byte array (cached image data)
    let private imageFromBytes (bytes: byte[]) (width: float) (height: float) (stretch: Stretch) =
        Image.create [
            Image.width width
            Image.height height
            Image.stretch stretch
            Image.init (fun img ->
                img.Source <- decodedPicture bytes width |> Option.map (fun bitmap -> bitmap :> IImage) |> Option.toObj)
        ]

    /// Create an image from URL (async loaded)
    let private imageFromUrl (url: string) (width: float) (height: float) (stretch: Stretch) =
        Image.create [
            Image.width width
            Image.height height
            Image.stretch stretch
            Image.init (fun img -> ImageLoader.SetSource(img, url))
        ]

    /// Create a profile image - uses cached bytes if available, falls back to URL
    let private profileImage (profile: UserProfile option) (width: float) (height: float) (stretch: Stretch) =
        match profile with
        | Some p ->
            match p.PictureData, p.Picture with
            | Some bytes, _ ->
                imageFromBytes bytes width height stretch
            | None, Some url ->
                imageFromUrl url width height stretch
            | None, None ->
                Image.create []
        | None ->
            Image.create []

    let private cachedImage (url: string) (width: float) (height: float) (stretch: Stretch) =
        imageFromUrl url width height stretch

    /// An image downloaded in the background, in a box of fixed height. The picture arrives after
    /// the note is drawn, each time the note scrolls into view: if the box took the picture's
    /// height, the note would grow then and the feed would jump.
    let private imageSlot (url: string) (height: float) (stretch: Stretch) =
        Image.create [
            Image.height height
            Image.stretch stretch
            Image.init (fun img -> ImageLoader.SetSource(img, url))
        ]

    // URL preview data
    type PreviewData = {
        Image: string option
        Title: string option
        Description: string option
        SiteName: string option
    }

    // Twitter/X tweet preview data
    type TweetData = {
        AuthorName: string
        AuthorHandle: string
        Content: string
        ProfileImage: string option
    }

    // URL preview state - must be defined before renderContentPart
    type UrlPreview =
        | PreviewPending
        | PreviewLoaded of PreviewData
        | TweetPreviewLoaded of TweetData
        | PreviewNotAvailable

    let private openUrlInBrowser (url: string) =
        try
            let psi = ProcessStartInfo(url, UseShellExecute = true)
            Process.Start(psi) |> ignore
        with _ -> ()

    // Parsed content of each note, kept while its content string is alive
    let private parsedContent = System.Runtime.CompilerServices.ConditionalWeakTable<string, Content.ContentPart list>()

    let private contentParts (content: string) =
        parsedContent.GetValue(content, fun content -> Content.parseContent content)

    // A note's first links get a preview card, the others are shown as plain links:
    // a card per link made notes with many links thousands of pixels tall.
    let private maxPreviewCards = 2

    let private previewCardUrls (parts: Content.ContentPart list) =
        parts
        |> List.choose (function Content.UrlPart url -> Some url | _ -> None)
        |> List.distinct
        |> List.truncate maxPreviewCards

    let private plainLink (url: string) =
        TextBlock.create [
            TextBlock.text url
            TextBlock.foreground Colors.link
            TextBlock.textWrapping TextWrapping.Wrap
            TextBlock.fontSize FontSizes.small
            TextBlock.cursor (new Cursor(StandardCursorType.Hand))
            TextBlock.onPointerPressed (fun _ -> openUrlInBrowser url)
        ]

    let private singleImage (url: string) =
        Border.create [
            Border.margin (Thickness(0.0, 8.0))
            Border.cornerRadius (CornerRadius 8.0)
            Border.clipToBounds true
            Border.cursor (new Cursor(StandardCursorType.Hand))
            Border.onPointerPressed (fun _ -> openUrlInBrowser url)
            Border.child (imageSlot url 300.0 Stretch.Uniform)
        ]

    // Several images in a row are shown as a grid of thumbnails of fixed size, instead of one
    // under the other: a note with nine images was over 3000 pixels tall.
    let private maxGalleryImages = 9

    let private imageGallery (urls: string list) =
        let columns, cellHeight = if urls.Length = 2 then 2, 200.0 else 3, 140.0
        let shown = urls |> List.truncate maxGalleryImages
        let hidden = urls.Length - shown.Length
        UniformGrid.create [
            UniformGrid.columns columns
            UniformGrid.margin (Thickness(0.0, 6.0))
            UniformGrid.children [
                for index, url in List.indexed shown do
                    Border.create [
                        Border.height cellHeight
                        Border.margin (Thickness 2.0)
                        Border.cornerRadius (CornerRadius 6.0)
                        Border.clipToBounds true
                        Border.background (SolidColorBrush(Color.FromArgb(30uy, 100uy, 100uy, 120uy)))
                        Border.cursor (new Cursor(StandardCursorType.Hand))
                        Border.onPointerPressed (fun _ -> openUrlInBrowser url)
                        Border.child (
                            Panel.create [
                                Panel.children [
                                    imageSlot url cellHeight Stretch.UniformToFill
                                    if hidden > 0 && index = shown.Length - 1 then
                                        Border.create [
                                            Border.background (SolidColorBrush(Color.FromArgb(150uy, 0uy, 0uy, 0uy)))
                                            Border.child (
                                                TextBlock.create [
                                                    TextBlock.text $"+{hidden}"
                                                    TextBlock.fontSize 24.0
                                                    TextBlock.fontWeight FontWeight.SemiBold
                                                    TextBlock.foreground Brushes.White
                                                    TextBlock.horizontalAlignment HorizontalAlignment.Center
                                                    TextBlock.verticalAlignment VerticalAlignment.Center
                                                ])
                                        ]
                                ]
                            ])
                    ]
            ]
        ]

    /// A note quoted by another one: a box with its author, date and content
    let private quotedNoteView (profileCache: Map<byte[], UserProfile>) (quoted: FeedEvent) (content: Types.IView list) =
        let authorBytes = NostrService.authorIdToBytes quoted.Author
        let profile = profileCache |> Map.tryFind authorBytes
        let name =
            profile
            |> Option.bind (fun p -> p.DisplayName |> Option.orElse p.Name)
            |> Option.orElse quoted.AuthorName
            |> Option.defaultValue ((NostrService.formatAuthorId quoted.Author)[..15] + "...")
        let hasPicture = profile |> Option.exists (fun p -> p.PictureData.IsSome || p.Picture.IsSome)
        let avatarSize = 20.0
        Border.create [
            Border.margin (Thickness(0.0, 4.0))
            Border.padding (Thickness 10.0)
            Border.cornerRadius (CornerRadius 8.0)
            Border.background (SolidColorBrush(Color.FromArgb(30uy, 100uy, 100uy, 255uy)))
            Border.borderBrush (SolidColorBrush(Color.FromArgb(60uy, 150uy, 150uy, 150uy)))
            Border.borderThickness (Thickness 1.0)
            Border.child (
                StackPanel.create [
                    StackPanel.orientation Orientation.Vertical
                    StackPanel.spacing 4.0
                    StackPanel.children [
                        yield StackPanel.create [
                            StackPanel.orientation Orientation.Horizontal
                            StackPanel.spacing 6.0
                            StackPanel.children [
                                Border.create [
                                    Border.width avatarSize
                                    Border.height avatarSize
                                    Border.cornerRadius (CornerRadius (avatarSize / 2.0))
                                    Border.clipToBounds true
                                    Border.verticalAlignment VerticalAlignment.Center
                                    Border.background (if hasPicture then Brushes.Transparent :> IBrush else Colors.avatarFromBytes authorBytes)
                                    Border.child (
                                        if hasPicture then
                                            profileImage profile avatarSize avatarSize Stretch.UniformToFill :> Types.IView
                                        else
                                            TextBlock.create [
                                                TextBlock.text (if name.Length > 0 then name[0..0].ToUpper() else "?")
                                                TextBlock.fontSize FontSizes.tiny
                                                TextBlock.foreground Brushes.White
                                                TextBlock.horizontalAlignment HorizontalAlignment.Center
                                                TextBlock.verticalAlignment VerticalAlignment.Center
                                            ])
                                ]
                                TextBlock.create [
                                    TextBlock.text name
                                    TextBlock.fontWeight FontWeight.SemiBold
                                    TextBlock.fontSize FontSizes.small
                                    TextBlock.verticalAlignment VerticalAlignment.Center
                                ]
                                TextBlock.create (Attrs.tinyText @ [
                                    TextBlock.text (quoted.CreatedAt.ToString("MMM dd, HH:mm"))
                                    TextBlock.verticalAlignment VerticalAlignment.Center
                                ])
                            ]
                        ] :> Types.IView
                        yield! content
                    ]
                ]
            )
        ]

    /// Draws one part of a note. Only a note's own quotes are drawn in full (canQuote): quotes
    /// inside a quoted note are drawn as a short box, so quotes never nest more than one level.
    let rec private renderContentPart
        (profileCache: Map<byte[], UserProfile>)
        (eventCache: Map<byte[], FeedEvent>)
        (urlPreviewCache: Map<string, UrlPreview>)
        (canQuote: bool)
        (part: Content.ContentPart) : Types.IView =
        match part with
        | Content.TextPart text ->
            TextBlock.create (Attrs.wrappedText @ [
                TextBlock.text text
            ])
        | Content.ImagePart url -> singleImage url
        | Content.UrlPart url ->
            // Previews are requested when the note arrives (see update), never while drawing
            match urlPreviewCache |> Map.tryFind url with
            | Some (PreviewLoaded data) ->
                // Full preview card with image, title, description, URL
                Border.create [
                    Border.margin (Thickness(0.0, 8.0))
                    Border.cornerRadius (CornerRadius 8.0)
                    Border.background (SolidColorBrush(Color.FromArgb(40uy, 100uy, 100uy, 120uy)))
                    Border.borderBrush (SolidColorBrush(Color.FromArgb(60uy, 150uy, 150uy, 150uy)))
                    Border.borderThickness (Thickness 1.0)
                    Border.cursor (new Cursor(StandardCursorType.Hand))
                    Border.onPointerPressed (fun _ -> openUrlInBrowser url)
                    Border.child (
                        StackPanel.create [
                            StackPanel.orientation Orientation.Vertical
                            StackPanel.children [
                                // Preview image (if available)
                                match data.Image with
                                | Some imgUrl ->
                                    Border.create [
                                        Border.cornerRadius (CornerRadius(8.0, 8.0, 0.0, 0.0))
                                        Border.clipToBounds true
                                        Border.child (imageSlot imgUrl 160.0 Stretch.UniformToFill)
                                    ]
                                | None -> ()

                                // Text content
                                StackPanel.create [
                                    StackPanel.orientation Orientation.Vertical
                                    StackPanel.margin (Thickness 12.0)
                                    StackPanel.spacing 4.0
                                    StackPanel.children [
                                        // Site name
                                        match data.SiteName with
                                        | Some siteName ->
                                            TextBlock.create [
                                                TextBlock.text siteName
                                                TextBlock.foreground Colors.muted
                                                TextBlock.fontSize FontSizes.tiny
                                            ]
                                        | None -> ()

                                        // Title
                                        match data.Title with
                                        | Some title ->
                                            TextBlock.create [
                                                TextBlock.text title
                                                TextBlock.fontWeight FontWeight.SemiBold
                                                TextBlock.textWrapping TextWrapping.Wrap
                                                TextBlock.maxLines 2
                                            ]
                                        | None -> ()

                                        // Description
                                        match data.Description with
                                        | Some desc ->
                                            let shortDesc = if desc.Length > 150 then desc.Substring(0, 147) + "..." else desc
                                            TextBlock.create [
                                                TextBlock.text shortDesc
                                                TextBlock.foreground Colors.muted
                                                TextBlock.textWrapping TextWrapping.Wrap
                                                TextBlock.fontSize FontSizes.small
                                                TextBlock.maxLines 3
                                            ]
                                        | None -> ()

                                        // URL
                                        TextBlock.create [
                                            TextBlock.text url
                                            TextBlock.foreground Colors.link
                                            TextBlock.fontSize FontSizes.tiny
                                            TextBlock.textTrimming TextTrimming.CharacterEllipsis
                                        ]
                                    ]
                                ]
                            ]
                        ]
                    )
                ]

            | Some (TweetPreviewLoaded tweet) ->
                // Twitter/X tweet card
                Border.create [
                    Border.margin (Thickness(0.0, 8.0))
                    Border.cornerRadius (CornerRadius 12.0)
                    Border.background (SolidColorBrush(Color.FromArgb(50uy, 29uy, 155uy, 240uy)))
                    Border.borderBrush (SolidColorBrush(Color.FromArgb(80uy, 29uy, 155uy, 240uy)))
                    Border.borderThickness (Thickness 1.0)
                    Border.padding (Thickness 12.0)
                    Border.cursor (new Cursor(StandardCursorType.Hand))
                    Border.onPointerPressed (fun _ -> openUrlInBrowser url)
                    Border.child (
                        StackPanel.create [
                            StackPanel.orientation Orientation.Vertical
                            StackPanel.spacing 8.0
                            StackPanel.children [
                                // Header with X logo and author info
                                DockPanel.create [
                                    DockPanel.children [
                                        // X logo on the right
                                        TextBlock.create [
                                            TextBlock.dock Dock.Right
                                            TextBlock.text "𝕏"
                                            TextBlock.fontSize 18.0
                                            TextBlock.foreground (SolidColorBrush(Color.FromRgb(29uy, 155uy, 240uy)))
                                        ]
                                        // Author info
                                        StackPanel.create [
                                            StackPanel.orientation Orientation.Horizontal
                                            StackPanel.spacing 8.0
                                            StackPanel.children [
                                                // Profile image
                                                match tweet.ProfileImage with
                                                | Some imgUrl ->
                                                    Border.create [
                                                        Border.width 40.0
                                                        Border.height 40.0
                                                        Border.cornerRadius (CornerRadius 20.0)
                                                        Border.clipToBounds true
                                                        Border.child (cachedImage imgUrl 40.0 40.0 Stretch.UniformToFill)
                                                    ]
                                                | None ->
                                                    Border.create [
                                                        Border.width 40.0
                                                        Border.height 40.0
                                                        Border.cornerRadius (CornerRadius 20.0)
                                                        Border.background (SolidColorBrush(Color.FromRgb(29uy, 155uy, 240uy)))
                                                        Border.child (
                                                            TextBlock.create [
                                                                TextBlock.text (tweet.AuthorName.Substring(0, 1).ToUpper())
                                                                TextBlock.horizontalAlignment HorizontalAlignment.Center
                                                                TextBlock.verticalAlignment VerticalAlignment.Center
                                                                TextBlock.fontWeight FontWeight.Bold
                                                                TextBlock.foreground Brushes.White
                                                            ]
                                                        )
                                                    ]
                                                // Name and handle
                                                StackPanel.create [
                                                    StackPanel.orientation Orientation.Vertical
                                                    StackPanel.verticalAlignment VerticalAlignment.Center
                                                    StackPanel.children [
                                                        TextBlock.create [
                                                            TextBlock.text tweet.AuthorName
                                                            TextBlock.fontWeight FontWeight.SemiBold
                                                        ]
                                                        TextBlock.create [
                                                            TextBlock.text tweet.AuthorHandle
                                                            TextBlock.foreground Colors.muted
                                                            TextBlock.fontSize FontSizes.small
                                                        ]
                                                    ]
                                                ]
                                            ]
                                        ]
                                    ]
                                ]

                                // Tweet content
                                TextBlock.create [
                                    TextBlock.text tweet.Content
                                    TextBlock.textWrapping TextWrapping.Wrap
                                    TextBlock.maxLines 6
                                ]
                            ]
                        ]
                    )
                ]

            | Some PreviewPending ->
                // Show loading indicator
                Border.create [
                    Border.margin (Thickness(0.0, 8.0))
                    Border.padding (Thickness 12.0)
                    Border.cornerRadius (CornerRadius 8.0)
                    Border.background (SolidColorBrush(Color.FromArgb(30uy, 100uy, 100uy, 100uy)))
                    Border.child (
                        StackPanel.create [
                            StackPanel.orientation Orientation.Vertical
                            StackPanel.spacing 4.0
                            StackPanel.children [
                                TextBlock.create [
                                    TextBlock.text "Loading preview..."
                                    TextBlock.foreground Colors.muted
                                    TextBlock.fontSize FontSizes.small
                                ]
                                TextBlock.create [
                                    TextBlock.text url
                                    TextBlock.foreground Colors.link
                                    TextBlock.fontSize FontSizes.tiny
                                    TextBlock.textTrimming TextTrimming.CharacterEllipsis
                                    TextBlock.cursor (new Cursor(StandardCursorType.Hand))
                                    TextBlock.onPointerPressed (fun _ -> openUrlInBrowser url)
                                ]
                            ]
                        ]
                    )
                ]

            | Some PreviewNotAvailable | None -> plainLink url
        | Content.HashtagPart tag ->
            TextBlock.create [
                TextBlock.text $"#{tag}"
                TextBlock.foreground Colors.link
            ]
        | Content.MentionPart (authorId, _relays) ->
            let authorBytes = NostrService.authorIdToBytes authorId
            let displayName =
                profileCache
                |> Map.tryFind authorBytes
                |> Option.bind (fun p -> p.DisplayName |> Option.orElse p.Name)
                |> Option.defaultValue (
                    let npub = NostrService.formatAuthorId authorId
                    "@" + npub[..12] + "...")
            TextBlock.create [
                TextBlock.text (if displayName.StartsWith("@") then displayName else "@" + displayName)
                TextBlock.foreground Colors.link
                TextBlock.fontWeight FontWeight.SemiBold
            ]
        | Content.EventPart (eventId, _relays, _author) ->
            match eventCache |> Map.tryFind (EventId.toBytes eventId) with
            | Some quoted when canQuote ->
                contentParts quoted.Content
                |> renderParts profileCache eventCache urlPreviewCache false
                |> quotedNoteView profileCache quoted
                :> Types.IView
            | quoted ->
                let displayText =
                    quoted
                    |> Option.map (fun e ->
                        let preview = if e.Content.Length > 50 then e.Content.Substring(0, 47) + "..." else e.Content
                        $"📝 {preview}")
                    |> Option.defaultValue (
                        let noteId = Shareable.encodeNote eventId
                        "📝 " + noteId[..15] + "...")
                Border.create [
                    Border.background (SolidColorBrush(Color.FromArgb(30uy, 100uy, 100uy, 255uy)))
                    Border.cornerRadius (CornerRadius 4.0)
                    Border.padding (Thickness(6.0, 3.0))
                    Border.margin (Thickness(0.0, 2.0))
                    Border.child (
                        TextBlock.create [
                            TextBlock.text displayText
                            TextBlock.foreground Colors.link
                            TextBlock.textWrapping TextWrapping.Wrap
                            TextBlock.fontSize FontSizes.small
                        ]
                    )
                ]

    /// Draws the parts of a note: images in a row (with only blank text between them) become one
    /// gallery, and only the first links get a preview card.
    and private renderParts
        (profileCache: Map<byte[], UserProfile>)
        (eventCache: Map<byte[], FeedEvent>)
        (urlPreviewCache: Map<string, UrlPreview>)
        (canQuote: bool)
        (parts: Content.ContentPart list) : Types.IView list =
        let views = ResizeArray<Types.IView>()
        let images = ResizeArray<string>()
        let showImages () =
            match List.ofSeq images with
            | [] -> ()
            | [ url ] -> views.Add (singleImage url)
            | urls -> views.Add (imageGallery urls)
            images.Clear()
        let mutable cardUrls = previewCardUrls parts
        for part in parts do
            match part with
            | Content.ImagePart url -> images.Add url
            | Content.TextPart text when images.Count > 0 && System.String.IsNullOrWhiteSpace text -> ()
            | Content.UrlPart url when not (List.contains url cardUrls) ->
                showImages ()
                views.Add (plainLink url)
            | Content.UrlPart url ->
                showImages ()
                cardUrls <- cardUrls |> List.filter ((<>) url)
                views.Add (renderContentPart profileCache eventCache urlPreviewCache canQuote part)
            | part ->
                showImages ()
                views.Add (renderContentPart profileCache eventCache urlPreviewCache canQuote part)
        showImages ()
        List.ofSeq views

    let private renderContent
        (profileCache: Map<byte[], UserProfile>)
        (eventCache: Map<byte[], FeedEvent>)
        (urlPreviewCache: Map<string, UrlPreview>)
        (content: string) : Types.IView =
        match renderParts profileCache eventCache urlPreviewCache true (contentParts content) with
        | [ single ] -> single
        | views ->
            StackPanel.create [
                StackPanel.orientation Orientation.Vertical
                StackPanel.spacing 4.0
                StackPanel.children views
            ]

    // Dialog state for showing event or author info
    type DialogState =
        | NoDialog
        | ShowingEventInfo of FeedEvent
        | ShowingAuthorInfo of AuthorId * UserProfile option * IsFollowed: bool

    type Model = {
        Events: FeedEvent list
        // Notes that arrived while the feed was scrolled down. Adding them above the notes on
        // screen would make those jump, so they wait until the feed is back at the top.
        HeldEvents: FeedEvent list
        IsAtTop: bool
        // Each increment scrolls the feed to the top
        ScrollToTopRequests: int
        EventCache: Map<byte[], FeedEvent>
        ProfileCache: Map<byte[], UserProfile>
        UrlPreviewCache: Map<string, UrlPreview>
        FollowedAuthors: Set<byte[]>  // Track followed status separately
        CurrentDialog: DialogState
    }

    type Msg =
        | EventReceived of FeedEvent
        | ProfileUpdated of byte[] * UserProfile
        | EventsCached of FeedEvent list
        | Clear
        // Context menu actions
        | ViewThread of FeedEvent
        | ViewAuthor of FeedEvent
        | ViewEventInfo of FeedEvent
        | SubscribeToAuthor of AuthorId
        | CloseDialog
        // Profile follow status update
        | AuthorFollowed of AuthorId
        | AuthorUnfollowed of AuthorId
        // URL preview
        | UrlPreviewReceivedFull of url: string * preview: UrlPreview
        // Scrolling
        | AtTopChanged of atTop: bool
        | ShowNewNotes

    type ExternalMsg =
        | NoOp
        | RequestProfile of AuthorId
        | RequestEvents of EventId list
        | SubscribeAuthor of AuthorId
        | RequestUrlPreview of string
        | Batch of ExternalMsg list

    let init () = {
        Events = []
        HeldEvents = []
        IsAtTop = true
        ScrollToTopRequests = 0
        EventCache = Map.empty
        ProfileCache = Map.empty
        UrlPreviewCache = Map.empty
        FollowedAuthors = Set.empty
        CurrentDialog = NoDialog
    }

    // Adds a note to a list sorted newest first, replacing an earlier copy of it
    let private insertNote (event: FeedEvent) (events: FeedEvent list) =
        let eventBytes = EventId.toBytes event.Id
        event :: (events |> List.filter (fun e -> EventId.toBytes e.Id <> eventBytes))
        |> List.sortByDescending _.CreatedAt

    let private showHeldNotes (model: Model) =
        { model with
            Events = model.HeldEvents @ model.Events |> List.sortByDescending _.CreatedAt
            HeldEvents = [] }

    let update (msg: Msg) (model: Model) : Model * ExternalMsg =
        match msg with
        | EventReceived event ->
            let authorBytes = NostrService.authorIdToBytes event.Author
            let eventBytes = EventId.toBytes event.Id

            let authorName =
                model.ProfileCache
                |> Map.tryFind authorBytes
                |> Option.bind (fun p -> p.DisplayName |> Option.orElse p.Name)

            // Check if we already have this event and merge relay sources
            let existingEvent = model.EventCache |> Map.tryFind eventBytes
            let mergedRelays =
                match existingEvent with
                | Some existing ->
                    (existing.Relays @ event.Relays) |> List.distinct
                | None ->
                    event.Relays

            let eventWithAuthor = { event with AuthorName = authorName; Relays = mergedRelays }

            // A note already shown is updated in place. Other notes are held while the feed is
            // scrolled down, and shown once it is back at the top.
            let isShown = model.Events |> List.exists (fun e -> EventId.toBytes e.Id = eventBytes)
            let updatedEvents, updatedHeldEvents =
                if isShown || model.IsAtTop then insertNote eventWithAuthor model.Events, model.HeldEvents
                else model.Events, insertNote eventWithAuthor model.HeldEvents

            let updatedEventCache = model.EventCache |> Map.add eventBytes eventWithAuthor

            let needsProfile =
                model.ProfileCache |> Map.containsKey authorBytes |> not

            // Links the note shows a card for get one preview request each, the first time they are seen
            let newPreviewUrls =
                previewCardUrls (contentParts event.Content)
                |> List.filter (fun url -> not (model.UrlPreviewCache.ContainsKey url))
            let updatedPreviewCache =
                newPreviewUrls |> List.fold (fun cache url -> Map.add url PreviewPending cache) model.UrlPreviewCache

            let externalMsg =
                match [ if needsProfile then yield RequestProfile event.Author
                        for url in newPreviewUrls do yield RequestUrlPreview url ] with
                | [] -> NoOp
                | [ single ] -> single
                | many -> Batch many

            { model with
                Events = updatedEvents
                HeldEvents = updatedHeldEvents
                EventCache = updatedEventCache
                UrlPreviewCache = updatedPreviewCache }, externalMsg

        | ProfileUpdated (authorBytes, profile) ->
            let authorHex = NostrService.formatAuthorId profile.AuthorId
            // Preserve existing PictureData if the incoming profile doesn't have any
            let existingPictureData =
                model.ProfileCache
                |> Map.tryFind authorBytes
                |> Option.bind (fun p -> p.PictureData)
            let profileWithData =
                match profile.PictureData, existingPictureData with
                | None, Some existingBytes -> { profile with PictureData = Some existingBytes }
                | _ -> profile
            printfn "[TRACE-FEED] ProfileUpdated %s: PictureData=%s, Picture=%s"
                (authorHex.[..15])
                (if profileWithData.PictureData.IsSome then $"{profileWithData.PictureData.Value.Length} bytes" else "None")
                (if profileWithData.Picture.IsSome then "yes" else "no")
            let updatedCache = model.ProfileCache |> Map.add authorBytes profileWithData
            let withAuthorName =
                List.map (fun (e: FeedEvent) ->
                    if NostrService.authorIdToBytes e.Author = authorBytes then
                        { e with AuthorName = profile.DisplayName |> Option.orElse profile.Name }
                    else e)
            { model with
                ProfileCache = updatedCache
                Events = withAuthorName model.Events
                HeldEvents = withAuthorName model.HeldEvents }, NoOp

        | EventsCached events ->
            let updatedCache =
                events
                |> List.fold (fun cache e ->
                    Map.add (EventId.toBytes e.Id) e cache
                ) model.EventCache
            { model with EventCache = updatedCache }, NoOp

        | Clear ->
            { model with Events = []; HeldEvents = [] }, NoOp

        | ViewThread _event ->
            // TODO: Implement thread view navigation
            model, NoOp

        | ViewAuthor event ->
            let authorBytes = NostrService.authorIdToBytes event.Author
            let profile = model.ProfileCache |> Map.tryFind authorBytes
            let isFollowed = model.FollowedAuthors |> Set.contains authorBytes
            { model with CurrentDialog = ShowingAuthorInfo (event.Author, profile, isFollowed) }, NoOp

        | ViewEventInfo event ->
            { model with CurrentDialog = ShowingEventInfo event }, NoOp

        | SubscribeToAuthor author ->
            { model with CurrentDialog = NoDialog }, SubscribeAuthor author

        | CloseDialog ->
            { model with CurrentDialog = NoDialog }, NoOp

        | AuthorFollowed author ->
            let authorBytes = NostrService.authorIdToBytes author
            // Add to FollowedAuthors set
            let updatedFollowed = model.FollowedAuthors |> Set.add authorBytes
            // Also update the dialog if it's showing this author
            let updatedDialog =
                match model.CurrentDialog with
                | ShowingAuthorInfo (dialogAuthor, profile, _) when NostrService.authorIdToBytes dialogAuthor = authorBytes ->
                    ShowingAuthorInfo (dialogAuthor, profile, true)
                | other -> other
            { model with FollowedAuthors = updatedFollowed; CurrentDialog = updatedDialog }, NoOp

        | AuthorUnfollowed author ->
            let authorBytes = NostrService.authorIdToBytes author
            // Remove from FollowedAuthors set
            let updatedFollowed = model.FollowedAuthors |> Set.remove authorBytes
            // Also update the dialog if it's showing this author
            let updatedDialog =
                match model.CurrentDialog with
                | ShowingAuthorInfo (dialogAuthor, profile, _) when NostrService.authorIdToBytes dialogAuthor = authorBytes ->
                    ShowingAuthorInfo (dialogAuthor, profile, false)
                | other -> other
            { model with FollowedAuthors = updatedFollowed; CurrentDialog = updatedDialog }, NoOp

        | UrlPreviewReceivedFull (url, preview) ->
            let updatedCache = model.UrlPreviewCache |> Map.add url preview
            { model with UrlPreviewCache = updatedCache }, NoOp

        | AtTopChanged true ->
            showHeldNotes { model with IsAtTop = true }, NoOp

        | AtTopChanged false ->
            { model with IsAtTop = false }, NoOp

        | ShowNewNotes ->
            // Shown at once; the scroll to the top that comes with them keeps them in view
            showHeldNotes { model with IsAtTop = true; ScrollToTopRequests = model.ScrollToTopRequests + 1 }, NoOp

    // Context menu for each event
    let private eventContextMenu (event: FeedEvent) dispatch =
        ContextMenu.create [
            ContextMenu.viewItems [
                MenuItem.create [
                    MenuItem.header "View Thread"
                    MenuItem.onClick (fun _ -> dispatch (ViewThread event))
                ]
                MenuItem.create [
                    MenuItem.header "View Author"
                    MenuItem.onClick (fun _ -> dispatch (ViewAuthor event))
                ]
                MenuItem.create [
                    MenuItem.header "Info"
                    MenuItem.onClick (fun _ -> dispatch (ViewEventInfo event))
                ]
            ]
        ]

    // Dialog for showing event info
    let private eventInfoDialog (event: FeedEvent) dispatch =
        let noteId = Shareable.encodeNote event.Id
        let neventId = Shareable.encodeNevent (event.Id, event.Relays, Some event.Author, Some event.Kind)
        let npub = NostrService.formatAuthorId event.Author
        let kindValue = int event.Kind
        let kindName = event.Kind.ToString()

        Border.create [
            Border.background (SolidColorBrush(Color.FromArgb(220uy, 30uy, 30uy, 35uy)))
            Border.padding (Thickness 20.0)
            Border.cornerRadius (CornerRadius 10.0)
            Border.child (
                StackPanel.create [
                    StackPanel.orientation Orientation.Vertical
                    StackPanel.spacing 15.0
                    StackPanel.width 500.0
                    StackPanel.children [
                        // Header
                        DockPanel.create [
                            DockPanel.children [
                                TextBlock.create (Attrs.subheading @ [
                                    TextBlock.dock Dock.Left
                                    TextBlock.text "Event Info"
                                ])
                                Button.create [
                                    Button.dock Dock.Right
                                    Button.content "X"
                                    Button.padding (Thickness(8.0, 4.0))
                                    Button.onClick (fun _ -> dispatch CloseDialog)
                                ]
                            ]
                        ]

                        // Kind
                        StackPanel.create [
                            StackPanel.orientation Orientation.Vertical
                            StackPanel.spacing 3.0
                            StackPanel.children [
                                TextBlock.create (Attrs.caption @ [
                                    TextBlock.text "Kind"
                                ])
                                TextBlock.create [
                                    TextBlock.text $"{kindName} ({kindValue})"
                                    TextBlock.textWrapping TextWrapping.Wrap
                                ]
                            ]
                        ]

                        // Event ID (note1...)
                        StackPanel.create [
                            StackPanel.orientation Orientation.Vertical
                            StackPanel.spacing 3.0
                            StackPanel.children [
                                TextBlock.create (Attrs.caption @ [
                                    TextBlock.text "Event ID (note)"
                                ])
                                SelectableTextBlock.create [
                                    SelectableTextBlock.text noteId
                                    SelectableTextBlock.textWrapping TextWrapping.Wrap
                                    SelectableTextBlock.fontSize FontSizes.small
                                    SelectableTextBlock.fontFamily (FontFamily("Consolas, monospace"))
                                ]
                            ]
                        ]

                        // NIP-19 Pointer (nevent1...)
                        StackPanel.create [
                            StackPanel.orientation Orientation.Vertical
                            StackPanel.spacing 3.0
                            StackPanel.children [
                                TextBlock.create (Attrs.caption @ [
                                    TextBlock.text "NIP-19 Pointer (nevent)"
                                ])
                                SelectableTextBlock.create [
                                    SelectableTextBlock.text neventId
                                    SelectableTextBlock.textWrapping TextWrapping.Wrap
                                    SelectableTextBlock.fontSize FontSizes.small
                                    SelectableTextBlock.fontFamily (FontFamily("Consolas, monospace"))
                                ]
                            ]
                        ]

                        // Author npub with button
                        StackPanel.create [
                            StackPanel.orientation Orientation.Vertical
                            StackPanel.spacing 3.0
                            StackPanel.children [
                                TextBlock.create (Attrs.caption @ [
                                    TextBlock.text "Author"
                                ])
                                DockPanel.create [
                                    DockPanel.children [
                                        Button.create [
                                            Button.dock Dock.Right
                                            Button.content "View"
                                            Button.padding (Thickness(8.0, 4.0))
                                            Button.margin (Thickness(10.0, 0.0, 0.0, 0.0))
                                            Button.onClick (fun _ -> dispatch (ViewAuthor event))
                                        ]
                                        SelectableTextBlock.create [
                                            SelectableTextBlock.text npub
                                            SelectableTextBlock.textWrapping TextWrapping.Wrap
                                            SelectableTextBlock.fontSize FontSizes.small
                                            SelectableTextBlock.fontFamily (FontFamily("Consolas, monospace"))
                                            SelectableTextBlock.verticalAlignment VerticalAlignment.Center
                                        ]
                                    ]
                                ]
                            ]
                        ]

                        // Created At
                        StackPanel.create [
                            StackPanel.orientation Orientation.Vertical
                            StackPanel.spacing 3.0
                            StackPanel.children [
                                TextBlock.create (Attrs.caption @ [
                                    TextBlock.text "Created At"
                                ])
                                TextBlock.create [
                                    TextBlock.text (event.CreatedAt.ToString("yyyy-MM-dd HH:mm:ss UTC"))
                                ]
                            ]
                        ]

                        // Relays
                        StackPanel.create [
                            StackPanel.orientation Orientation.Vertical
                            StackPanel.spacing 3.0
                            StackPanel.children [
                                TextBlock.create (Attrs.caption @ [
                                    TextBlock.text $"Relays ({event.Relays.Length})"
                                ])
                                StackPanel.create [
                                    StackPanel.orientation Orientation.Vertical
                                    StackPanel.spacing 2.0
                                    StackPanel.children [
                                        for relay in event.Relays do
                                            TextBlock.create [
                                                TextBlock.text relay
                                                TextBlock.fontSize FontSizes.small
                                                TextBlock.foreground Colors.link
                                            ]
                                    ]
                                ]
                            ]
                        ]

                        // Content
                        StackPanel.create [
                            StackPanel.orientation Orientation.Vertical
                            StackPanel.spacing 3.0
                            StackPanel.children [
                                TextBlock.create (Attrs.caption @ [
                                    TextBlock.text "Content"
                                ])
                                ScrollViewer.create [
                                    ScrollViewer.maxHeight 100.0
                                    ScrollViewer.content (
                                        SelectableTextBlock.create [
                                            SelectableTextBlock.text event.Content
                                            SelectableTextBlock.textWrapping TextWrapping.Wrap
                                            SelectableTextBlock.fontSize FontSizes.small
                                        ]
                                    )
                                ]
                            ]
                        ]

                        // Raw JSON
                        StackPanel.create [
                            StackPanel.orientation Orientation.Vertical
                            StackPanel.spacing 3.0
                            StackPanel.children [
                                TextBlock.create (Attrs.caption @ [
                                    TextBlock.text "JSON"
                                ])
                                ScrollViewer.create [
                                    ScrollViewer.maxHeight 150.0
                                    ScrollViewer.content (
                                        SelectableTextBlock.create [
                                            SelectableTextBlock.text event.RawJson
                                            SelectableTextBlock.textWrapping TextWrapping.NoWrap
                                            SelectableTextBlock.fontSize FontSizes.small
                                            SelectableTextBlock.fontFamily (FontFamily("Consolas, monospace"))
                                        ]
                                    )
                                ]
                            ]
                        ]
                    ]
                ]
            )
        ]

    // Dialog for showing author info
    let private authorInfoDialog (author: AuthorId) (profile: UserProfile option) (isFollowed: bool) dispatch =
        let npub = NostrService.formatAuthorId author

        Border.create [
            Border.background (SolidColorBrush(Color.FromArgb(220uy, 30uy, 30uy, 35uy)))
            Border.padding (Thickness 20.0)
            Border.cornerRadius (CornerRadius 10.0)
            Border.child (
                StackPanel.create [
                    StackPanel.orientation Orientation.Vertical
                    StackPanel.spacing 15.0
                    StackPanel.width 450.0
                    StackPanel.children [
                        // Header
                        DockPanel.create [
                            DockPanel.children [
                                TextBlock.create (Attrs.subheading @ [
                                    TextBlock.dock Dock.Left
                                    TextBlock.text "Author Info"
                                ])
                                Button.create [
                                    Button.dock Dock.Right
                                    Button.content "X"
                                    Button.padding (Thickness(8.0, 4.0))
                                    Button.onClick (fun _ -> dispatch CloseDialog)
                                ]
                            ]
                        ]

                        // Profile Picture
                        let hasPicture = profile |> Option.map (fun p -> p.PictureData.IsSome || p.Picture.IsSome) |> Option.defaultValue false
                        if hasPicture then
                            Border.create [
                                Border.width 80.0
                                Border.height 80.0
                                Border.cornerRadius (CornerRadius 40.0)
                                Border.clipToBounds true
                                Border.horizontalAlignment HorizontalAlignment.Center
                                Border.child (profileImage profile 80.0 80.0 Stretch.UniformToFill)
                            ]
                        else
                            let authorBytes = NostrService.authorIdToBytes author
                            Border.create [
                                Border.width 80.0
                                Border.height 80.0
                                Border.cornerRadius (CornerRadius 40.0)
                                Border.background (Colors.avatarFromBytes authorBytes)
                                Border.horizontalAlignment HorizontalAlignment.Center
                                Border.child (
                                    TextBlock.create [
                                        TextBlock.horizontalAlignment HorizontalAlignment.Center
                                        TextBlock.verticalAlignment VerticalAlignment.Center
                                        TextBlock.foreground Colors.buttonText
                                        TextBlock.fontWeight FontWeight.Bold
                                        TextBlock.fontSize 32.0
                                        TextBlock.text (
                                            profile
                                            |> Option.bind (fun p -> p.DisplayName |> Option.orElse p.Name)
                                            |> Option.map (fun n -> if n.Length > 0 then n.[0..0].ToUpper() else "?")
                                            |> Option.defaultValue "?"
                                        )
                                    ]
                                )
                            ]

                        // Display Name
                        match profile |> Option.bind (fun p -> p.DisplayName |> Option.orElse p.Name) with
                        | Some name ->
                            StackPanel.create [
                                StackPanel.orientation Orientation.Vertical
                                StackPanel.spacing 3.0
                                StackPanel.children [
                                    TextBlock.create (Attrs.caption @ [
                                        TextBlock.text "Name"
                                    ])
                                    TextBlock.create [
                                        TextBlock.text name
                                        TextBlock.fontSize FontSizes.medium
                                        TextBlock.fontWeight FontWeight.SemiBold
                                    ]
                                ]
                            ]
                        | None -> ()

                        // NIP-05
                        match profile |> Option.bind _.Nip05 with
                        | Some nip05 ->
                            StackPanel.create [
                                StackPanel.orientation Orientation.Vertical
                                StackPanel.spacing 3.0
                                StackPanel.children [
                                    TextBlock.create (Attrs.caption @ [
                                        TextBlock.text "NIP-05"
                                    ])
                                    TextBlock.create [
                                        TextBlock.text nip05
                                        TextBlock.foreground Colors.link
                                    ]
                                ]
                            ]
                        | None -> ()

                        // NPub
                        StackPanel.create [
                            StackPanel.orientation Orientation.Vertical
                            StackPanel.spacing 3.0
                            StackPanel.children [
                                TextBlock.create (Attrs.caption @ [
                                    TextBlock.text "Public Key (npub)"
                                ])
                                SelectableTextBlock.create [
                                    SelectableTextBlock.text npub
                                    SelectableTextBlock.textWrapping TextWrapping.Wrap
                                    SelectableTextBlock.fontSize FontSizes.small
                                    SelectableTextBlock.fontFamily (FontFamily("Consolas, monospace"))
                                ]
                            ]
                        ]

                        // About
                        match profile |> Option.bind (fun p -> p.About) with
                        | Some about when not (System.String.IsNullOrWhiteSpace about) ->
                            StackPanel.create [
                                StackPanel.orientation Orientation.Vertical
                                StackPanel.spacing 3.0
                                StackPanel.children [
                                    TextBlock.create (Attrs.caption @ [
                                        TextBlock.text "About"
                                    ])
                                    ScrollViewer.create [
                                        ScrollViewer.maxHeight 100.0
                                        ScrollViewer.content (
                                            TextBlock.create [
                                                TextBlock.text about
                                                TextBlock.textWrapping TextWrapping.Wrap
                                            ]
                                        )
                                    ]
                                ]
                            ]
                        | _ -> ()

                        // Subscribe button
                        Button.create (Attrs.primaryButton @ [
                            Button.content (if isFollowed then "Already Following" else "Subscribe")
                            Button.horizontalAlignment HorizontalAlignment.Stretch
                            Button.padding (Thickness(12.0, 8.0))
                            Button.isEnabled (not isFollowed)
                            Button.onClick (fun _ -> dispatch (SubscribeToAuthor author))
                        ])
                    ]
                ]
            )
        ]

    let private buildThreadedFeed (events: FeedEvent list) =
        let childrenMap =
            events
            |> List.choose (fun e ->
                e.ReplyTo |> Option.map (fun parentId -> EventId.toBytes parentId, e))
            |> List.groupBy fst
            |> List.map (fun (parentId, children) -> parentId, children |> List.map snd)
            |> Map.ofList

        let eventIds = events |> List.map (fun e -> EventId.toBytes e.Id) |> Set.ofList

        let rootEvents =
            events
            |> List.filter (fun e ->
                match e.ReplyTo with
                | None -> true
                | Some parentId -> not (Set.contains (EventId.toBytes parentId) eventIds))
            |> List.sortByDescending (fun e -> e.CreatedAt)

        let rec flatten depth (event: FeedEvent) : (int * FeedEvent) list =
            let eventBytes = EventId.toBytes event.Id
            let children =
                childrenMap
                |> Map.tryFind eventBytes
                |> Option.defaultValue []
                |> List.sortBy (fun e -> e.CreatedAt)
            (depth, event) :: (children |> List.collect (flatten (depth + 1)))

        rootEvents |> List.collect (flatten 0)

    /// Everything one note of the feed shows. The feed list redraws a note only when its row
    /// changes, so the row holds the parts of the caches that the note shows.
    type private FeedRow = {
        Key: string
        Depth: int
        Event: FeedEvent
        ReplyTo: FeedEvent option
        Author: UserProfile option
        // Profiles of the people the content mentions, notes it quotes, previews of its links
        Profiles: Map<byte[], UserProfile>
        Events: Map<byte[], FeedEvent>
        Previews: Map<string, UrlPreview>
    }

    let private feedRow (store: DomainStore) (model: Model) (depth: int) (event: FeedEvent) =
        let entries (cache: Map<'key, 'value>) (keys: 'key list) =
            keys
            |> List.choose (fun key -> cache |> Map.tryFind key |> Option.map (fun value -> key, value))
            |> Map.ofList
        // Profile from DomainStore, falling back to legacy cache
        let profileOf (author: AuthorId) =
            DomainStore.getCachedProfile author store
            |> Option.map (fun cached ->
                // Convert CachedProfile to UserProfile for legacy view code
                { UserProfile.AuthorId = cached.Profile.AuthorId
                  Name = cached.Profile.Name
                  DisplayName = cached.Profile.DisplayName
                  About = cached.Profile.About
                  Picture = cached.Profile.Picture
                  PictureData = cached.PictureData
                  Nip05 = cached.Profile.Nip05 })
            |> Option.orElse (model.ProfileCache |> Map.tryFind (NostrService.authorIdToBytes author))

        // The notes this one quotes are drawn inside it, so the row also carries what they show
        let quotedNotes =
            contentParts event.Content
            |> List.choose (function
                | Content.EventPart (eventId, _, _) -> model.EventCache |> Map.tryFind (EventId.toBytes eventId)
                | _ -> None)
        let parts = contentParts event.Content @ (quotedNotes |> List.collect (fun quoted -> contentParts quoted.Content))
        let mentioned =
            parts
            |> List.choose (function Content.MentionPart (author, _) -> Some (NostrService.authorIdToBytes author) | _ -> None)
            |> entries model.ProfileCache

        { Key = System.Convert.ToHexString(EventId.toBytes event.Id)
          Depth = depth
          Event = event
          ReplyTo = event.ReplyTo |> Option.bind (fun replyToId -> model.EventCache |> Map.tryFind (EventId.toBytes replyToId))
          Author = profileOf event.Author
          Profiles =
            quotedNotes
            |> List.fold (fun profiles quoted ->
                match profileOf quoted.Author with
                | Some profile -> profiles |> Map.add (NostrService.authorIdToBytes quoted.Author) profile
                | None -> profiles) mentioned
          Events =
            parts
            |> List.choose (function Content.EventPart (eventId, _, _) -> Some (EventId.toBytes eventId) | _ -> None)
            |> entries model.EventCache
          Previews =
            parts
            |> List.choose (function Content.UrlPart url -> Some url | _ -> None)
            |> entries model.UrlPreviewCache }

    // Rows are rebuilt on every render, so their parts are compared by reference first.
    // Profile pictures are compared by reference only: comparing their bytes is too slow.
    let private sameEvent (a: FeedEvent) (b: FeedEvent) = obj.ReferenceEquals(a, b) || a = b

    let private sameProfile (a: UserProfile) (b: UserProfile) =
        obj.ReferenceEquals(a, b)
        || ({ a with PictureData = None } = { b with PictureData = None }
            && match a.PictureData, b.PictureData with
               | Some x, Some y -> obj.ReferenceEquals(x, y)
               | None, None -> true
               | _ -> false)

    let private sameOption same (a: 'value option) (b: 'value option) =
        match a, b with
        | Some x, Some y -> same x y
        | None, None -> true
        | _ -> false

    let private sameEntries same (a: Map<'key, 'value>) (b: Map<'key, 'value>) =
        a.Count = b.Count
        && a |> Map.forall (fun key value -> b |> Map.tryFind key |> Option.exists (same value))

    let private sameRow (a: FeedRow) (b: FeedRow) =
        a.Depth = b.Depth
        && sameEvent a.Event b.Event
        && sameOption sameEvent a.ReplyTo b.ReplyTo
        && sameOption sameProfile a.Author b.Author
        && sameEntries sameProfile a.Profiles b.Profiles
        && sameEntries sameEvent a.Events b.Events
        && sameEntries (=) a.Previews b.Previews

    // Takes only dispatch besides the row: the feed list keeps this view from its first render
    let private feedRowView dispatch (row: FeedRow) =
        let event = row.Event
        let depth = row.Depth
        let isReply = depth > 0
        let leftMargin = float depth * Dimensions.replyIndent
        let replyToInfo = row.ReplyTo
        let authorBytes = NostrService.authorIdToBytes event.Author
        let authorProfile = row.Author

        Border.create (Attrs.feedEvent isReply @ [
            Border.margin (Spacing.leftOnly leftMargin)
            Border.contextMenu (eventContextMenu event dispatch)
            Border.child (
                DockPanel.create [
                    DockPanel.children [
                        Border.create (Attrs.avatar @ [
                            Border.dock Dock.Left
                            Border.background (
                                let hasPicture = authorProfile |> Option.map (fun p -> p.PictureData.IsSome || p.Picture.IsSome) |> Option.defaultValue false
                                if hasPicture then Brushes.Transparent :> IBrush
                                else Colors.avatarFromBytes authorBytes
                            )
                            Border.margin (Thickness(0.0, 0.0, 10.0, 0.0))
                            Border.clipToBounds true
                            Border.child (
                                let hasPicture = authorProfile |> Option.map (fun p -> p.PictureData.IsSome || p.Picture.IsSome) |> Option.defaultValue false
                                if hasPicture then
                                    profileImage authorProfile Dimensions.avatarSize Dimensions.avatarSize Stretch.UniformToFill
                                    :> Types.IView
                                else
                                    TextBlock.create (Attrs.avatarText @ [
                                        TextBlock.text (
                                            event.AuthorName
                                            |> Option.map (fun n -> if n.Length > 0 then n.[0..0].ToUpper() else "?")
                                            |> Option.defaultValue "?"
                                        )
                                    ])
                            )
                        ])
                        StackPanel.create [
                            StackPanel.orientation Orientation.Vertical
                            StackPanel.spacing 5.0
                            StackPanel.children [
                                if isReply then
                                    StackPanel.create [
                                        StackPanel.orientation Orientation.Horizontal
                                        StackPanel.spacing 5.0
                                        StackPanel.margin (Spacing.bottom 5.0)
                                        StackPanel.children [
                                            TextBlock.create (Attrs.tinyText @ [
                                                TextBlock.text "↳ replying to"
                                            ])
                                            TextBlock.create [
                                                TextBlock.fontSize FontSizes.tiny
                                                TextBlock.foreground Colors.link
                                                TextBlock.text (
                                                    match replyToInfo with
                                                    | Some parentEvent ->
                                                        parentEvent.AuthorName
                                                        |> Option.defaultValue (
                                                            let npub = NostrService.formatAuthorId parentEvent.Author
                                                            npub[..12] + "...")
                                                    | None -> "..."
                                                )
                                            ]
                                        ]
                                    ]
                                DockPanel.create [
                                    DockPanel.children [
                                        TextBlock.create [
                                            TextBlock.dock Dock.Left
                                            TextBlock.fontWeight FontWeight.SemiBold
                                            TextBlock.text (
                                                event.AuthorName
                                                |> Option.defaultValue (
                                                    let npub = NostrService.formatAuthorId event.Author
                                                    npub[..15] + "..."
                                                )
                                            )
                                        ]
                                        TextBlock.create (Attrs.tinyText @ [
                                            TextBlock.dock Dock.Right
                                            TextBlock.text (event.CreatedAt.ToString("MMM dd, HH:mm"))
                                        ])
                                    ]
                                ]
                                renderContent row.Profiles row.Events row.Previews event.Content
                            ]
                        ]
                    ]
                ]
            )
        ])

    // Below this offset the feed counts as being at the top
    let private topMargin = 4.0

    // Scrolls the feed to the top whenever `request` changes
    let private scrollToTopOn (request: int) : Types.IAttr<ScrollViewer> =
        Builder.AttrBuilder<ScrollViewer>.CreateProperty<int>(
            "Feed.scrollToTop",
            request,
            ValueNone,
            ValueSome (fun (scroller: ScrollViewer, _) -> scroller.ScrollToHome()),
            ValueNone,
            fun () -> 0)

    let private newNotesBanner (count: int) dispatch =
        Button.create (Attrs.primaryButton @ [
            Button.horizontalAlignment HorizontalAlignment.Center
            Button.verticalAlignment VerticalAlignment.Top
            Button.margin (Thickness(0.0, 8.0, 0.0, 0.0))
            Button.padding (Thickness(14.0, 6.0))
            Button.cornerRadius (CornerRadius 16.0)
            Button.content (if count = 1 then "↑ 1 new note" else $"↑ {count} new notes")
            Button.onClick (fun _ -> dispatch ShowNewNotes)
        ])

    let view (store: DomainStore) (model: Model) dispatch =
        let rows =
            buildThreadedFeed model.Events
            |> List.map (fun (depth, event) -> feedRow store model depth event)

        let feedContent =
            ScrollViewer.create [
                ScrollViewer.verticalScrollBarVisibility ScrollBarVisibility.Auto
                // Re-subscribed when IsAtTop changes, so it only reports a change
                ScrollViewer.onScrollChanged (
                    (fun args ->
                        match args.Source with
                        | :? ScrollViewer as scroller ->
                            let atTop = scroller.Offset.Y < topMargin
                            if atTop <> model.IsAtTop then dispatch (AtTopChanged atTop)
                        | _ -> ()),
                    SubPatchOptions.OnChangeOf model.IsAtTop)
                scrollToTopOn model.ScrollToTopRequests
                ScrollViewer.content (VirtualList.create _.Key sameRow (feedRowView dispatch) rows)
            ]

        // Wrap in a Panel to support dialog overlay
        Panel.create [
            Panel.children [
                feedContent

                if not model.HeldEvents.IsEmpty then
                    newNotesBanner model.HeldEvents.Length dispatch

                // Dialog overlay
                match model.CurrentDialog with
                | NoDialog -> ()
                | ShowingEventInfo event ->
                    // Semi-transparent backdrop
                    Border.create [
                        Border.background (SolidColorBrush(Color.FromArgb(150uy, 0uy, 0uy, 0uy)))
                        Border.child (
                            Grid.create [
                                Grid.horizontalAlignment HorizontalAlignment.Center
                                Grid.verticalAlignment VerticalAlignment.Center
                                Grid.children [
                                    eventInfoDialog event dispatch
                                ]
                            ]
                        )
                    ]
                | ShowingAuthorInfo (author, profile, isFollowed) ->
                    Border.create [
                        Border.background (SolidColorBrush(Color.FromArgb(150uy, 0uy, 0uy, 0uy)))
                        Border.child (
                            Grid.create [
                                Grid.horizontalAlignment HorizontalAlignment.Center
                                Grid.verticalAlignment VerticalAlignment.Center
                                Grid.children [
                                    authorInfoDialog author profile isFollowed dispatch
                                ]
                            ]
                        )
                    ]
            ]
        ]
