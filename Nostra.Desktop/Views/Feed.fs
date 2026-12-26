namespace Nostra.Desktop

open System.Diagnostics
open System.IO
open Avalonia
open Avalonia.Controls
open Avalonia.Controls.Documents
open Avalonia.Controls.Primitives
open Avalonia.Controls.Shapes
open Avalonia.FuncUI
open Avalonia.FuncUI.DSL
open Avalonia.Input
open Avalonia.Layout
open Avalonia.Media
open Avalonia.Media.Imaging
open Avalonia.VisualTree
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
    let profileImage (profile: UserProfile option) (width: float) (height: float) (stretch: Stretch) =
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

    /// An image downloaded in the background, in a box of fixed height. The picture arrives after
    /// the note is drawn, each time the note scrolls into view: if the box took the picture's
    /// height, the note would grow then and the feed would jump. `source` is its URL, or says
    /// where the picture is kept on disk (see PictureSource).
    let private imageSlot (source: string) (height: float) (stretch: Stretch) =
        Image.create [
            Image.height height
            Image.stretch stretch
            Image.init (fun img -> ImageLoader.SetSource(img, source))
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
        Date: string option
        /// A picture of the post's first photo or video
        Media: string option
    }

    // URL preview state - must be defined before renderContentPart
    type UrlPreview =
        | PreviewPending
        | PreviewLoaded of PreviewData
        | TweetPreviewLoaded of TweetData
        | PreviewNotAvailable

    let openUrlInBrowser (url: string) =
        try
            let psi = ProcessStartInfo(url, UseShellExecute = true)
            Process.Start(psi) |> ignore
        with _ -> ()

    /// What clicks in a note's content do: a picture opens in the image viewer, with the note's
    /// other pictures, a video in the video player, a hashtag opens the notes tagged with it, and
    /// a mention its author's page, looked for on the relays the mention names too. `Key` names
    /// the note, so a control reused for another note gets its clicks. `Pictures` says which
    /// pictures the content shows, and `Media` what the note says of the files it links to.
    type private ContentClicks = {
        Key: string
        OpenPicture: string -> unit
        OpenVideo: string -> unit
        OpenHashtag: string -> unit
        OpenAuthor: AuthorId -> string list -> unit
        Pictures: PictureSettings
        Media: Map<string, Map<string, string>> }

    let private opensPicture (clicks: ContentClicks) (url: string) =
        Common.opensOnClick $"{clicks.Key} {url}" (fun () -> clicks.OpenPicture url)

    // Parsed content of each note, kept while its content string is alive: its Markdown blocks,
    // and the content parts in them
    let private parsedContent =
        System.Runtime.CompilerServices.ConditionalWeakTable<string, Markdown.Block list * Content.ContentPart list>()

    let private parsed (content: string) =
        parsedContent.GetValue(content, fun content ->
            let blocks = Markdown.parse content
            blocks, Markdown.parts blocks)

    let private contentBlocks (content: string) = fst (parsed content)

    let private contentParts (content: string) = snd (parsed content)

    // A note's first links get a preview card, the others are shown as plain links:
    // a card per link made notes with many links thousands of pixels tall.
    let private maxPreviewCards = 2

    let private previewCardUrls (parts: Content.ContentPart list) =
        parts
        |> List.choose (function Content.UrlPart url -> Some url | _ -> None)
        |> List.distinct
        |> List.truncate maxPreviewCards

    /// The links of a note's content that get a preview card
    let previewUrlsOf (content: string) = previewCardUrls (snd (parsed content))

    let private plainLink (url: string) =
        TextBlock.create [
            TextBlock.text url
            TextBlock.foreground Colors.link
            TextBlock.textWrapping TextWrapping.Wrap
            TextBlock.fontSize FontSizes.small
            TextBlock.cursor (new Cursor(StandardCursorType.Hand))
            TextBlock.onPointerPressed (fun e -> e.Handled <- true; openUrlInBrowser url)
        ]

    /// What the control of a note's picture is given to load
    let private notePicture (click: ContentClicks) (url: string) =
        PictureSource.ofChoice click.Pictures.NotePictures PictureCache.notes url

    /// What the control of a link preview's picture is given to load
    let private previewPicture (click: ContentClicks) (url: string) =
        PictureSource.ofChoice click.Pictures.LinkPreviewPictures PictureCache.previews url

    let private singleImage (click: ContentClicks) (url: string) =
        Border.create (opensPicture click url @ [
            Border.margin (Thickness(0.0, 8.0))
            Border.cornerRadius (CornerRadius 8.0)
            Border.clipToBounds true
            ToolTip.tip "Click to see it larger"
            Border.child (imageSlot (notePicture click url) 300.0 Stretch.Uniform)
        ])

    // Several images in a row are shown as a grid of thumbnails of fixed size, instead of one
    // under the other: a note with nine images was over 3000 pixels tall.
    let private maxGalleryImages = 9

    let private imageGallery (click: ContentClicks) (urls: string list) =
        let columns, cellHeight = if urls.Length = 2 then 2, 200.0 else 3, 140.0
        let shown = urls |> List.truncate maxGalleryImages
        let hidden = urls.Length - shown.Length
        UniformGrid.create [
            UniformGrid.columns columns
            UniformGrid.margin (Thickness(0.0, 6.0))
            UniformGrid.children [
                for index, url in List.indexed shown do
                    Border.create (opensPicture click url @ [
                        Border.height cellHeight
                        Border.margin (Thickness 2.0)
                        Border.cornerRadius (CornerRadius 6.0)
                        Border.clipToBounds true
                        Border.background (SolidColorBrush(Color.FromArgb(30uy, 100uy, 100uy, 120uy)))
                        ToolTip.tip "Click to see it larger"
                        Border.child (
                            Panel.create [
                                Panel.children [
                                    imageSlot (notePicture click url) cellHeight Stretch.UniformToFill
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
                    ])
            ]
        ]

    // A triangle pointing right, in a box of 16 by 16
    let private playTriangle = lazy (Geometry.Parse "M 4.5,2.5 L 13.5,8 L 4.5,13.5 Z")

    /// What a video's card shows of it: the picture the note gives of it (its imeta's "image"
    /// or "thumb"), or else a frame near its start, which libvlc takes; none when note pictures
    /// are not displayed, as taking a frame downloads the start of the video
    let private videoPicture (click: ContentClicks) (url: string) =
        match click.Pictures.NotePictures with
        | DoNotDisplay -> None
        | choice ->
            match click.Media |> Map.tryFind url |> Option.bind Content.previewOf with
            | Some picture -> Some (notePicture click picture)
            | None -> Some (PictureSource.videoFrame choice url)

    /// A video of a note: a card with its picture, a play button and the file's site and name,
    /// which opens the video player. Without a picture the card is dark.
    let private videoCard (click: ContentClicks) (url: string) =
        let name, site =
            match System.Uri.TryCreate(url, System.UriKind.Absolute) with
            | true, uri -> System.Uri.UnescapeDataString(Array.last uri.Segments), uri.Host
            | _ -> url, ""
        Border.create (Common.opensOnClick $"{click.Key} {url}" (fun () -> click.OpenVideo url) @ [
            Border.margin (Thickness(0.0, 8.0))
            Border.height 200.0
            Border.cornerRadius (CornerRadius 8.0)
            Border.clipToBounds true
            Border.background (SolidColorBrush(Color.FromRgb(16uy, 17uy, 19uy)))
            ToolTip.tip "Click to play the video"
            Border.child (
                Grid.create [
                    Grid.children [
                        // Whole, between bars, as a player shows it: filling the card would cut
                        // off most of a portrait video
                        match videoPicture click url with
                        | Some source -> (imageSlot source 200.0 Stretch.Uniform |> View.withKey source) :> Types.IView
                        | None -> Panel.create [] :> Types.IView
                        Border.create [
                            Border.verticalAlignment VerticalAlignment.Bottom
                            Border.background (SolidColorBrush(Color.FromArgb(150uy, 0uy, 0uy, 0uy)))
                            Border.padding (Thickness(12.0, 6.0))
                            Border.child (
                                TextBlock.create [
                                    TextBlock.text (if site = "" then name else $"{site} · {name}")
                                    TextBlock.foreground Colors.normalText
                                    TextBlock.fontSize FontSizes.small
                                    TextBlock.textTrimming TextTrimming.CharacterEllipsis
                                ])
                        ]
                        Border.create [
                            Border.width 56.0
                            Border.height 56.0
                            Border.cornerRadius (CornerRadius 28.0)
                            Border.background (SolidColorBrush(Color.FromArgb(170uy, 0uy, 0uy, 0uy)))
                            Border.borderBrush Brushes.White
                            Border.borderThickness (Thickness 1.5)
                            Border.horizontalAlignment HorizontalAlignment.Center
                            Border.verticalAlignment VerticalAlignment.Center
                            Border.child (
                                Path.create [
                                    Path.data playTriangle.Value
                                    Path.width 22.0
                                    Path.height 22.0
                                    Path.stretch Stretch.Uniform
                                    Path.fill Brushes.White
                                    // The triangle's middle is left of its box's
                                    Path.margin (Thickness(4.0, 0.0, 0.0, 0.0))
                                ])
                        ]
                    ]
                ])
        ])

    /// How a mention reads: "@" and the mentioned profile's name, or the start of its npub
    let private mentionText (profileCache: Map<byte[], UserProfile>) (authorId: AuthorId) =
        profileCache
        |> Map.tryFind (NostrService.authorIdToBytes authorId)
        |> Option.bind (fun p -> p.DisplayName |> Option.orElse p.Name)
        |> Option.map (fun name -> if name.StartsWith("@") then name else "@" + name)
        |> Option.defaultWith (fun () -> "@" + (NostrService.formatAuthorId authorId)[..12] + "...")

    let private monospace = FontFamily("Cascadia Mono, Consolas, DejaVu Sans Mono, monospace")

    // FuncUI's TextBlock.lineSpacing sets the letter spacing
    let private lineSpacing (spacing: float) : Types.IAttr<TextBlock> =
        Builder.AttrBuilder<TextBlock>.CreateProperty<float>(TextBlock.LineSpacingProperty, spacing, ValueNone)

    // The text of notes: a little larger than the app's, with room between its lines. That room
    // is LineSpacing: with a LineHeight, Avalonia draws links and code above the line.
    let private noteLineSpacing = 4.0

    let private noteText: Types.IAttr<TextBlock> list = [
        TextBlock.fontSize 15.0
        lineSpacing noteLineSpacing
    ]

    // Avalonia makes a line with a control in it taller by twice its spacing: the control is
    // pulled up by as much, so the line is as tall as the others, and the control on its baseline
    let private inLine = Thickness(0.0, -2.0 * noteLineSpacing, 0.0, 0.0)

    let private emphasized (emphasis: Markdown.Emphasis) : Types.IAttr<Run> list = [
        if emphasis.Bold then Run.fontWeight FontWeight.Bold
        if emphasis.Italic then Run.fontStyle FontStyle.Italic ]

    /// A Markdown link, drawn as its own text in the line of the text around it. A run of text
    /// cannot be clicked, so the link is a control inside the text.
    let private inlineLink (label: string) (url: string) (emphasis: Markdown.Emphasis) =
        InlineUIContainer.create [
            InlineUIContainer.baselineAlignment BaselineAlignment.TextBottom
            InlineUIContainer.child (
                TextBlock.create [
                    TextBlock.text label
                    TextBlock.margin inLine
                    TextBlock.foreground Colors.link
                    if emphasis.Bold then TextBlock.fontWeight FontWeight.Bold
                    if emphasis.Italic then TextBlock.fontStyle FontStyle.Italic
                    TextBlock.cursor (new Cursor(StandardCursorType.Hand))
                    ToolTip.tip url
                    TextBlock.onPointerPressed (fun e -> e.Handled <- true; openUrlInBrowser url)
                ])
        ]

    /// A hashtag, drawn as a link in the line of the text around it: it opens the notes tagged
    /// with it. FuncUI keeps the handler a control was created with: it is replaced with the tag.
    let private inlineHashtag (clicks: ContentClicks) (tag: string) (emphasis: Markdown.Emphasis) =
        InlineUIContainer.create [
            InlineUIContainer.baselineAlignment BaselineAlignment.TextBottom
            InlineUIContainer.child (
                TextBlock.create [
                    TextBlock.text $"#{tag}"
                    TextBlock.margin inLine
                    TextBlock.foreground Colors.link
                    if emphasis.Bold then TextBlock.fontWeight FontWeight.Bold
                    if emphasis.Italic then TextBlock.fontStyle FontStyle.Italic
                    TextBlock.cursor (new Cursor(StandardCursorType.Hand))
                    ToolTip.tip $"Notes tagged #{tag}"
                    TextBlock.onPointerPressed (
                        (fun e ->
                            match e.Source with
                            | :? Visual as source when e.GetCurrentPoint(source).Properties.IsLeftButtonPressed ->
                                e.Handled <- true
                                clicks.OpenHashtag tag
                            | _ -> ()),
                        SubPatchOptions.OnChangeOf $"{clicks.Key} {tag}")
                ])
        ]

    /// A mention, drawn as a link in the line of the text around it: it opens the author's page.
    /// FuncUI keeps the handler a control was created with: it is replaced with the mention.
    let private inlineMention (clicks: ContentClicks) (text: string) (author: AuthorId) (relays: string list) (emphasis: Markdown.Emphasis) =
        InlineUIContainer.create [
            InlineUIContainer.baselineAlignment BaselineAlignment.TextBottom
            InlineUIContainer.child (
                TextBlock.create [
                    TextBlock.text text
                    TextBlock.margin inLine
                    TextBlock.foreground Colors.link
                    TextBlock.fontWeight (if emphasis.Bold then FontWeight.Bold else FontWeight.SemiBold)
                    if emphasis.Italic then TextBlock.fontStyle FontStyle.Italic
                    TextBlock.cursor (new Cursor(StandardCursorType.Hand))
                    ToolTip.tip "View profile"
                    TextBlock.onPointerPressed (
                        (fun e ->
                            match e.Source with
                            | :? Visual as source when e.GetCurrentPoint(source).Properties.IsLeftButtonPressed ->
                                e.Handled <- true
                                clicks.OpenAuthor author relays
                            | _ -> ()),
                        SubPatchOptions.OnChangeOf $"""{clicks.Key} {AuthorId.toHex author} {String.concat " " relays}""")
                ])
        ]

    /// Code in the text: a small rounded box in the line of the text around it. A run's
    /// background would fill the whole line height, edge to edge.
    let private inlineCode (code: string) =
        InlineUIContainer.create [
            InlineUIContainer.baselineAlignment BaselineAlignment.TextBottom
            InlineUIContainer.child (
                Border.create [
                    Border.margin inLine
                    Border.background Colors.inlineCodeBackground
                    Border.cornerRadius (CornerRadius 4.0)
                    Border.padding (Thickness(4.0, 2.0))
                    Border.child (
                        TextBlock.create [
                            TextBlock.text code
                            TextBlock.fontFamily monospace
                            TextBlock.fontSize 13.0
                            // so the box is as high above the code as below it
                            lineSpacing 0.0
                        ])
                ])
        ]

    /// Text, hashtags, mentions, code and links that follow each other, drawn as one paragraph so
    /// they stay in the line of the text around them. `style` sets the paragraph apart, for a
    /// heading or a quote. The paragraph's blank start and end are left out: the parts above and
    /// below it already set it apart. None when nothing is left.
    let private paragraph
        (profileCache: Map<byte[], UserProfile>)
        (clicks: ContentClicks)
        (style: Types.IAttr<TextBlock> list)
        (inlines: Markdown.Inline list) : Types.IView option =
        let lastIndex = inlines.Length - 1
        let runs =
            inlines
            |> List.mapi (fun index item ->
                match item with
                | Markdown.Part (Content.TextPart text, emphasis) ->
                    let text = if index = 0 then text.TrimStart() else text
                    let text = if index = lastIndex then text.TrimEnd() else text
                    if text.Length = 0 then None
                    else Some (Run.create (Run.text text :: emphasized emphasis) :> Types.IView)
                | Markdown.Part (Content.HashtagPart tag, emphasis) ->
                    Some (inlineHashtag clicks tag emphasis)
                | Markdown.Part (Content.MentionPart (authorId, relays), emphasis) ->
                    Some (inlineMention clicks (mentionText profileCache authorId) authorId relays emphasis)
                | Markdown.Code code ->
                    Some (inlineCode code)
                | Markdown.Link (label, url, emphasis) ->
                    Some (inlineLink label url emphasis)
                | Markdown.Part _ -> None)
            |> List.choose id
        if runs.IsEmpty then None
        else Some (TextBlock.create (Attrs.wrappedText @ noteText @ style @ [ TextBlock.inlines runs ]))

    /// A short card of a quoted note: its author and first lines, or that it has not arrived.
    /// Drawn for a quote too deep to draw in full, and in the compose box for the notes it quotes.
    let shortQuoteCard (profileOf: AuthorId -> UserProfile option) (quoted: FeedEvent option) (eventId: EventId) (lines: int) : Types.IView =
        let heading, text =
            match quoted with
            | Some quoted ->
                let author =
                    profileOf quoted.Author
                    |> Option.bind (fun p -> p.DisplayName |> Option.orElse p.Name)
                    |> Option.orElse quoted.AuthorName
                    |> Option.defaultWith (fun () -> (NostrService.formatAuthorId quoted.Author)[..15] + "...")
                author, quoted.Content
            | None -> "Quoted note", "Not loaded yet: " + (Shareable.encodeNote eventId)[..20] + "..."
        Border.create (Attrs.quotedEvent @ [
            Border.margin (Thickness(0.0, 2.0))
            Border.child (
                StackPanel.create [
                    StackPanel.spacing 2.0
                    StackPanel.children [
                        TextBlock.create [
                            TextBlock.text heading
                            TextBlock.fontWeight FontWeight.SemiBold
                            TextBlock.textTrimming TextTrimming.CharacterEllipsis
                        ]
                        TextBlock.create [
                            TextBlock.text text
                            TextBlock.foreground (if quoted.IsSome then Colors.normalText else Colors.muted)
                            TextBlock.textWrapping TextWrapping.Wrap
                            TextBlock.maxLines lines
                            TextBlock.textTrimming TextTrimming.CharacterEllipsis
                        ]
                    ]
                ])
        ])

    /// Draws one part of a note. Only a note's own quotes are drawn in full, by quoteView: quotes
    /// inside a quoted note (no quoteView) are drawn as a short box, so quotes never nest more
    /// than one level.
    let private renderContentPart
        (profileCache: Map<byte[], UserProfile>)
        (eventCache: Map<byte[], FeedEvent>)
        (urlPreviewCache: Map<string, UrlPreview>)
        (quoteView: (FeedEvent -> Types.IView) option)
        (click: ContentClicks)
        (part: Content.ContentPart) : Types.IView =
        match part with
        | Content.TextPart _ | Content.HashtagPart _ | Content.MentionPart _ ->
            paragraph profileCache click [] [ Markdown.Part (part, Markdown.plain) ] |> Option.defaultWith (fun () -> TextBlock.create [])
        // Not shown, a picture is a link
        | Content.ImagePart url when click.Pictures.NotePictures = DoNotDisplay -> plainLink url
        | Content.ImagePart url -> singleImage click url
        | Content.VideoPart url -> videoCard click url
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
                    Border.onPointerPressed (fun e -> e.Handled <- true; openUrlInBrowser url)
                    Border.child (
                        StackPanel.create [
                            StackPanel.orientation Orientation.Vertical
                            StackPanel.children [
                                // Preview image (if available)
                                match data.Image with
                                | Some imgUrl when click.Pictures.LinkPreviewPictures <> DoNotDisplay ->
                                    Border.create [
                                        Border.cornerRadius (CornerRadius(8.0, 8.0, 0.0, 0.0))
                                        Border.clipToBounds true
                                        Border.child (imageSlot (previewPicture click imgUrl) 160.0 Stretch.UniformToFill)
                                    ]
                                | _ -> ()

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
                    Border.onPointerPressed (fun e -> e.Handled <- true; openUrlInBrowser url)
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
                                        // Author info. X's embed code has no profile picture:
                                        // the author's initial stands in for it
                                        StackPanel.create [
                                            StackPanel.orientation Orientation.Horizontal
                                            StackPanel.spacing 8.0
                                            StackPanel.children [
                                                Border.create [
                                                    Border.width 40.0
                                                    Border.height 40.0
                                                    Border.cornerRadius (CornerRadius 20.0)
                                                    Border.background (SolidColorBrush(Color.FromRgb(29uy, 155uy, 240uy)))
                                                    Border.child (
                                                        TextBlock.create [
                                                            TextBlock.text (tweet.AuthorName.Trim() |> Seq.tryHead |> Option.map (string >> _.ToUpper()) |> Option.defaultValue "X")
                                                            TextBlock.horizontalAlignment HorizontalAlignment.Center
                                                            TextBlock.verticalAlignment VerticalAlignment.Center
                                                            TextBlock.fontWeight FontWeight.Bold
                                                            TextBlock.foreground Brushes.White
                                                        ]
                                                    )
                                                ]
                                                // Name, handle and date
                                                StackPanel.create [
                                                    StackPanel.orientation Orientation.Vertical
                                                    StackPanel.verticalAlignment VerticalAlignment.Center
                                                    StackPanel.children [
                                                        TextBlock.create [
                                                            TextBlock.text tweet.AuthorName
                                                            TextBlock.fontWeight FontWeight.SemiBold
                                                        ]
                                                        TextBlock.create [
                                                            TextBlock.text (
                                                                [ Some tweet.AuthorHandle; tweet.Date ]
                                                                |> List.choose id
                                                                |> List.filter (fun s -> s <> "")
                                                                |> String.concat " · ")
                                                            TextBlock.foreground Colors.muted
                                                            TextBlock.fontSize FontSizes.small
                                                        ]
                                                    ]
                                                ]
                                            ]
                                        ]
                                    ]
                                ]

                                // Tweet content (a post can be only a photo)
                                TextBlock.create [
                                    TextBlock.text tweet.Content
                                    TextBlock.isVisible (tweet.Content <> "")
                                    TextBlock.textWrapping TextWrapping.Wrap
                                    TextBlock.textTrimming TextTrimming.CharacterEllipsis
                                    TextBlock.maxLines 8
                                ]

                                // Its first photo or video
                                match tweet.Media with
                                | Some media when click.Pictures.LinkPreviewPictures <> DoNotDisplay ->
                                    Border.create [
                                        Border.cornerRadius (CornerRadius 8.0)
                                        Border.clipToBounds true
                                        Border.child (imageSlot (previewPicture click media) 240.0 Stretch.UniformToFill)
                                    ]
                                | _ -> ()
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
                                    TextBlock.onPointerPressed (fun e -> e.Handled <- true; openUrlInBrowser url)
                                ]
                            ]
                        ]
                    )
                ]

            | Some PreviewNotAvailable | None -> plainLink url
        | Content.EventPart (eventId, _relays, _author) ->
            match eventCache |> Map.tryFind (EventId.toBytes eventId), quoteView with
            | Some quoted, Some quoteView -> quoteView quoted
            | quoted, _ ->
                // A quote too deep to draw in full, or one that has not arrived
                let profileOf (author: AuthorId) = profileCache |> Map.tryFind (NostrService.authorIdToBytes author)
                shortQuoteCard profileOf quoted eventId 3

    /// Draws the parts of a note: text, hashtags and mentions in a row become one paragraph,
    /// images in a row (with only blank text between them) become one gallery, and only the
    /// first links get a preview card.
    /// Draws the inline content of one block: its text as paragraphs, between its images, link
    /// cards and quoted notes. `cardUrls` are the links still to show as a card, shared by the
    /// note's blocks; a link shown as a card leaves it.
    let private renderInlines
        (profileCache: Map<byte[], UserProfile>)
        (eventCache: Map<byte[], FeedEvent>)
        (urlPreviewCache: Map<string, UrlPreview>)
        (quoteView: (FeedEvent -> Types.IView) option)
        (click: ContentClicks)
        (cardUrls: string list ref)
        (style: Types.IAttr<TextBlock> list)
        (inlines: Markdown.Inline list) : Types.IView list =
        let views = ResizeArray<Types.IView>()
        let images = ResizeArray<string>()
        let texts = ResizeArray<Markdown.Inline>()
        let showImages () =
            match List.ofSeq images with
            | [] -> ()
            // Not shown, pictures are links
            | urls when click.Pictures.NotePictures = DoNotDisplay -> for url in urls do views.Add (plainLink url)
            | [ url ] -> views.Add (singleImage click url)
            | urls -> views.Add (imageGallery click urls)
            images.Clear()
        let showText () =
            paragraph profileCache click style (List.ofSeq texts) |> Option.iter views.Add
            texts.Clear()
        let show view =
            showImages ()
            showText ()
            views.Add view
        for item in inlines do
            match item with
            | Markdown.Part (Content.ImagePart url, _) ->
                showText ()
                images.Add url
            | Markdown.Part (Content.TextPart text, _) when images.Count > 0 && System.String.IsNullOrWhiteSpace text -> ()
            | Markdown.Part ((Content.TextPart _ | Content.HashtagPart _ | Content.MentionPart _), _)
            | Markdown.Code _
            | Markdown.Link _ ->
                showImages ()
                texts.Add item
            | Markdown.Part (Content.UrlPart url, _) when not (List.contains url cardUrls.Value) ->
                show (plainLink url)
            | Markdown.Part (Content.UrlPart url as part, _) ->
                cardUrls.Value <- cardUrls.Value |> List.filter ((<>) url)
                show (renderContentPart profileCache eventCache urlPreviewCache quoteView click part)
            | Markdown.Part (part, _) ->
                show (renderContentPart profileCache eventCache urlPreviewCache quoteView click part)
        showImages ()
        showText ()
        List.ofSeq views

    let private headingStyle (level: int) : Types.IAttr<TextBlock> list =
        let size = match level with 1 -> 22.0 | 2 -> 19.0 | 3 -> 17.0 | _ -> 15.0
        [ TextBlock.fontSize size
          TextBlock.fontWeight FontWeight.Bold ]

    let private quoteStyle: Types.IAttr<TextBlock> list = [
        TextBlock.foreground Colors.normalText
        TextBlock.fontStyle FontStyle.Italic
    ]

    let private quoteBlock (views: Types.IView list) =
        Border.create [
            Border.borderBrush Colors.quoteBar
            Border.borderThickness (Thickness(3.0, 0.0, 0.0, 0.0))
            Border.padding (Thickness(10.0, 2.0, 0.0, 2.0))
            Border.child (
                StackPanel.create [
                    StackPanel.spacing 4.0
                    StackPanel.children views
                ])
        ]

    let private codeBlock (code: string) =
        Border.create [
            Border.background Colors.codeBackground
            Border.cornerRadius (CornerRadius 6.0)
            Border.padding (Thickness(10.0, 8.0))
            Border.child (
                TextBlock.create [
                    TextBlock.text code
                    TextBlock.fontFamily monospace
                    TextBlock.fontSize 13.0
                    lineSpacing 3.0
                    TextBlock.textWrapping TextWrapping.Wrap
                ])
        ]

    let private rule =
        Border.create [
            Border.height 1.0
            Border.margin (Thickness(0.0, 6.0))
            Border.background Colors.quoteBar
        ]

    // Deeper list items are drawn at this depth
    let private maxListDepth = 5

    /// A list item: its bullet or number in a column of its own, so the lines of a long item
    /// start under its text, not under its bullet. Each depth is indented, with its own bullet.
    let private listItem (depth: int) (number: string option) (views: Types.IView list) =
        let marker =
            match number with
            | Some number -> number
            | None -> match depth % 3 with 0 -> "•" | 1 -> "◦" | _ -> "▪"
        Grid.create [
            Grid.columnDefinitions "Auto,*"
            Grid.margin (Thickness(4.0 + float (min depth maxListDepth) * 22.0, 0.0, 0.0, 0.0))
            Grid.children [
                TextBlock.create (noteText @ [
                    Grid.column 0
                    TextBlock.minWidth 12.0
                    TextBlock.margin (Thickness(0.0, 0.0, 8.0, 0.0))
                    TextBlock.textAlignment TextAlignment.Right
                    TextBlock.foreground Colors.normalText
                    TextBlock.text marker
                ])
                StackPanel.create [
                    Grid.column 1
                    StackPanel.spacing 4.0
                    StackPanel.children views
                ]
            ]
        ]

    // Blocks are set apart more than the parts inside one, but a list's items stay close
    // together, and a heading stays close to what it heads
    let private gapBetween (previous: Markdown.Block) (block: Markdown.Block) =
        match previous, block with
        | Markdown.ListItem _, Markdown.ListItem _ -> 3.0
        | Markdown.Heading _, _ -> 4.0
        | _ -> 10.0

    /// Draws a note's content: its Markdown blocks, each with its text, images, link cards and
    /// quoted notes
    let private renderContent
        (profileCache: Map<byte[], UserProfile>)
        (eventCache: Map<byte[], FeedEvent>)
        (urlPreviewCache: Map<string, UrlPreview>)
        (quoteView: (FeedEvent -> Types.IView) option)
        (click: ContentClicks)
        (content: string) : Types.IView =
        let cardUrls = ref (previewCardUrls (contentParts content))
        let render = renderInlines profileCache eventCache urlPreviewCache quoteView click cardUrls
        let viewsOf (block: Markdown.Block) : Types.IView list =
            match block with
            | Markdown.Paragraph inlines -> render [] inlines
            | Markdown.Heading (level, inlines) -> render (headingStyle level) inlines
            | Markdown.Quote inlines -> [ quoteBlock (render quoteStyle inlines) ]
            | Markdown.ListItem (depth, number, inlines) -> [ listItem depth number (render [] inlines) ]
            | Markdown.CodeBlock code -> [ codeBlock code ]
            | Markdown.Rule -> [ rule ]
        let stack (spacing: float) (views: Types.IView list) : Types.IView =
            match views with
            | [ single ] -> single
            | views ->
                StackPanel.create [
                    StackPanel.orientation Orientation.Vertical
                    StackPanel.spacing spacing
                    StackPanel.children views
                ]
        match contentBlocks content with
        // A plain note is one paragraph, with its images, link cards and quoted notes
        | [ single ] -> stack 4.0 (viewsOf single)
        | blocks ->
            let previous = None :: (blocks |> List.map Some) |> List.truncate blocks.Length
            List.zip previous blocks
            |> List.choose (fun (previous, block) ->
                match viewsOf block, previous with
                | [], _ -> None
                | views, None -> Some (stack 4.0 views)
                | views, Some previous ->
                    Some (Border.create [
                        Border.margin (Thickness(0.0, gapBetween previous block, 0.0, 0.0))
                        Border.child (stack 4.0 views)
                    ] :> Types.IView))
            |> stack 0.0

    type Model = {
        Events: FeedEvent list
        // Notes that arrived while the feed was scrolled down. Adding them above the notes on
        // screen would make those jump, so they wait until the feed is back at the top.
        HeldEvents: FeedEvent list
        IsAtTop: bool
        // Each increment scrolls the feed to the top
        ScrollToTopRequests: int
        EventCache: Map<byte[], FeedEvent>
        // Notes asked for because shown notes quote them. Each is asked for once, and is drawn
        // inside the notes that quote it, not in the feed. The number is how deep it is drawn:
        // 1 for a note quoted by a shown note, 2 for a note quoted by a quoted note, up to
        // `maxQuoteDepth`.
        QuotedNotes: Map<byte[], int>
        ProfileCache: Map<byte[], UserProfile>
        // Authors whose profiles were asked for because they wrote a note or a note mentions
        // them. Each is asked for once, not once by each of their notes.
        RequestedProfiles: Set<byte[]>
        UrlPreviewCache: Map<string, UrlPreview>
        // The note whose details are shown, in place of the feed or the thread
        EventInfo: FeedEvent option
        // What others did with each note, by note id bytes: replies, reposts, reactions, zaps
        Interactions: Map<byte[], NoteInteractions>
        // Which pictures are shown, and kept on disk: Settings > Content's, which App sets
        Pictures: PictureSettings
    }

    type Msg =
        | EventReceived of FeedEvent
        | ProfileUpdated of byte[] * UserProfile
        // Notes for a thread: kept and counted, but not shown in the feed
        | ThreadNotesReceived of FeedEvent list
        | RepostReceived of NoteRepost
        | ReactionReceived of Reaction
        | ZapReceived of Zap
        | Clear
        // Context menu actions
        | ViewThread of FeedEvent
        // Also a click on a profile picture
        | ViewAuthor of AuthorId
        | ViewEventInfo of FeedEvent
        // "Info" on an event the app has to find first: a profile, a list, a reaction, a zap...
        | InspectEvent of EventId
        // A click on a picture of a note: its pictures, and the one clicked
        | ViewImage of urls: string list * url: string
        // A click on a video of a note
        | ViewVideo of string
        // A click on a hashtag in a note
        | ViewHashtag of string
        // A click on a relay: its page is wanted
        | ViewRelay of string
        // A click on a mention in a note: its author, and the relays the mention names
        | ViewMention of AuthorId * relays: string list
        | CloseEventInfo
        // The relays the shown note came from, as Ndk knows them
        | EventInfoRelaysSeen of EventId * string list
        // URL preview
        | UrlPreviewReceivedFull of url: string * preview: UrlPreview
        // Scrolling
        | AtTopChanged of atTop: bool
        | ShowNewNotes
        // Note actions
        | ReplyRequested of FeedEvent
        | RepostRequested of FeedEvent
        | QuoteRequested of FeedEvent
        // Notes the compose box quotes, for their short cards
        | QuotesWanted of EventId list
        // Links the compose box's preview shows as cards (see previewUrlsOf)
        | PreviewsWanted of string list
        // Settings > Content changed
        | PicturesChanged of PictureSettings
        // The profiles of these authors are wanted, as for a note's author: once each
        | ProfilesWanted of AuthorId list

    type ExternalMsg =
        | NoOp
        | RequestProfile of AuthorId
        | RequestEvents of EventId list
        | RequestUrlPreview of string
        | StartReply of FeedEvent
        | RequestRepost of FeedEvent
        // A note is to be quoted in a new note: the compose box opens with it
        | StartQuote of FeedEvent
        // A note was clicked: it is shown alone, with its replies
        | OpenThread of FeedEvent
        // "View Author": the author's page is shown in place of the feed. A mention can name
        // relays where to look for them (an nprofile's)
        | OpenAuthor of AuthorId * relays: string list
        // A note's info is shown: the relays it came from are wanted
        | EventInfoShown of FeedEvent
        // The info of an event is wanted, which App finds among those Ndk holds
        | InspectWanted of EventId
        // The note's info was closed: they are not wanted anymore
        | EventInfoClosed
        // A picture of a note is to be shown larger, with the note's other pictures
        | OpenImages of urls: string list * index: int
        // A video of a note is to be played
        | OpenVideo of string
        // The notes tagged with a hashtag are to be listed
        | OpenHashtag of string
        // A relay's page is to be shown: its information (NIP-11)
        | OpenRelay of string
        | Batch of ExternalMsg list

    let init () = {
        Events = []
        HeldEvents = []
        IsAtTop = true
        ScrollToTopRequests = 0
        EventCache = Map.empty
        QuotedNotes = Map.empty
        ProfileCache = Map.empty
        RequestedProfiles = Set.empty
        UrlPreviewCache = Map.empty
        EventInfo = None
        Interactions = Map.empty
        Pictures = PictureSettings.defaults
    }

    /// The feed of another account: its notes and the note's info it shows are dropped. The notes,
    /// profiles and link previews already loaded are kept, since they are the same for every account.
    let forAnotherAccount (model: Model) =
        { init () with
            EventCache = model.EventCache
            ProfileCache = model.ProfileCache
            RequestedProfiles = model.RequestedProfiles
            UrlPreviewCache = model.UrlPreviewCache
            Interactions = model.Interactions
            Pictures = model.Pictures
            // The new feed starts at the top
            ScrollToTopRequests = model.ScrollToTopRequests + 1 }

    // Adds a note to a list sorted newest first, replacing an earlier copy of it
    let private insertNote (event: FeedEvent) (events: FeedEvent list) =
        let eventBytes = EventId.toBytes event.Id
        event :: (events |> List.filter (fun e -> EventId.toBytes e.Id <> eventBytes))
        |> List.sortByDescending _.CreatedAt

    let private showHeldNotes (model: Model) =
        { model with
            Events = model.HeldEvents @ model.Events |> List.sortByDescending _.CreatedAt
            HeldEvents = [] }

    let private batch (msgs: ExternalMsg list) =
        match msgs with
        | [] -> NoOp
        | [ single ] -> single
        | many -> Batch many

    // Asks once for the profiles of these authors, unless they are loaded
    let private askProfiles (authors: AuthorId list) (model: Model) =
        let wanted =
            authors
            |> List.distinctBy NostrService.authorIdToBytes
            |> List.filter (fun author ->
                let key = NostrService.authorIdToBytes author
                not (model.ProfileCache.ContainsKey key || model.RequestedProfiles.Contains key))
        { model with
            RequestedProfiles =
                wanted |> List.fold (fun requested author -> Set.add (NostrService.authorIdToBytes author) requested) model.RequestedProfiles },
        wanted |> List.map RequestProfile

    /// How deep quotes are drawn in full: a quoted note, and the notes it quotes. The notes one
    /// level deeper are drawn as a short card, with their author and first lines.
    let private maxQuoteDepth = 2

    /// Asks for what a note shows, each the first time it is seen unless already loaded: the
    /// names of its author and of the people it mentions, previews of its links, and the notes
    /// it quotes, to draw at `quoteDepth`, down to the short cards below maxQuoteDepth. None asks
    /// for no quotes. Notes asked for as quotes are not shown in the feed.
    let private askForWhatItShows (quoteDepth: int option) (event: FeedEvent) (model: Model) =
        let parts = contentParts event.Content
        let newQuotedNotes =
            match quoteDepth with
            | Some depth when depth <= maxQuoteDepth + 1 ->
                parts
                |> List.choose (function Content.EventPart (eventId, _, _) -> Some eventId | _ -> None)
                |> List.distinctBy EventId.toBytes
                |> List.filter (fun eventId ->
                    let key = EventId.toBytes eventId
                    not (model.EventCache.ContainsKey key || model.QuotedNotes.ContainsKey key))
                |> List.map (fun eventId -> eventId, depth)
            | _ -> []
        let newPreviewUrls =
            previewCardUrls parts
            |> List.filter (fun url -> not (model.UrlPreviewCache.ContainsKey url))
        let model, profileRequests =
            askProfiles
                (event.Author :: (parts |> List.choose (function Content.MentionPart (author, _) -> Some author | _ -> None)))
                { model with
                    QuotedNotes =
                        newQuotedNotes
                        |> List.fold (fun quoted (eventId, depth) -> Map.add (EventId.toBytes eventId) depth quoted) model.QuotedNotes
                    UrlPreviewCache = newPreviewUrls |> List.fold (fun cache url -> Map.add url PreviewPending cache) model.UrlPreviewCache }
        model,
        profileRequests
        @ [ for url in newPreviewUrls do yield RequestUrlPreview url
            if not newQuotedNotes.IsEmpty then yield RequestEvents (List.map fst newQuotedNotes) ]

    // A note as the cache keeps it: with its author's name, and the relays of an earlier copy
    let private toCache (event: FeedEvent) (model: Model) =
        let authorName =
            model.ProfileCache
            |> Map.tryFind (NostrService.authorIdToBytes event.Author)
            |> Option.bind (fun p -> p.DisplayName |> Option.orElse p.Name)
        let relays =
            match model.EventCache |> Map.tryFind (EventId.toBytes event.Id) with
            | Some existing -> (existing.Relays @ event.Relays) |> List.distinct
            | None -> event.Relays
        { event with AuthorName = authorName; Relays = relays }

    // A reply counts for the note it replies to
    let private countReply (event: FeedEvent) (interactions: Map<byte[], NoteInteractions>) =
        match event.ReplyTo with
        | Some parent -> interactions |> NoteInteractions.addReply parent event.Id
        | None -> interactions

    let update (msg: Msg) (model: Model) : Model * ExternalMsg =
        match msg with
        | EventReceived event ->
            let eventBytes = EventId.toBytes event.Id
            let eventWithAuthor = toCache event model

            // Replies and quoted notes are not shown, only cached for the notes that quote them.
            // A note already shown is updated in place. Other notes are held while the feed is
            // scrolled down, and shown once it is back at the top.
            let isShown = model.Events |> List.exists (fun e -> EventId.toBytes e.Id = eventBytes)
            let quotedAt = model.QuotedNotes |> Map.tryFind eventBytes
            let isFeedNote = event.ReplyTo.IsNone && quotedAt.IsNone
            let updatedEvents, updatedHeldEvents =
                if isShown || (isFeedNote && model.IsAtTop) then insertNote eventWithAuthor model.Events, model.HeldEvents
                elif isFeedNote then model.Events, insertNote eventWithAuthor model.HeldEvents
                else model.Events, model.HeldEvents

            // The notes a feed note quotes are asked for the first time it is seen, and so are
            // the notes a quoted note quotes, to be drawn one level deeper
            let quoteDepth = if isFeedNote then Some 1 else quotedAt |> Option.map ((+) 1)
            let model, requests =
                askForWhatItShows quoteDepth eventWithAuthor
                    { model with
                        Events = updatedEvents
                        HeldEvents = updatedHeldEvents
                        EventCache = model.EventCache |> Map.add eventBytes eventWithAuthor
                        Interactions = countReply event model.Interactions }
            model, batch requests

        | ThreadNotesReceived notes ->
            notes
            |> List.fold (fun (model, requests) note ->
                let cached = toCache note model
                let model, more =
                    askForWhatItShows (Some 1) cached
                        { model with
                            EventCache = model.EventCache |> Map.add (EventId.toBytes note.Id) cached
                            Interactions = countReply note model.Interactions }
                model, requests @ more) (model, [])
            |> fun (model, requests) -> model, batch requests

        | RepostReceived repost ->
            let model, requests = askProfiles [ repost.Author ] model
            { model with Interactions = model.Interactions |> NoteInteractions.addRepost repost }, batch requests

        | ReactionReceived reaction ->
            let model, requests = askProfiles [ reaction.Author ] model
            { model with Interactions = model.Interactions |> NoteInteractions.addReaction reaction }, batch requests

        | ZapReceived zap ->
            let model, requests = askProfiles (Option.toList zap.Sender) model
            { model with Interactions = model.Interactions |> NoteInteractions.addZap zap }, batch requests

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

        | Clear ->
            { model with Events = []; HeldEvents = [] }, NoOp

        | ViewThread event ->
            { model with EventInfo = None }, OpenThread event

        | ViewAuthor author ->
            model, OpenAuthor (author, [])

        | ViewMention (author, relays) ->
            model, OpenAuthor (author, relays)

        | InspectEvent eventId ->
            model, InspectWanted eventId

        | ViewEventInfo event ->
            { model with EventInfo = Some event }, EventInfoShown event

        | ViewImage (urls, url) ->
            model, OpenImages (urls, urls |> List.tryFindIndex ((=) url) |> Option.defaultValue 0)

        | ViewVideo url ->
            model, OpenVideo url

        | ViewRelay relay ->
            model, OpenRelay relay

        | ViewHashtag tag ->
            model, OpenHashtag tag

        | EventInfoRelaysSeen (eventId, relays) ->
            match model.EventInfo with
            | Some event when EventId.toBytes event.Id = EventId.toBytes eventId ->
                let relays =
                    event.Relays @ relays
                    |> List.filter (System.String.IsNullOrWhiteSpace >> not)
                    |> List.distinct
                    |> List.sort
                { model with EventInfo = Some { event with Relays = relays } }, NoOp
            | _ -> model, NoOp

        | CloseEventInfo ->
            { model with EventInfo = None }, EventInfoClosed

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

        | ReplyRequested event ->
            model, StartReply event

        // Asked for once, as quoted notes, which keeps them out of the feed. Drawn as short cards,
        // so the notes they quote are not asked for.
        | QuotesWanted eventIds ->
            let wanted =
                eventIds
                |> List.distinctBy EventId.toHex
                |> List.filter (fun eventId ->
                    let key = EventId.toBytes eventId
                    not (model.EventCache.ContainsKey key || model.QuotedNotes.ContainsKey key))
            if wanted.IsEmpty then model, NoOp
            else
                { model with
                    QuotedNotes =
                        wanted |> List.fold (fun quoted eventId -> Map.add (EventId.toBytes eventId) (maxQuoteDepth + 1) quoted) model.QuotedNotes },
                RequestEvents wanted

        // Asked for once, as for a note that arrives
        | PreviewsWanted urls ->
            let wanted = urls |> List.distinct |> List.filter (fun url -> not (model.UrlPreviewCache.ContainsKey url))
            if wanted.IsEmpty then model, NoOp
            else
                { model with UrlPreviewCache = wanted |> List.fold (fun cache url -> Map.add url PreviewPending cache) model.UrlPreviewCache },
                Batch [ for url in wanted -> RequestUrlPreview url ]

        | PicturesChanged pictures ->
            { model with Pictures = pictures }, NoOp

        | ProfilesWanted authors ->
            let model, requests = askProfiles authors model
            model, batch requests

        | QuoteRequested event ->
            model, StartQuote event

        | RepostRequested event ->
            model, RequestRepost event

    // Only text notes can be replied to, reposted and quoted
    let acceptsActions (event: FeedEvent) = event.Kind = Kind.Text

    /// How a new note quotes a note in its text (NIP-21): an nevent with its author, its kind
    /// and two of the relays it came from, which publishing turns into "q" and "p" tags (NIP-18)
    let quoteReference (model: Model) (note: FeedEvent) =
        // The cached copy has every relay it came from
        let note = model.EventCache |> Map.tryFind (EventId.toBytes note.Id) |> Option.defaultValue note
        "nostr:" + Shareable.encodeNevent (note.Id, List.truncate 2 note.Relays, Some note.Author, Some note.Kind)

    // Context menu for each event
    let private eventContextMenu (event: FeedEvent) dispatch =
        ContextMenu.create [
            ContextMenu.viewItems [
                if acceptsActions event then
                    MenuItem.create [
                        MenuItem.header "Reply"
                        MenuItem.onClick (fun _ -> dispatch (ReplyRequested event))
                    ]
                    MenuItem.create [
                        MenuItem.header "Repost"
                        MenuItem.onClick (fun _ -> dispatch (RepostRequested event))
                    ]
                    MenuItem.create [
                        MenuItem.header "Quote"
                        MenuItem.onClick (fun _ -> dispatch (QuoteRequested event))
                    ]
                MenuItem.create [
                    MenuItem.header "View Thread"
                    MenuItem.onClick (fun _ -> dispatch (ViewThread event))
                ]
                MenuItem.create [
                    MenuItem.header "View Author"
                    MenuItem.onClick (fun _ -> dispatch (ViewAuthor event.Author))
                ]
                MenuItem.create [
                    MenuItem.header "Info"
                    MenuItem.onClick (fun _ -> dispatch (ViewEventInfo event))
                ]
            ]
        ]

    /// Everything one note of the feed shows. The feed list redraws a note only when its row
    /// changes, so the row holds the parts of the caches that the note shows.
    type FeedRow = {
        Key: string
        Event: FeedEvent
        Author: UserProfile option
        // Profiles of the people the content mentions, notes it quotes, previews of its links
        Profiles: Map<byte[], UserProfile>
        Events: Map<byte[], FeedEvent>
        Previews: Map<string, UrlPreview>
        Pictures: PictureSettings
    }

    /// A profile with the picture it is shown with: none when profile pictures are not shown, and
    /// not the copy Ndk saved on disk when they are not cached (the picture loads from its URL)
    let private withPictureShown (choice: PictureChoice) (profile: UserProfile) =
        match choice with
        | DisplayAndCache -> profile
        | Display when profile.PictureData.IsNone -> profile
        | Display -> { profile with PictureData = None }
        | DoNotDisplay -> { profile with Picture = None; PictureData = None }

    /// An author's profile: the store's, or else the feed's. Its picture is the one shown
    /// (`withPictureShown`): every profile picture is drawn from a profile this gives.
    let profileOf (store: DomainStore) (model: Model) (author: AuthorId) =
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
        |> Option.map (withPictureShown model.Pictures.ProfilePictures)

    let feedRow (store: DomainStore) (model: Model) (event: FeedEvent) =
        let entries (cache: Map<'key, 'value>) (keys: 'key list) =
            keys
            |> List.choose (fun key -> cache |> Map.tryFind key |> Option.map (fun value -> key, value))
            |> Map.ofList
        let profileOf = profileOf store model

        let quotesOf (note: FeedEvent) =
            contentParts note.Content
            |> List.choose (function
                | Content.EventPart (eventId, _, _) -> model.EventCache |> Map.tryFind (EventId.toBytes eventId)
                | _ -> None)
        // The notes this one quotes are drawn inside it, and so are the notes they quote, down
        // to maxQuoteDepth, so the row also carries what they show
        let quotedNotes =
            let rec down depth notes =
                if depth > maxQuoteDepth || List.isEmpty notes then []
                else notes @ down (depth + 1) (List.collect quotesOf notes)
            down 1 (quotesOf event)
        let parts = contentParts event.Content @ (quotedNotes |> List.collect (fun quoted -> contentParts quoted.Content))
        let mentioned =
            parts
            |> List.choose (function Content.MentionPart (author, _) -> Some (NostrService.authorIdToBytes author) | _ -> None)
            |> entries model.ProfileCache
            |> Map.map (fun _ profile -> withPictureShown model.Pictures.ProfilePictures profile)

        { Key = System.Convert.ToHexString(EventId.toBytes event.Id)
          Event = event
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
            |> entries model.UrlPreviewCache
          Pictures = model.Pictures }

    // Rows are rebuilt on every render, so their parts are compared by reference first.
    // Profile pictures are compared by reference only: comparing their bytes is too slow.
    let sameEvent (a: FeedEvent) (b: FeedEvent) = obj.ReferenceEquals(a, b) || a = b

    let sameProfile (a: UserProfile) (b: UserProfile) =
        obj.ReferenceEquals(a, b)
        || ({ a with PictureData = None } = { b with PictureData = None }
            && match a.PictureData, b.PictureData with
               | Some x, Some y -> obj.ReferenceEquals(x, y)
               | None, None -> true
               | _ -> false)

    let sameOption same (a: 'value option) (b: 'value option) =
        match a, b with
        | Some x, Some y -> same x y
        | None, None -> true
        | _ -> false

    let sameEntries same (a: Map<'key, 'value>) (b: Map<'key, 'value>) =
        a.Count = b.Count
        && a |> Map.forall (fun key value -> b |> Map.tryFind key |> Option.exists (same value))

    let sameRow (a: FeedRow) (b: FeedRow) =
        sameEvent a.Event b.Event
        && sameOption sameProfile a.Author b.Author
        && sameEntries sameProfile a.Profiles b.Profiles
        && sameEntries sameEvent a.Events b.Events
        && sameEntries (=) a.Previews b.Previews
        && a.Pictures = b.Pictures

    // Icons of a note, drawn with round strokes in a box of 16 by 16
    // A speech bubble
    let replyIcon = lazy (Geometry.Parse "M 4,2.5 H 12 A 2,2 0 0 1 14,4.5 V 9 A 2,2 0 0 1 12,11 H 7.5 L 4.5,13.5 V 11 H 4 A 2,2 0 0 1 2,9 V 4.5 A 2,2 0 0 1 4,2.5 Z")
    // Two arrows going round each other
    let private repostIcon = lazy (Geometry.Parse "M 2.5,7.5 V 6 A 2,2 0 0 1 4.5,4 H 13 M 10.5,1.5 L 13,4 L 10.5,6.5 M 13.5,8.5 V 10 A 2,2 0 0 1 11.5,12 H 3 M 5.5,9.5 L 3,12 L 5.5,14.5")
    // A pickaxe, as proof of work is mined: its head is a crescent, drawn filled, at the end of
    // its handle
    let private pickaxeIcon = lazy (Geometry.Parse "M 4.4,1.7 Q 13.6,2.4 14.3,11.6 Q 11,5 4.4,1.7 Z M 10.5,5.5 L 2,14")
    // Two opening quotation marks, drawn filled: a dot and a tail each
    let quoteIcon = lazy (Geometry.Parse "M 6.5,3 Q 2.5,4.5 2.5,9.5 M 4.5,8.5 A 2,2 0 1 1 4.5,12.5 A 2,2 0 1 1 4.5,8.5 M 13.5,3 Q 9.5,4.5 9.5,9.5 M 11.5,8.5 A 2,2 0 1 1 11.5,12.5 A 2,2 0 1 1 11.5,8.5")

    // Reposts are marked in green, as most clients mark them
    let private repostColor = SolidColorBrush(Color.FromRgb(87uy, 187uy, 138uy)) :> IBrush

    let icon (geometry: Lazy<Geometry>) (brush: IBrush) (size: float) (filled: bool) =
        Path.create [
            Path.data geometry.Value
            Path.width size
            Path.height size
            Path.stretch Stretch.Uniform
            Path.stroke brush
            Path.strokeThickness 1.5
            Path.strokeLineCap PenLineCap.Round
            Path.strokeJoin PenLineJoin.Round
            if filled then Path.fill brush
        ]

    /// The buttons under a note
    let private noteActions (event: FeedEvent) dispatch =
        let action (geometry: Lazy<Geometry>) (filled: bool) (tip: string) (msg: Msg) =
            Button.create [
                Button.content (icon geometry Colors.muted 16.0 filled)
                Button.padding (Thickness(8.0, 4.0))
                Button.background Brushes.Transparent
                ToolTip.tip tip
                Button.onClick (fun _ -> dispatch msg)
            ]
        StackPanel.create [
            StackPanel.orientation Orientation.Horizontal
            StackPanel.spacing 8.0
            StackPanel.children [
                action replyIcon false "Reply" (ReplyRequested event)
                action repostIcon false "Repost" (RepostRequested event)
                action quoteIcon true "Quote" (QuoteRequested event)
            ]
        ]

    /// The bits of proof of work of a note, with a pickaxe. It is always there, hidden for a note
    /// without, so the children after it keep their place.
    let private proofOfWorkBadge (bits: int option) =
        StackPanel.create [
            StackPanel.dock Dock.Right
            StackPanel.orientation Orientation.Horizontal
            StackPanel.spacing 3.0
            StackPanel.margin (Thickness(8.0, 0.0, 0.0, 0.0))
            StackPanel.verticalAlignment VerticalAlignment.Center
            StackPanel.isVisible bits.IsSome
            // The tooltip shows over the gap between the icon and the number too
            StackPanel.background Brushes.Transparent
            ToolTip.tip (bits |> Option.map (fun bits -> $"Proof of work: {bits} bits") |> Option.defaultValue "")
            StackPanel.children [
                icon pickaxeIcon Colors.proofOfWork 14.0 true
                TextBlock.create (Attrs.tinyText @ [
                    TextBlock.foreground Colors.proofOfWork
                    TextBlock.text (bits |> Option.map string |> Option.defaultValue "")
                ])
            ]
        ]

    // A click on a note's card opens its thread. The links, pictures and buttons in the card
    // mark their own presses handled, and so does the card of a note it quotes, so the card
    // around them ignores those. A press that moves before it is released is not a click.
    // FuncUI's handlers also see pointer events on their way down to the control pressed
    // (the tunnel phase), before that control does: the card only acts once they come back up.
    let private clickRadius = 6.0

    // The innermost note card under the pointer
    let private cardUnder (e: Avalonia.Interactivity.RoutedEventArgs) =
        match e.Source with
        | :? Visual as source ->
            source.GetSelfAndVisualAncestors()
            |> Seq.tryPick (function
                | :? Border as border when border.Classes.Contains "note-card" -> Some border
                | _ -> None)
        | _ -> None

    let private opensThreadOnClick (event: FeedEvent) dispatch : Types.IAttr<Border> list = [
        Border.classes [ "note-card" ]
        Border.onPointerPressed (fun e ->
            match cardUnder e with
            | Some card when e.Route = Avalonia.Interactivity.RoutingStrategies.Bubble && not e.Handled && e.GetCurrentPoint(card).Properties.IsLeftButtonPressed ->
                card.Tag <- box (e.GetPosition card)
                // The release comes back to the card wherever it happens
                e.Pointer.Capture card
                e.Handled <- true
            | _ -> ())
        Border.onPointerReleased (fun e ->
            match cardUnder e with
            | Some card when e.Route = Avalonia.Interactivity.RoutingStrategies.Bubble && not e.Handled ->
                match card.Tag with
                | :? Point as pressedAt ->
                    card.Tag <- null
                    e.Pointer.Capture null
                    let releasedAt = e.GetPosition card
                    if abs (releasedAt.X - pressedAt.X) < clickRadius && abs (releasedAt.Y - pressedAt.Y) < clickRadius then
                        e.Handled <- true
                        dispatch (ViewThread event)
                | _ -> ()
            | _ -> ())
    ]

    /// A note as a card: its author's picture and name, its date, its content, the buttons under
    /// it and its context menu. The notes it quotes are drawn inside it as the same card, on the
    /// quote background, down to maxQuoteDepth; deeper quotes are drawn as a short box.
    /// `quoteDepth` is 0 for a note, 1 for a note it quotes, and so on. `bar`, when given, is
    /// drawn under the content in place of the buttons. A click on the card opens the note's thread.
    let rec noteCard dispatch (row: FeedRow) (quoteDepth: int) (author: UserProfile option) (bar: Types.IView option) (event: FeedEvent) : Types.IView<Border> =
        let authorBytes = NostrService.authorIdToBytes event.Author
        let hasPicture = author |> Option.exists (fun p -> p.PictureData.IsSome || p.Picture.IsSome)
        // A quoted note's AuthorName is set once, when it arrives: its profile may be newer
        let name =
            author
            |> Option.bind (fun p -> p.DisplayName |> Option.orElse p.Name)
            |> Option.orElse event.AuthorName
        let isQuote = quoteDepth > 0
        let isRepost = event.Kind = Kind.Repost
        let quoteView =
            if quoteDepth >= maxQuoteDepth then None
            else
                Some (fun (quoted: FeedEvent) ->
                    let quotedAuthor = row.Profiles |> Map.tryFind (NostrService.authorIdToBytes quoted.Author)
                    noteCard dispatch row (quoteDepth + 1) quotedAuthor None quoted :> Types.IView)
        let clicks =
            let pictures =
                contentParts event.Content
                |> List.choose (function Content.ImagePart url -> Some url | _ -> None)
                |> List.distinct
            { Key = EventId.toHex event.Id
              OpenPicture = fun url -> dispatch (ViewImage (pictures, url))
              OpenVideo = fun url -> dispatch (ViewVideo url)
              OpenHashtag = fun tag -> dispatch (ViewHashtag tag)
              OpenAuthor = fun author relays -> dispatch (ViewMention (author, relays))
              Pictures = row.Pictures
              Media = event.Media }

        Border.create ((if isQuote then Attrs.quotedEvent else Attrs.feedEvent) @ opensThreadOnClick event dispatch @ [
            Border.margin (Thickness(0.0, 5.0))
            Border.contextMenu (eventContextMenu event dispatch)
            Border.child (
                DockPanel.create [
                    DockPanel.children [
                        // The author's picture, and under a reposter's the repost icon
                        StackPanel.create [
                            StackPanel.dock Dock.Left
                            StackPanel.margin (Thickness(0.0, 0.0, 10.0, 0.0))
                            StackPanel.spacing 6.0
                            StackPanel.children [
                                // A click on the picture opens the author's page, not the thread
                                Border.create (Attrs.avatar @ Common.opensOnClick (AuthorId.toHex event.Author) (fun () -> dispatch (ViewAuthor event.Author)) @ [
                                    Border.background (if hasPicture then Brushes.Transparent :> IBrush else Colors.avatarFromBytes authorBytes)
                                    Border.clipToBounds true
                                    Border.child (
                                        if hasPicture then
                                            profileImage author Dimensions.avatarSize Dimensions.avatarSize Stretch.UniformToFill
                                            :> Types.IView
                                        else
                                            TextBlock.create (Attrs.avatarText @ [
                                                TextBlock.text (
                                                    name
                                                    |> Option.map (fun n -> if n.Length > 0 then n.[0..0].ToUpper() else "?")
                                                    |> Option.defaultValue "?"
                                                )
                                            ])
                                    )
                                ])
                                if isRepost then
                                    Border.create [
                                        Border.horizontalAlignment HorizontalAlignment.Center
                                        Border.background Brushes.Transparent
                                        ToolTip.tip "A repost: the note it shares is under the reposter's name"
                                        Border.child (icon repostIcon repostColor 18.0 false)
                                    ]
                            ]
                        ]
                        StackPanel.create [
                            StackPanel.orientation Orientation.Vertical
                            StackPanel.spacing 5.0
                            StackPanel.children [
                                DockPanel.create [
                                    DockPanel.children [
                                        TextBlock.create [
                                            TextBlock.dock Dock.Left
                                            TextBlock.fontWeight FontWeight.SemiBold
                                            TextBlock.textTrimming TextTrimming.CharacterEllipsis
                                            TextBlock.text (
                                                name
                                                |> Option.defaultValue (
                                                    let npub = NostrService.formatAuthorId event.Author
                                                    npub[..15] + "..."
                                                )
                                            )
                                        ]
                                        if isRepost then
                                            TextBlock.create (Attrs.tinyText @ [
                                                TextBlock.dock Dock.Left
                                                TextBlock.margin (Thickness(6.0, 0.0, 0.0, 0.0))
                                                TextBlock.verticalAlignment VerticalAlignment.Center
                                                TextBlock.foreground repostColor
                                                TextBlock.text "reposted"
                                            ])
                                        proofOfWorkBadge event.ProofOfWork
                                        // How old the note is; its date on hover
                                        TextBlock.create (Attrs.tinyText @ [
                                            TextBlock.margin (Thickness(8.0, 0.0, 0.0, 0.0))
                                            TextBlock.verticalAlignment VerticalAlignment.Center
                                            TextBlock.horizontalAlignment HorizontalAlignment.Left
                                            Common.ageText event.CreatedAt
                                            ToolTip.tip (Common.fullDate event.CreatedAt)
                                        ])
                                    ]
                                ]
                                renderContent row.Profiles row.Events row.Previews quoteView clicks event.Content
                                match bar with
                                | Some bar -> bar
                                | None when acceptsActions event -> noteActions event dispatch
                                | None -> ()
                            ]
                        ]
                    ]
                ]
            )
        ])

    // Takes only dispatch besides the row: the feed list keeps this view from its first render
    let feedRowView dispatch (row: FeedRow) =
        noteCard dispatch row 0 row.Author None row.Event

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

    /// What a kind of event is, in words
    let kindName (kind: Kind) =
        match int kind with
        | 0 -> "Profile"
        | 1 -> "Note"
        | 3 -> "Follow list"
        | 4 -> "Direct message"
        | 5 -> "Deletion"
        | 6 -> "Repost"
        | 7 -> "Reaction"
        | 1059 -> "Gift wrap"
        | 1111 -> "Comment"
        | 9734 -> "Zap request"
        | 9735 -> "Zap"
        | 9802 -> "Highlight"
        | 10000 -> "Mute list"
        | 10001 -> "Pinned notes"
        | 10002 -> "Relay list"
        | 10003 -> "Bookmarks"
        | 10063 -> "Media servers"
        | 30023 -> "Article"
        | _ when System.Enum.IsDefined kind -> $"{kind}"
        | number -> $"Kind {number}"

    // The events a note card draws: Event Info shows the others' contents in words
    let private drawnAsNote (kind: Kind) =
        kind = Kind.Text || kind = Kind.Repost || kind = Kind.Comment || kind = Kind.Highlight

    // A FeedEvent keeps its event as JSON only. Read once for each, as the view is drawn again and again.
    let private signedEvents = System.Runtime.CompilerServices.ConditionalWeakTable<string, Event option>()

    let private signedEvent (event: FeedEvent) =
        signedEvents.GetValue(event.RawJson, fun json ->
            Thoth.Json.Net.Decode.fromString Event.Decode.event json |> Result.toOption)

    /// The app an event was published with, as its "client" tag says (NIP-89): its name, and the
    /// address of the app's handler information (kind 31990) as an naddr, when the tag gives one.
    /// The author's app writes the tag, so it can say anything, or nothing.
    let private clientOf (event: FeedEvent) =
        // ["client", name, "31990:<pubkey>:<d>", relay]
        let handler (rest: string list) =
            match rest with
            | address :: hints ->
                match address.Split(':', 3) with
                | [| kind; pubkey; identifier |] ->
                    match System.Int32.TryParse kind, AuthorId.parse pubkey with
                    | (true, kind), Ok author ->
                        let relays = hints |> List.filter (System.String.IsNullOrWhiteSpace >> not) |> List.truncate 1
                        Some (Shareable.encodeNaddr (enum<Kind> kind, author, identifier, relays))
                    | _ -> None
                | _ -> None
            | [] -> None
        signedEvent event
        |> Option.bind (fun signed ->
            signed.Tags
            |> List.tryPick (function
                | Tag ("client", name :: rest) when not (System.String.IsNullOrWhiteSpace name) -> Some (name.Trim(), handler rest)
                | _ -> None))

    // A line of a card: what, in bold, then its value, which can be selected
    let private infoRow (label: string) (value: string) : Types.IView =
        DockPanel.create [
            DockPanel.children [
                TextBlock.create [
                    TextBlock.dock Dock.Left
                    TextBlock.width 120.0
                    TextBlock.fontWeight FontWeight.SemiBold
                    TextBlock.textTrimming TextTrimming.CharacterEllipsis
                    TextBlock.text label
                    ToolTip.tip label
                ]
                SelectableTextBlock.create [
                    SelectableTextBlock.textWrapping TextWrapping.Wrap
                    SelectableTextBlock.text value
                ]
            ]
        ]

    /// What an event that is not a note says, in words: the fields of a profile, the relays of a
    /// relay list, what a reaction or a zap is for... An event of another kind says what it is only.
    let private contentsCard (store: DomainStore) dispatch (event: FeedEvent) : Types.IView =
        let name = kindName event.Kind
        let signed = signedEvent event
        let tags = signed |> Option.map _.Tags |> Option.defaultValue []
        let tagValues key = tags |> List.choose (function Tag (k, value :: _) when k = key -> Some value | _ -> None)
        // The note a reaction or a zap is for: the last "e" tag (NIP-25)
        let noteOf () =
            tagValues "e" |> List.tryLast |> Option.bind (EventId.parse >> Result.toOption)
        let noteRows () =
            match noteOf () with
            | Some note -> [ Common.copyableField "For the note" (Shareable.encodeNote note) false ]
            | None -> []
        match event.Kind with
        | Kind.Metadata ->
            let fields =
                match Thoth.Json.Net.Decode.fromString Profile.Decode.profile event.Content with
                | Ok profile ->
                    [ "name", profile.Name; "about", profile.About; "picture", profile.Picture ]
                    @ (profile.Additional |> List.map (fun (key, value) -> key, value.ToString()))
                    |> List.filter (snd >> System.String.IsNullOrWhiteSpace >> not)
                | Error _ -> []
            Common.infoCard name []
                (if fields.IsEmpty then "Its content is not a profile the app can read: see its JSON below."
                 else "The fields of the profile, as its content writes them (NIP-01, NIP-24). A newer profile replaces it.")
                [ for key, value in fields -> infoRow key value ]
        | Kind.Contacts ->
            let follows = tagValues "p" |> List.distinct
            Common.infoCard name [] $"The accounts its author follows (NIP-02): it names {follows.Length}. A newer follow list replaces it." []
        | Kind.RelayList ->
            let relays = Tag.findRelayList tags
            let usage = function ReadWrite -> "read and write" | ReadOnly -> "read" | WriteOnly -> "write"
            Common.infoCard name []
                $"The relays its author writes to and reads from (NIP-65): {relays.Length}. A click on one shows its page."
                [ for uri, marker in relays do
                      let relay = uri.OriginalString
                      Common.relayRow relay (DomainStore.relayDocument relay store) (fun () -> dispatch (ViewRelay relay)) [
                          TextBlock.create (Attrs.caption @ [
                              TextBlock.width 100.0
                              TextBlock.verticalAlignment VerticalAlignment.Center
                              TextBlock.text (usage marker)
                          ])
                      ] ]
        | Kind.BlossomServerList ->
            let servers = signed |> Option.map Blossom.serversOf |> Option.defaultValue []
            Common.infoCard name []
                $"The servers its author keeps their pictures and videos on, the one they trust most first (BUD-03): {servers.Length}."
                [ for server in servers -> infoRow "Server" (Blossom.serverText server) ]
        | Kind.Reaction ->
            let reaction = match event.Content.Trim() with "" | "+" -> "👍 (a like)" | "-" -> "👎 (a dislike)" | content -> content
            Common.infoCard name [] "A reaction to a note (NIP-25): \"+\" is a like, \"-\" a dislike, and anything else an emoji."
                (infoRow "Reaction" reaction :: noteRows ())
        | Kind.ZapReceipt ->
            let zap = signed |> Option.bind NostrService.zapOf
            Common.infoCard name []
                "A zap receipt (NIP-57): the recipient's Lightning wallet service signs it once the invoice is paid. Who paid is the author of the zap request it carries."
                [ match zap with
                  | Some zap ->
                      infoRow "Amount" $"""{zap.Sats.ToString("N0")} sats"""
                      match zap.Sender with
                      | Some sender -> Common.copyableField "Paid by" (NostrService.formatAuthorId sender) false
                      | None -> ()
                      if not (System.String.IsNullOrWhiteSpace zap.Comment) then infoRow "Comment" zap.Comment
                  | None -> ()
                  yield! noteRows () ]
        | Kind.Delete ->
            let deleted = tagValues "e"
            Common.infoCard name [] $"Its author asks relays to delete events of theirs (NIP-09): {deleted.Length}." [
                for id in deleted -> infoRow "Event" id
            ]
        | kind ->
            Common.infoCard name [] $"An event of kind {int kind}, which the app does not show otherwise. What it says is in its JSON below." []

    /// The details of an event: a note as the feed draws it, or what another event says, then
    /// cards of what can be copied: its ids, its author, the relays it came from and the event
    /// itself. Shown in place of the feed or the page it was opened from until Back.
    let eventInfoView (store: DomainStore) (model: Model) dispatch : Types.IView option =
        model.EventInfo
        |> Option.map (fun event ->
            let field label value = Common.copyableField label value false
            let kindText = kindName event.Kind
            let isNote = drawnAsNote event.Kind
            let createdAt = event.CreatedAt.ToString("yyyy-MM-dd HH:mm:ss 'UTC'")
            // With a few of the relays only, so it stays short enough to share and its QR code readable
            let nevent = Shareable.encodeNevent (event.Id, List.truncate 3 event.Relays, Some event.Author, Some event.Kind)
            let row = lazy (feedRow store model event)

            let header =
                DockPanel.create [
                    DockPanel.dock Dock.Top
                    DockPanel.margin (Spacing.bottom 6.0)
                    DockPanel.children [
                        Button.create [
                            Button.dock Dock.Left
                            Button.content "← Back"
                            Button.margin (Thickness(0.0, 0.0, 12.0, 0.0))
                            Button.onClick (fun _ -> dispatch CloseEventInfo)
                        ]
                        TextBlock.create (Attrs.subheading @ [
                            TextBlock.verticalAlignment VerticalAlignment.Center
                            TextBlock.text "Event Info"
                        ])
                    ]
                ]

            let client = clientOf event

            // Under the note, in place of its buttons
            let summary =
                let via = client |> Option.map (fun (name, _) -> $"  ·  via {name}") |> Option.defaultValue ""
                TextBlock.create (Attrs.tinyText @ [
                    TextBlock.margin (Spacing.top 4.0)
                    TextBlock.text $"Kind {int event.Kind} ({kindText})  ·  {createdAt}{via}"
                ])

            let ids =
                let names =
                    if event.Relays.IsEmpty then "its author and its kind"
                    else "its author, its kind and up to 3 of the relays it was seen on"
                let clientText =
                    match client with
                    | Some _ -> " The client is the app it was published with, as the app wrote in it (NIP-89)."
                    | None -> " It does not say what app it was published with."
                Common.infoCard (if isNote then "Note" else "Event") []
                    $"Its id, and a pointer to it (nevent) that also names {names}.{clientText}"
                    [ Common.withQrCode nevent [
                          field "nevent (bech32)" nevent
                          if isNote then field "note (bech32)" (Shareable.encodeNote event.Id)
                          field "Hex" (EventId.toHex event.Id)
                          Common.sideBySide
                              (field $"Kind ({kindText})" (string (int event.Kind)))
                              (field "Created at" createdAt)
                      ]
                      match client with
                      | Some (name, handler) ->
                          field "Client" name
                          // The app's own event (kind 31990): what it is, and the kinds it shows
                          match handler with
                          | Some naddr -> field "Client's handler information (naddr)" naddr
                          | None -> ()
                      | None -> () ]

            let author =
                let name =
                    profileOf store model event.Author
                    |> Option.bind (fun p -> p.DisplayName |> Option.orElse p.Name)
                    |> Option.orElse event.AuthorName
                Common.infoCard "Author"
                    [ Button.create [
                          Button.content "View author"
                          Button.onClick (fun _ -> dispatch (ViewAuthor event.Author))
                      ] ]
                    (match name with
                     | Some name -> $"The public key of {name}, who signed it."
                     | None -> "The public key of who signed it.")
                    [ field "npub (bech32)" (NostrService.formatAuthorId event.Author)
                      field "Hex" (AuthorId.toHex event.Author) ]

            let relays =
                Common.infoCard $"Seen on relays ({event.Relays.Length})" []
                    (if event.Relays.IsEmpty then
                        "No relay has sent it yet: it was loaded from this computer. The relays are being asked for it."
                     else
                        "The relays that sent it. They are asked for it again while this page is open, so more can show up. A click on one shows its page.")
                    [ for relay in event.Relays do
                          Common.relayRow relay (DomainStore.relayDocument relay store) (fun () -> dispatch (ViewRelay relay)) [ Common.copyButton relay ] ]

            let raw =
                // A repost's FeedEvent holds a link to the note it reposts in place of its content
                let content = signedEvent event |> Option.map _.Content |> Option.defaultValue event.Content
                let what = if isNote then "note" else kindText.ToLowerInvariant()
                Common.infoCard "Signed event" []
                    (if content = "" then $"The {what} as its author signed it: the whole event in JSON (NIP-01). Its content is empty."
                     else $"The {what} as its author signed it: its content, and the whole event in JSON (NIP-01).")
                    [ if content <> "" then field "Content" content
                      field "JSON" event.RawJson ]

            let page =
                ScrollViewer.create [
                    ScrollViewer.verticalScrollBarVisibility ScrollBarVisibility.Auto
                    ScrollViewer.content (
                        StackPanel.create [
                            StackPanel.orientation Orientation.Vertical
                            StackPanel.spacing 12.0
                            // Room for the scroll bar
                            StackPanel.margin (Thickness(0.0, 0.0, 16.0, 12.0))
                            StackPanel.children [
                                if isNote then
                                    noteCard dispatch row.Value 0 row.Value.Author (Some summary) event
                                else
                                    contentsCard store dispatch event
                                ids
                                author
                                relays
                                raw
                            ]
                        ]
                    )
                ]
                // A new page for each note, which starts at the top
                |> View.withKey (EventId.toHex event.Id)

            DockPanel.create [
                DockPanel.children [ header; page ]
            ]
            :> Types.IView)

    let view (store: DomainStore) (model: Model) dispatch =
        let rows =
            model.Events |> List.map (feedRow store model)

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

        // The banner of new notes goes over the notes
        Panel.create [
            Panel.children [
                feedContent

                if not model.HeldEvents.IsEmpty then
                    newNotesBanner model.HeldEvents.Length dispatch
            ]
        ]
