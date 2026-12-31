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

/// An article's picture (NIP-23): as wide as the text and as tall as its shape makes it, as
/// njump.me draws it, but in a frame no taller than three quarters of its width, nor than 600. A
/// taller picture is cut equally at its top and bottom, by up to 30% of its height: cut more, it
/// could lose its meaning. One still too tall then is drawn narrower, centered, cut by 30%.
type CoverPicture() as this =
    inherit Image()

    static let frameRatio = 0.75
    static let maxFrameHeight = 600.0
    static let maxCut = 0.3

    do
        this.Stretch <- Stretch.UniformToFill
        this.HorizontalAlignment <- HorizontalAlignment.Center

    /// The size a picture of `picture`'s size is drawn at, given the width there is
    static member Frame(width: float, picture: Size) : Size =
        if picture.Width <= 0.0 || picture.Height <= 0.0 then Size()
        else
            let width = if System.Double.IsInfinity width then picture.Width else width
            let ratio = picture.Height / picture.Width
            let natural = width * ratio
            let tallest = min (width * frameRatio) maxFrameHeight
            if natural <= tallest then Size(width, natural)
            elif tallest / natural >= 1.0 - maxCut then Size(width, tallest)
            else Size(tallest / ((1.0 - maxCut) * ratio), tallest)

    // Until its picture loads it takes no room
    override this.MeasureOverride(available: Size) =
        match this.Source with
        | null -> Size()
        | source -> CoverPicture.Frame(available.Width, source.Size)

    // Its frame, which the picture fills, cut equally on both sides (UniformToFill)
    override _.ArrangeOverride(finalSize: Size) = finalSize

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
            try Some (PictureDecoding.decode (PictureDecoding.ToWidth pixels) bytes)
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

    // The letter a profile picture shows without a picture: the first of the name, "?" without one.
    // A text element, not a char: a name may start with an emoji, two chars.
    let private initialOf (name: string option) =
        name
        |> Option.map _.Trim()
        |> Option.filter ((<>) "")
        |> Option.map (fun name -> System.Globalization.StringInfo.GetNextTextElement(name, 0).ToUpperInvariant())
        |> Option.defaultValue "?"

    /// A round profile picture, `size` across: the picture (its bytes when the app has them, else
    /// its URL) over the author's own color, which shows while it loads or if it fails, or without
    /// one the first letter of `name` on that color. Every profile picture of the app is drawn
    /// here. The image is keyed by its source: FuncUI runs an image's init once, and a picture
    /// that changed while shown kept the old one. `attrs` go on its Border, such as a click.
    let profilePictureOf (size: float) (author: AuthorId option) (name: string option) (data: byte[] option) (url: string option) (attrs: Types.IAttr<Border> list) : Types.IView<Border> =
        Border.create (attrs @ [
            Border.width size
            Border.height size
            Border.cornerRadius (CornerRadius (size / 2.0))
            Border.clipToBounds true
            Border.background (
                match author with
                | Some author -> Colors.avatarFromBytes (AuthorId.toBytes author)
                | None -> Colors.borderColor)
            Border.child (
                match data, url with
                | Some bytes, _ ->
                    imageFromBytes bytes size size Stretch.UniformToFill |> View.withKey $"picture:{size}:bytes:{url}" :> Types.IView
                | None, Some url ->
                    imageFromUrl url size size Stretch.UniformToFill |> View.withKey $"picture:{size}:{url}" :> Types.IView
                | None, None ->
                    // Attrs.avatarText without its size: given twice, a redraw could keep the other
                    TextBlock.create [
                        TextBlock.horizontalAlignment HorizontalAlignment.Center
                        TextBlock.verticalAlignment VerticalAlignment.Center
                        TextBlock.foreground Colors.buttonText
                        TextBlock.fontWeight FontWeight.Bold
                        TextBlock.fontSize (size * 0.4)
                        TextBlock.text (initialOf name)
                    ])
        ])

    /// The name a profile shows: its display name, else its name (the first of them not blank)
    let profileName (profile: UserProfile) =
        [ profile.DisplayName; profile.Name ] |> List.choose id |> List.tryFind (System.String.IsNullOrWhiteSpace >> not)

    /// An author's profile picture, from their profile as shown (`profileOf`: without its picture
    /// when profile pictures are not displayed). `author` is None for no one known (an anonymous zap).
    let profilePicture (size: float) (author: AuthorId option) (profile: UserProfile option) (attrs: Types.IAttr<Border> list) : Types.IView<Border> =
        profilePictureOf size author (profile |> Option.bind profileName) (profile |> Option.bind _.PictureData) (profile |> Option.bind _.Picture) attrs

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

    /// "Open with", and under it Settings > Content's applications: each opens in the browser
    /// what `code` (NIP-19) names, its URI followed by the code. Without applications, it says
    /// where to add them.
    let openWithItem (apps: ExternalApp list) (code: string) : Types.IView =
        MenuItem.create [
            MenuItem.header "Open with"
            MenuItem.viewItems [
                match apps with
                | [] ->
                    yield MenuItem.create [
                        MenuItem.header "No applications yet: add them in App settings > Content"
                        MenuItem.isEnabled false
                    ]
                | apps ->
                    for app in apps do
                        let url = ExternalApp.urlFor code app
                        yield MenuItem.create [
                            MenuItem.header app.Name
                            ToolTip.tip url
                            // An item keeps its first handler, and may show another application or event later
                            MenuItem.onClick ((fun _ -> openUrlInBrowser url), SubPatchOptions.OnChangeOf url)
                        ]
            ]
        ]

    /// A menu with "Open with" alone, for what has no other menu: an author's page, a list's...
    let openWithMenu (apps: ExternalApp list) (code: string) : Types.IView<ContextMenu> =
        ContextMenu.create [ ContextMenu.viewItems [ openWithItem apps code ] ]

    /// The menu of what opens a page: "Open here" and "Open right" (`Common.openingItems`), then
    /// "Open with" for the event `code` names
    let openingMenu (key: string) (opens: Opening -> unit) (apps: ExternalApp list) (code: string) : Types.IView<ContextMenu> =
        ContextMenu.create [
            ContextMenu.viewItems [ yield! Common.openingItems key opens; Separator.create []; openWithItem apps code ] ]

    /// What clicks in a note's content do: a picture opens in the image viewer, with the note's
    /// other pictures, a video in the video player, a hashtag opens the notes tagged with it, and
    /// a mention its author's page, looked for on the relays the mention names too, where an
    /// `Opening` says (`Common.opensPage`). `Key` names the note, so a control reused for another
    /// note gets its clicks. `Pictures` says which pictures the content shows, and `Media` what
    /// the note says of the files it links to.
    type private ContentClicks = {
        Key: string
        OpenPicture: string -> unit
        OpenVideo: string -> unit
        OpenHashtag: string -> Opening -> unit
        OpenAuthor: AuthorId -> string list -> Opening -> unit
        /// A link to what a NIP-19 code names (`Markdown.NostrLink`): the pointer came over it, or
        /// it was clicked
        LinkHovered: Content.ContentPart -> unit
        OpenLinked: Content.ContentPart -> Opening -> unit
        /// The notes the content's links name that the row holds, by `quoteKey`, for their tips
        Linked: Map<byte[], FeedEvent>
        Pictures: PictureSettings
        Media: Map<string, Map<string, string>>
        /// The pictures of the custom emoji (NIP-30) the content writes, by shortcode
        Emoji: Map<string, string> }

    let private opensPicture (clicks: ContentClicks) (url: string) =
        Common.opensOnClick $"{clicks.Key} {url}" (fun () -> clicks.OpenPicture url)

    // Parsed content of each note, kept while its content string is alive: its Markdown blocks,
    // and the content parts in them
    let private parsedContent =
        System.Runtime.CompilerServices.ConditionalWeakTable<string, Markdown.Block list * Content.ContentPart list * Content.ContentPart list>()

    let private parsed (content: string) =
        parsedContent.GetValue(content, fun content ->
            let blocks = Markdown.parse content
            blocks, Markdown.parts blocks, Markdown.linked blocks)

    let private contentBlocks (content: string) = let blocks, _, _ = parsed content in blocks

    let private contentParts (content: string) = let _, parts, _ = parsed content in parts

    /// What the links of a note's content name (`Markdown.NostrLink`): profiles, notes, events
    /// by their address
    let private contentLinks (content: string) = let _, _, linked = parsed content in linked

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
        | 13 -> "Seal"
        | 14 -> "Chat message"
        | 15 -> "File message"
        | 16 -> "Generic repost"
        | 1059 -> "Gift wrap"
        | 1111 -> "Comment"
        | 9734 -> "Zap request"
        | 9735 -> "Zap"
        | 9802 -> "Highlight"
        | 10000 -> "Mute list"
        | 10001 -> "Pinned notes"
        | 10002 -> "Relay list"
        | 10003 -> "Bookmarks"
        | 10007 -> "Search relays"
        | 10050 -> "Message relays"
        | 10063 -> "Media servers"
        | 30023 -> "Article"
        | _ when System.Enum.IsDefined kind -> $"{kind}"
        | number -> $"Kind {number}"

    /// The key under which the feed keeps an event quoted by its address (an naddr): the
    /// address's text in UTF-8 (`Event.address`), longer than an event's id, so the two never meet
    let addressKey (address: string) = System.Text.Encoding.UTF8.GetBytes address

    /// Where the feed keeps what a part of a note quotes (`Model.EventCache`, `QuotedNotes`, a
    /// row's `Events`): a note by its id, an event quoted by its address by `addressKey`. None for
    /// the parts that quote nothing.
    let quoteKey (part: Content.ContentPart) : byte[] option =
        match part with
        | Content.EventPart (eventId, _, _) -> Some (EventId.toBytes eventId)
        | Content.AddressPart (kind, author, identifier, _) -> Some (addressKey (Event.address kind author identifier))
        | _ -> None


    // A note's first links get a preview card, the others are shown as plain links:
    // a card per link made notes with many links thousands of pixels tall.
    let private maxPreviewCards = 2

    let private previewCardUrls (parts: Content.ContentPart list) =
        parts
        |> List.choose (function Content.UrlPart url -> Some url | _ -> None)
        |> List.distinct
        |> List.truncate maxPreviewCards

    /// The links of a note's content that get a preview card
    let previewUrlsOf (content: string) = previewCardUrls (contentParts content)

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
    /// with it (`Common.opensPage`), whose handlers are replaced with the tag.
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
                    ToolTip.tip $"Notes tagged #{tag}"
                    yield! Common.opensPage $"{clicks.Key} {tag}" (clicks.OpenHashtag tag)
                ])
        ]

    /// A mention, drawn as a link in the line of the text around it: it opens the author's page
    /// (`Common.opensPage`), whose handlers are replaced with the mention.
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
                    ToolTip.tip "View profile"
                    yield! Common.opensPage $"""{clicks.Key} {AuthorId.toHex author} {String.concat " " relays}""" (clicks.OpenAuthor author relays)
                ])
        ]

    // A note's first words, on one line, for a tip
    let private firstWords (text: string) =
        let line = System.Text.RegularExpressions.Regex.Replace(text, @"\s+", " ").Trim()
        if line.Length <= 140 then line else line.Substring(0, 140).TrimEnd() + "…"

    /// A link to what a NIP-19 code names (`Markdown.NostrLink`), drawn as its own text in the line
    /// of the text around it, as a Markdown link is: a profile opens its page, a note or an
    /// article its thread, another event its author's page. Its tip says what it names, with
    /// the note's first words or the article's title once loaded: the note is asked for as the
    /// pointer comes over it, so a click opens it at once. FuncUI keeps the handlers a control
    /// was created with: they are replaced with the target.
    let private inlineNostrLink
        (profileCache: Map<byte[], UserProfile>)
        (clicks: ContentClicks)
        (label: string)
        (target: Content.ContentPart)
        (emphasis: Markdown.Emphasis) =
        let nameOf (author: AuthorId) = (mentionText profileCache author).TrimStart '@'
        let loaded = quoteKey target |> Option.bind (fun key -> clicks.Linked |> Map.tryFind key)
        let tip =
            match target, loaded with
            | Content.MentionPart (author, _), _ -> $"{nameOf author}'s profile"
            | Content.EventPart _, Some note -> $"{nameOf note.Author}: {firstWords note.Content}"
            | Content.EventPart (_, _, Some author), None -> $"A note by {nameOf author}"
            | Content.EventPart (_, _, None), None -> "A note"
            | Content.AddressPart (Kind.Article, _, _, _), Some article ->
                let title = article.Article |> Option.bind _.Title |> Option.defaultWith (fun () -> firstWords article.Content)
                $"{nameOf article.Author}: {title}"
            | Content.AddressPart (Kind.Article, author, _, _), None -> $"An article by {nameOf author}"
            | Content.AddressPart (kind, author, _, _), _ -> $"{kindName kind} by {nameOf author}: opens their page"
            | _ -> ""
        let key =
            match target with
            | Content.MentionPart (author, _) -> AuthorId.toHex author
            | _ -> quoteKey target |> Option.map System.Convert.ToHexString |> Option.defaultValue ""
        InlineUIContainer.create [
            InlineUIContainer.baselineAlignment BaselineAlignment.TextBottom
            InlineUIContainer.child (
                TextBlock.create [
                    TextBlock.text label
                    TextBlock.margin inLine
                    TextBlock.foreground Colors.link
                    if emphasis.Bold then TextBlock.fontWeight FontWeight.Bold
                    if emphasis.Italic then TextBlock.fontStyle FontStyle.Italic
                    ToolTip.tip tip
                    TextBlock.onPointerEntered ((fun _ -> clicks.LinkHovered target), SubPatchOptions.OnChangeOf $"{clicks.Key} {key}")
                    yield! Common.opensPage $"{clicks.Key} {key}" (clicks.OpenLinked target)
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

    // A custom emoji in a note's text is a little taller than its letters, as other clients draw them
    let private inlineEmojiHeight = 20.0

    /// A custom emoji (NIP-30), drawn as its picture in the line of the text around it
    let private inlineEmoji (clicks: ContentClicks) (shortcode: string) (url: string) =
        InlineUIContainer.create [
            InlineUIContainer.baselineAlignment BaselineAlignment.TextBottom
            InlineUIContainer.child (
                Border.create [
                    Border.margin inLine
                    ToolTip.tip $":{shortcode}:"
                    // On the line its bottom is the text's, under the letters: lifted, it sits on their middle
                    Border.child (Common.customEmoji clicks.Pictures.NotePictures inlineEmojiHeight 3.0 shortcode url)
                ])
        ]

    /// A text of a note as runs, with the custom emoji it writes as their pictures. Without note
    /// pictures, a custom emoji stays its :shortcode:, a run as the rest.
    let private textRuns (clicks: ContentClicks) (text: string) (emphasis: Markdown.Emphasis) : Types.IView list =
        let emoji = if clicks.Pictures.NotePictures = DoNotDisplay then Map.empty else clicks.Emoji
        CustomEmoji.split emoji text
        |> List.map (function
            | CustomEmoji.Text text -> Run.create (Run.text text :: emphasized emphasis) :> Types.IView
            | CustomEmoji.Emoji (shortcode, url) -> inlineEmoji clicks shortcode url)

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
                    textRuns clicks text emphasis
                | Markdown.Part (Content.HashtagPart tag, emphasis) ->
                    [ inlineHashtag clicks tag emphasis ]
                | Markdown.Part (Content.MentionPart (authorId, relays), emphasis) ->
                    [ inlineMention clicks (mentionText profileCache authorId) authorId relays emphasis ]
                | Markdown.Code code ->
                    [ inlineCode code ]
                | Markdown.Link (label, url, emphasis) ->
                    [ inlineLink label url emphasis ]
                | Markdown.NostrLink (label, target, emphasis) ->
                    [ inlineNostrLink profileCache clicks label target emphasis ]
                | Markdown.Part _ -> [])
            |> List.concat
        if runs.IsEmpty then None
        else Some (TextBlock.create (Attrs.wrappedText @ noteText @ style @ [ TextBlock.inlines runs ]))

    /// A short card of a quoted note: its author and first lines (an article's title), or that it
    /// has not arrived. Drawn for a quote too deep to draw in full, for an event quoted by its
    /// address whose kind no card draws, and in the compose box for the notes it quotes. `part`
    /// is the quote, as the text writes it.
    let shortQuoteCard (profileOf: AuthorId -> UserProfile option) (quoted: FeedEvent option) (part: Content.ContentPart) (lines: int) : Types.IView =
        let nameOf (author: AuthorId) (known: string option) =
            profileOf author
            |> Option.bind (fun p -> p.DisplayName |> Option.orElse p.Name)
            |> Option.orElse known
            |> Option.defaultWith (fun () -> (NostrService.formatAuthorId author)[..15] + "...")
        let heading, text =
            match quoted, part with
            | Some quoted, _ ->
                nameOf quoted.Author quoted.AuthorName,
                quoted.Article |> Option.bind _.Title |> Option.defaultValue quoted.Content
            // The naddr names its author: the card says whose it is
            | None, Content.AddressPart (kind, author, identifier, relays) ->
                let code = (Shareable.encodeNaddr (kind, author, identifier, relays))[..20] + "..."
                let what = kindName kind
                nameOf author None,
                if kind = Kind.Article then $"{what} not loaded yet: {code}"
                else $"{what}, which the app does not show in a note: {code}"
            | None, Content.EventPart (eventId, _, _) -> "Quoted note", "Not loaded yet: " + (Shareable.encodeNote eventId)[..20] + "..."
            | None, _ -> "Quoted note", ""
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
        | Content.InvoicePart invoice -> LightningInvoice.card invoice
        | Content.OfferPart offer -> LightningInvoice.offerCard offer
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
        | Content.EventPart _ | Content.AddressPart _ ->
            match quoteKey part |> Option.bind (fun key -> Map.tryFind key eventCache), quoteView with
            | Some quoted, Some quoteView -> quoteView quoted
            | quoted, _ ->
                // A quote too deep to draw in full, or one that has not arrived
                let profileOf (author: AuthorId) = profileCache |> Map.tryFind (NostrService.authorIdToBytes author)
                shortQuoteCard profileOf quoted part 3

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
            | Markdown.Link _
            | Markdown.NostrLink _ ->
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

    /// A heading's text: bold, larger for the first three levels, which alone take the
    /// headings' color; the others are the text's own color, as they are mostly labels
    let private headingStyle (level: int) : Types.IAttr<TextBlock> list =
        let size = match level with 1 -> 22.0 | 2 -> 19.0 | 3 -> 17.0 | _ -> 15.0
        [ TextBlock.fontSize size
          TextBlock.fontWeight FontWeight.Bold
          if level <= 3 then TextBlock.foreground Colors.heading ]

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

    /// An article's picture, in its frame (`CoverPicture`), a small one enlarged. Its height is
    /// known once it loads: what is below it moves down then.
    let private coverImage (click: ContentClicks) (url: string) =
        Border.create (opensPicture click url @ [
            Border.margin (Thickness(0.0, 8.0))
            Border.horizontalAlignment HorizontalAlignment.Center
            Border.cornerRadius (CornerRadius 8.0)
            Border.clipToBounds true
            ToolTip.tip "Click to see it larger"
            Border.child (
                ViewBuilder.Create<CoverPicture>([
                    Image.init (fun (picture: CoverPicture) -> ImageLoader.SetSource(picture, notePicture click url))
                ]))
        ])

    /// The head of an article (NIP-23): its title in large letters, its summary, then its picture:
    /// as wide as the text when the article is read in full, else as a note's, at most 300 high.
    let private articleHead (click: ContentClicks) (inFull: bool) (article: Article) : Types.IView =
        StackPanel.create [
            StackPanel.spacing 6.0
            StackPanel.children [
                match article.Title with
                | Some title ->
                    TextBlock.create (Attrs.wrappedText @ [
                        TextBlock.text title
                        TextBlock.fontSize 28.0
                        TextBlock.fontWeight FontWeight.Bold
                    ])
                | None -> ()
                match article.Summary with
                | Some summary ->
                    TextBlock.create (Attrs.wrappedText @ [
                        TextBlock.text summary
                        TextBlock.fontSize 17.0
                        lineSpacing noteLineSpacing
                        TextBlock.foreground Colors.normalText
                    ])
                | None -> ()
                match article.Image with
                // Not shown, a picture is a link
                | Some url when click.Pictures.NotePictures = DoNotDisplay -> plainLink url
                | Some url when inFull -> coverImage click url
                | Some url -> singleImage click url
                | None -> ()
            ]
        ]

    /// Draws a note's content: its Markdown blocks, each with its text, images, link cards and
    /// quoted notes. An article's starts with its head (`articleHead`), and leaves out of its
    /// text what the head shows (`Article.body`).
    let private renderContent
        (profileCache: Map<byte[], UserProfile>)
        (eventCache: Map<byte[], FeedEvent>)
        (urlPreviewCache: Map<string, UrlPreview>)
        (quoteView: (FeedEvent -> Types.IView) option)
        (click: ContentClicks)
        (article: Article option)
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
        let blocks =
            match article with
            | Some article -> Article.body article (contentBlocks content)
            | None -> contentBlocks content
        let body =
            match blocks with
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
        match article with
        | Some article -> stack 10.0 [ articleHead click true article; body ]
        | None -> body

    /// An account the cards can act as: what its actions, and what the cards mark, need of it.
    /// App makes one for each account (`withAccounts`).
    type AccountView = {
        Key: AuthorId
        Name: string
        Picture: string option
        // Whether it has its secret key here, which a reply, a repost, a quote and a reaction need
        CanPublish: bool
        // What its mute list hides (NIP-51), and the notes and articles it bookmarked
        Mutes: Mutes
        Bookmarked: Set<BookmarkList.Item>
        // Why its mute list and its bookmarks cannot change now, if they cannot: the notes' menus
        // disable their items with the reason
        MuteBlocked: string option
        BookmarksBlocked: string option
        // The authors it follows, by key bytes: a mark on their pictures says so
        Followed: Set<byte[]>
        // Its color, `Colors.accountColorAt` its place in the sidebar: what is done as it is
        // marked with it
        Color: IBrush
    }

    /// Whom a column's cards act as: the column's account, and the cards of its notes set to
    /// another account ("On behalf of"), by the hex of the note's id. None: there is no account.
    type Actor = {
        Account: AuthorId option
        OnBehalfOf: Map<string, AuthorId>
    }

    module Actor =
        let none = { Account = None; OnBehalfOf = Map.empty }

        let ofAccount (account: AuthorId option) = { Account = account; OnBehalfOf = Map.empty }

    /// The notes of a feed: of the authors an account follows, and its own
    type FeedList = {
        // Whose notes it lists, by key bytes: the follows of whose feed it is, and that author
        Authors: Set<byte[]>
        Events: FeedEvent list
        // Notes that arrived while the feed was scrolled down. Adding them above the notes on
        // screen would make those jump, so they wait until the feed is back at the top.
        HeldEvents: FeedEvent list
        IsAtTop: bool
        // Each increment scrolls the feed to the top
        ScrollToTopRequests: int
    }

    module FeedList =
        let empty (author: AuthorId) =
            { Authors = Set.singleton (AuthorId.toBytes author); Events = []; HeldEvents = []; IsAtTop = true; ScrollToTopRequests = 0 }

    type Model = {
        // The feeds Home's columns show, by the hex of whose feed each is (Home sets them:
        // `withFeeds`). A feed whose column closes drops its notes; the cache keeps them, for the
        // other columns that draw them.
        Lists: Map<string, FeedList>
        // The notes loaded, by their id; and each article by its address too (`addressKey`), in
        // the newest of its versions loaded (`withCached`): what an naddr names
        EventCache: Map<byte[], FeedEvent>
        // Notes asked for because shown notes quote them, by `quoteKey`: a note by its id, an
        // article quoted by its address by its address. Each is asked for once, and is drawn
        // inside the notes that quote it, not in the feed. The number is how deep it is drawn:
        // 1 for a note quoted by a shown note, 2 for a note quoted by a quoted note, up to
        // `maxQuoteDepth`; 0 for the note a shown repost shares, which its card draws as its own.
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
        // What every event's menu opens it with ("Open with"): Settings > Content's, which App sets
        Applications: ExternalApp list
        // The reactions held, by id bytes: the note each is for, to take it out of Interactions
        // when its author deletes it
        ReactionsById: Map<byte[], Reaction>
        // The events their authors asked to delete (NIP-09), by id bytes, with who asked: a
        // reaction among them that arrives later does not count either
        DeletedReactions: Map<byte[], AuthorId>
        // The accounts, in the order the sidebar lists them, which cards act as: App sets them
        // (`withAccounts`)
        Accounts: AccountView list
        // Whom the cards drawn act as. The feed itself acts as no one (`Actor.none`): each column
        // draws its pages with a copy acting as its account (`actingAs`), whose cards' messages
        // name the account they act as.
        Acting: Actor
        // What a click on a link waits for (`quoteKey`), and when it was clicked: it opens as it
        // arrives, unless that took longer than `linkWait`
        LinkOpening: (byte[] * System.DateTime) option
    }

    type Msg =
        | EventReceived of FeedEvent
        | ProfileUpdated of byte[] * UserProfile
        // Notes for a thread: kept and counted, but not shown in the feed
        | ThreadNotesReceived of FeedEvent list
        | RepostReceived of NoteRepost
        | ReactionReceived of Reaction
        | ZapReceived of Zap
        // The authors a feed lists, by whose feed it is: the accounts it follows, from its
        // follow list (App sets them as it starts the feed)
        | FeedAuthors of feedOf: AuthorId * AuthorId list
        // What the message opens goes in a new column right of the column it came from (a
        // middle click, "Open right"), not in place of what that column shows (`Opening`).
        // Home reads it (`ColumnFeedMsg`); the feed does with it what it does with the message.
        | OpenRight of Msg
        // A click on a note's card, or "Open here" and "Open right" in its menu: its thread
        | ViewThread of FeedEvent
        // Also a click on a profile picture
        | ViewAuthor of AuthorId
        | ViewEventInfo of FeedEvent
        // "Info" on an event the app has to find first: a profile, a list, a reaction, a zap...
        | InspectEvent of EventId
        // A list an author published, shown as it reads: their follows, relays or media servers
        | ViewList of FeedEvent
        // "Info" on a list the app has to find first, from an author's Events: shown as it reads
        | ShowList of EventId
        // A click on a picture of a note: its pictures, and the one clicked
        | ViewImage of urls: string list * url: string
        // A click on a video of a note
        | ViewVideo of string
        // A click on a hashtag in a note
        | ViewHashtag of string
        // A list of notes is wanted: an author's, from their page in Settings > Account
        | ViewNotes of NoteSource
        // A click on a relay: its page is wanted
        | ViewRelay of string
        // A click on a mention in a note: its author, and the relays the mention names
        | ViewMention of AuthorId * relays: string list
        | CloseEventInfo
        // The relays the shown note came from, as Ndk knows them
        | EventInfoRelaysSeen of EventId * string list
        // URL preview
        | UrlPreviewReceivedFull of url: string * preview: UrlPreview
        // Scrolling of a feed, by whose feed it is
        | AtTopChanged of feedOf: AuthorId * atTop: bool
        | ShowNewNotes of feedOf: AuthorId
        // Note actions, each with the account it is done as: the card's (`FeedRow.Acting`)
        | ReplyRequested of AuthorId * FeedEvent
        | RepostRequested of AuthorId * FeedEvent
        | QuoteRequested of AuthorId * FeedEvent
        // A link to what a NIP-19 code names (`Markdown.NostrLink`): the pointer came over it, so
        // what it names is asked for; or it was clicked, so it opens
        | LinkHovered of Content.ContentPart
        | LinkOpened of Content.ContentPart
        // What the compose box quotes (`quoteKey`'s parts: notes, articles by their address), for
        // their short cards
        | QuotesWanted of Content.ContentPart list
        // Links the compose box's preview shows as cards (see previewUrlsOf)
        | PreviewsWanted of string list
        // Settings > Content changed
        | PicturesChanged of PictureSettings
        // Settings > Content's applications changed
        | ApplicationsChanged of ExternalApp list
        // The profiles of these authors are wanted, as for a note's author: once each
        | ProfilesWanted of AuthorId list
        // Their author asked to delete these events (NIP-09): the reactions among them stop counting
        | ReactionsDeleted of AuthorId * EventId list
        // The react button: a reaction to a note, "+", "-" or an emoji, or a custom emoji's
        // :shortcode: with its picture (NIP-30). The account's own emoji again takes its reaction
        // back; another replaces it.
        | ReactRequested of AuthorId * FeedEvent * content: string * emojiPicture: string option
        // "Remove" in the react button's picker: the account's reaction is taken back
        | UnreactRequested of AuthorId * FeedEvent
        // "Bookmark" or "Remove bookmark" in a note's menu
        | BookmarkRequested of AuthorId * FeedEvent * bookmarked: bool
        // "Mute author" or "Mute thread" in a note's menu: they are added to the mute list
        | MuteRequested of AuthorId * MuteList.Item
        // "On behalf of" in a note's menu: its card acts as that account in its column, until
        // set back to the column's (None). Home keeps it, by column (`Column.OnBehalfOf`).
        | ActAs of FeedEvent * AuthorId option

    /// The message that opens what `msg` opens where `opening` says: in place of what its column
    /// shows, or right of it (`OpenRight`)
    let placed (opening: Opening) (msg: Msg) =
        match opening with
        | Here -> msg
        | Right -> OpenRight msg

    type ExternalMsg =
        | NoOp
        | RequestProfile of AuthorId
        | RequestEvents of EventId list
        // Articles notes quote by their address (an naddr): their author, "d" tag and the relays
        // the naddr names
        | RequestArticles of (AuthorId * string * string list) list
        | RequestUrlPreview of string
        // A reply is to be written as the account: the compose box opens for it
        | StartReply of AuthorId * FeedEvent
        | RequestRepost of AuthorId * FeedEvent
        // A note is to be quoted in a new note of the account: the compose box opens with it
        | StartQuote of AuthorId * FeedEvent
        // A note was clicked: it is shown alone, with its replies
        | OpenThread of FeedEvent
        // A note or an article a click on a link waited for arrived: App opens its thread over
        // the page shown then (`openInHome`)
        | OpenLinked of FeedEvent
        // "View Author": the author's page is shown in place of the feed. A mention can name
        // relays where to look for them (an nprofile's)
        | OpenAuthor of AuthorId * relays: string list
        // A note's info is shown: the relays it came from are wanted
        | EventInfoShown of FeedEvent
        // The info of an event is wanted, which App finds among those Ndk holds
        | InspectWanted of EventId
        // A list is to be shown as it reads, on a page of its own
        | OpenList of FeedEvent
        // A list is to be shown as it reads, which App finds among the events Ndk holds
        | ListWanted of EventId
        // The note's info was closed: they are not wanted anymore
        | EventInfoClosed
        // A picture of a note is to be shown larger, with the note's other pictures
        | OpenImages of urls: string list * index: int
        // A video of a note is to be played
        | OpenVideo of string
        // The notes tagged with a hashtag are to be listed
        | OpenHashtag of string
        // A list of notes is to be shown: an author's, or a hashtag's
        | OpenNotes of NoteSource
        // A relay's page is to be shown: its information (NIP-11)
        | OpenRelay of string
        // A reaction of the account to a note is to be published, once its earlier ones to it,
        // which it replaces, are deleted
        | React of AuthorId * FeedEvent * content: string * emojiPicture: string option * replacing: Reaction list
        // The account's reactions to a note are to be deleted (NIP-09)
        | Unreact of AuthorId * Reaction list
        // The account bookmarks a note (true) or takes its bookmark away: its bookmarks change
        | BookmarkChanged of AuthorId * BookmarkList.Item * bookmarked: bool
        // The account mutes an author or a thread: its mute list changes
        | MuteWanted of AuthorId * MuteList.Item
        // A card is to act as another account in its column, or as the column's again (None)
        | ActingChanged of FeedEvent * AuthorId option
        | Batch of ExternalMsg list

    let init () = {
        Lists = Map.empty
        EventCache = Map.empty
        QuotedNotes = Map.empty
        ProfileCache = Map.empty
        RequestedProfiles = Set.empty
        UrlPreviewCache = Map.empty
        EventInfo = None
        Interactions = Map.empty
        Pictures = PictureSettings.defaults
        Applications = []
        ReactionsById = Map.empty
        DeletedReactions = Map.empty
        Accounts = []
        Acting = Actor.none
        LinkOpening = None
    }

    /// An account the cards can act as, by its key
    let accountView (account: AuthorId) (model: Model) =
        let key = AuthorId.toBytes account
        model.Accounts |> List.tryFind (fun view -> AuthorId.toBytes view.Key = key)

    /// The color of an account of these (`AccountView.Color`), or one from its key
    let colorIn (accounts: AccountView list) (account: AuthorId) =
        let key = AuthorId.toBytes account
        accounts
        |> List.tryFind (fun view -> AuthorId.toBytes view.Key = key)
        |> Option.map _.Color
        |> Option.defaultWith (fun () -> Colors.accountColor key)

    /// The account the cards drawn act as, unless their menu set another (`Actor.OnBehalfOf`)
    let acting (model: Model) =
        model.Acting.Account |> Option.bind (fun account -> accountView account model)

    /// The account a note's card acts as: the one its menu set ("On behalf of"), else the column's
    let actingFor (note: FeedEvent) (model: Model) =
        match model.Acting.OnBehalfOf |> Map.tryFind (EventId.toHex note.Id) with
        | Some account -> accountView account model |> Option.orElse (acting model)
        | None -> acting model

    /// The feed as a column draws it: its cards act as `actor`
    let actingAs (actor: Actor) (model: Model) =
        if obj.ReferenceEquals(actor, model.Acting) then model else { model with Acting = actor }

    /// What the account the cards act as mutes (NIP-51): nothing without an account
    let mutes (model: Model) =
        acting model |> Option.map _.Mutes |> Option.defaultValue Mutes.none

    /// Whether the account the cards act as has its secret key here
    let canPublish (model: Model) =
        acting model |> Option.exists _.CanPublish

    /// Whether an account has its secret key here
    let canPublishAs (account: AuthorId) (model: Model) =
        accountView account model |> Option.exists _.CanPublish

    /// The feed with what the account the cards act as mutes, but an author: their own list of
    /// notes shows their notes
    let exceptMuted (author: AuthorId) (model: Model) =
        match acting model with
        | Some view ->
            let key = AuthorId.toBytes view.Key
            let view = { view with Mutes = Mutes.except author view.Mutes }
            { model with Accounts = model.Accounts |> List.map (fun other -> if AuthorId.toBytes other.Key = key then view else other) }
        | None -> model

    // Adds a note to a list sorted newest first, replacing an earlier copy of it
    let private insertNote (event: FeedEvent) (events: FeedEvent list) =
        let eventBytes = EventId.toBytes event.Id
        event :: (events |> List.filter (fun e -> EventId.toBytes e.Id <> eventBytes))
        |> List.sortByDescending _.CreatedAt

    let private showHeldNotes (list: FeedList) =
        { list with
            Events = list.HeldEvents @ list.Events |> List.sortByDescending _.CreatedAt
            HeldEvents = [] }

    /// The feed with whose feed's list changed, if it is open
    let private withList (feedOf: AuthorId) (change: FeedList -> FeedList) (model: Model) =
        let key = AuthorId.toHex feedOf
        match model.Lists |> Map.tryFind key with
        | Some list -> { model with Lists = model.Lists |> Map.add key (change list) }
        | None -> model

    /// The feeds the columns show, by whose feed each is: a feed opened starts empty (App fills
    /// it), one closed drops its notes. The same model when nothing changed.
    let withFeeds (feeds: AuthorId list) (model: Model) =
        let keys = feeds |> List.map AuthorId.toHex |> Set.ofList
        let current = model.Lists |> Map.keys |> Set.ofSeq
        if keys = current then model
        else
            let lists =
                feeds
                |> List.distinctBy AuthorId.toHex
                |> List.map (fun feedOf ->
                    let key = AuthorId.toHex feedOf
                    key, model.Lists |> Map.tryFind key |> Option.defaultWith (fun () -> FeedList.empty feedOf))
                |> Map.ofList
            { model with Lists = lists }

    /// The notes a feed lists, newest first, and those held while it is scrolled down
    let feedList (feedOf: AuthorId) (model: Model) = model.Lists |> Map.tryFind (AuthorId.toHex feedOf)

    /// Whether a note is one a feed lists: a note or a repost by an author it lists
    let private listsNote (list: FeedList) (event: FeedEvent) = list.Authors.Contains (AuthorId.toBytes event.Author)

    /// Whether a feed a column shows lists an author's notes
    let listsAuthor (author: AuthorId) (model: Model) =
        model.Lists |> Map.exists (fun _ list -> list.Authors.Contains (AuthorId.toBytes author))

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

    /// The note a repost (kind 6) shares, when `events` hold it. A repost's card draws it as its
    /// own (`noteCard`): its content, its buttons and its menu are the note's.
    let repostedNote (events: Map<byte[], FeedEvent>) (event: FeedEvent) =
        if not (Repost.isKind event.Kind) then None
        else
            match contentParts event.Content with
            | [ Content.EventPart (reposted, _, _) ] -> events |> Map.tryFind (EventId.toBytes reposted)
            | _ -> None

    /// How much deeper than an event the notes it quotes are drawn: one level, except the note a
    /// repost shares, which its card draws as its own, at the repost's depth
    let private quotesBelow (event: FeedEvent) = if Repost.isKind event.Kind then 0 else 1

    /// Whether a quote is asked for, to draw it: a note by its id, an article by its address. An
    /// naddr of another kind (a list, a live event...) names what no card draws: its short card
    /// says what it is.
    let private drawsQuote (part: Content.ContentPart) =
        match part with
        | Content.EventPart _ -> true
        | Content.AddressPart (kind, _, _, _) -> kind = Kind.Article
        | _ -> false

    /// Asks once for what `parts` quote that the cache does not hold, to draw at `depth`: notes
    /// by their id, articles by their address. Recorded in QuotedNotes, which keeps them out of
    /// the feed.
    let private wantQuotes (depth: int) (parts: Content.ContentPart list) (model: Model) =
        let wanted =
            parts
            |> List.filter drawsQuote
            |> List.choose (fun part -> quoteKey part |> Option.map (fun key -> key, part))
            |> List.distinctBy (fst >> System.Convert.ToHexString)
            |> List.filter (fun (key, _) -> not (model.EventCache.ContainsKey key || model.QuotedNotes.ContainsKey key))
        let notes = wanted |> List.choose (function _, Content.EventPart (eventId, _, _) -> Some eventId | _ -> None)
        let articles =
            wanted |> List.choose (function _, Content.AddressPart (_, author, identifier, relays) -> Some (author, identifier, relays) | _ -> None)
        { model with QuotedNotes = wanted |> List.fold (fun quoted (key, _) -> Map.add key depth quoted) model.QuotedNotes },
        [ if not notes.IsEmpty then RequestEvents notes
          if not articles.IsEmpty then RequestArticles articles ]

    /// Asks for what a note shows, each the first time it is seen unless already loaded: the
    /// names of its author and of the people it mentions, previews of its links, and the notes
    /// it quotes, to draw at `quoteDepth`, down to the short cards below maxQuoteDepth. None asks
    /// for no quotes. Notes asked for as quotes are not shown in the feed.
    let private askForWhatItShows (quoteDepth: int option) (event: FeedEvent) (model: Model) =
        let parts = contentParts event.Content
        let model, quoteRequests =
            match quoteDepth with
            | Some depth when depth <= maxQuoteDepth + 1 -> wantQuotes depth parts model
            | _ -> model, []
        let newPreviewUrls =
            previewCardUrls parts
            |> List.filter (fun url -> not (model.UrlPreviewCache.ContainsKey url))
        let model, profileRequests =
            askProfiles
                (event.Author :: (parts |> List.choose (function Content.MentionPart (author, _) -> Some author | _ -> None)))
                { model with
                    UrlPreviewCache = newPreviewUrls |> List.fold (fun cache url -> Map.add url PreviewPending cache) model.UrlPreviewCache }
        model,
        profileRequests
        @ [ for url in newPreviewUrls -> RequestUrlPreview url ]
        @ quoteRequests

    /// The cache with a note, by its id; and an article by its address too (`addressKey`), where
    /// the newest of its versions stays, the one an naddr names: of two in the same second, the
    /// lower id, as NIP-01 says
    let private withCached (note: FeedEvent) (cache: Map<byte[], FeedEvent>) =
        let cache = cache |> Map.add (EventId.toBytes note.Id) note
        match FeedEvent.address note with
        | None -> cache
        | Some address ->
            let key = addressKey address
            let isNewer (newest: FeedEvent) =
                note.CreatedAt > newest.CreatedAt
                || (note.CreatedAt = newest.CreatedAt && EventId.toHex note.Id <= EventId.toHex newest.Id)
            match cache |> Map.tryFind key with
            | Some newest when not (isNewer newest) -> cache
            | _ -> cache |> Map.add key note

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

    // A reply counts for the note it replies to, and a comment on an article for every version of it
    let private countReply (event: FeedEvent) (interactions: Map<byte[], NoteInteractions>) =
        NoteInteractions.addReply event interactions

    /// What a bookmark of it saves (NIP-51): an article in all its versions, by its address, or a
    /// note, by its id
    let bookmarkItem (event: FeedEvent) =
        match event.Article with
        | Some article -> BookmarkList.article event.Author article.Identifier
        | None -> BookmarkList.note event.Id

    // How long a click on a link waits for what it names
    let private linkWait = System.TimeSpan.FromSeconds 20.0

    /// What opens now that a note is cached, when a click on a link waits for it (`LinkOpening`):
    /// its thread, in the newest version the cache holds
    let private openedOnArrival (note: FeedEvent) (model: Model) =
        let keys = EventId.toBytes note.Id :: (FeedEvent.address note |> Option.map addressKey |> Option.toList)
        match model.LinkOpening with
        | Some (key, clickedAt) when keys |> List.exists ((=) key) ->
            let opened = model.EventCache |> Map.tryFind key |> Option.defaultValue note
            { model with LinkOpening = None },
            (if System.DateTime.UtcNow - clickedAt <= linkWait then [ OpenLinked opened ] else [])
        | _ -> model, []

    /// The note a repost holds in its content (NIP-18), cached as if a relay had sent it, when the
    /// cache lacks it: the repost's card then needs no relay. A kind 6 holds its note as a rule,
    /// and some notes are on no relay the app asks: a post a bridge brought from the fediverse is
    /// on the bridge's relays. `quoteDepth` is where the repost's quotes are drawn, so its note.
    let private withHeldNote (quoteDepth: int option) (repost: FeedEvent) (model: Model) =
        if not (Repost.isKind repost.Kind) || (repostedNote model.EventCache repost).IsSome then model, []
        else
            match NostrService.heldByRepost repost with
            | None -> model, []
            | Some note ->
                let key = EventId.toBytes note.Id
                let cached = toCache note model
                // Recorded as a quote, as asking for it would have: it stays out of the feed
                let quoted =
                    match quoteDepth with
                    | Some depth when depth <= maxQuoteDepth + 1 && not (model.QuotedNotes.ContainsKey key) ->
                        model.QuotedNotes |> Map.add key depth
                    | _ -> model.QuotedNotes
                let model, requests =
                    askForWhatItShows (quoteDepth |> Option.map (fun depth -> depth + quotesBelow note)) cached
                        { model with
                            EventCache = model.EventCache |> withCached cached
                            QuotedNotes = quoted
                            Interactions = countReply note model.Interactions }
                let model, opened = openedOnArrival cached model
                model, requests @ opened

    let rec update (msg: Msg) (model: Model) : Model * ExternalMsg =
        match msg with
        | OpenRight msg -> update msg model
        | EventReceived event ->
            let eventBytes = EventId.toBytes event.Id
            let eventWithAuthor = toCache event model

            // Replies and quoted notes are not shown, only cached for the notes that quote them.
            // Each feed lists the notes of its authors (whom its account follows, and itself): a
            // note already shown is updated in place, others are held while the feed is scrolled
            // down, and shown once it is back at the top. Without a feed that lists it, a note is
            // only cached.
            // Quoted by its id, or an article by its address
            let quotedAt =
                model.QuotedNotes
                |> Map.tryFind eventBytes
                |> Option.orElse (FeedEvent.address event |> Option.bind (fun address -> model.QuotedNotes |> Map.tryFind (addressKey address)))
            let isNote = event.ReplyTo.IsNone && event.ReplyToAddress.IsNone && quotedAt.IsNone
            let lists =
                model.Lists
                |> Map.map (fun _ list ->
                    let isShown = list.Events |> List.exists (fun e -> EventId.toBytes e.Id = eventBytes)
                    let isFeedNote = isNote && listsNote list event
                    if isShown || (isFeedNote && list.IsAtTop) then { list with Events = insertNote eventWithAuthor list.Events }
                    elif isFeedNote then { list with HeldEvents = insertNote eventWithAuthor list.HeldEvents }
                    else list)
            let isFeedNote = isNote && model.Lists |> Map.exists (fun _ list -> listsNote list event)

            // The notes a feed note quotes are asked for the first time it is seen, and so are
            // the notes a quoted note quotes, to be drawn one level deeper (a repost's note, at
            // the repost's level)
            let quoteDepth =
                (if isFeedNote then Some 0 else quotedAt)
                |> Option.map (fun depth -> depth + quotesBelow event)
            // A repost's note, when it holds it: cached first, so it is not asked for
            let model, held = withHeldNote quoteDepth eventWithAuthor model
            let model, requests =
                askForWhatItShows quoteDepth eventWithAuthor
                    { model with
                        Lists = lists
                        EventCache = model.EventCache |> withCached eventWithAuthor
                        Interactions = countReply event model.Interactions }
            let model, opened = openedOnArrival eventWithAuthor model
            model, batch (held @ requests @ opened)

        | ThreadNotesReceived notes ->
            notes
            |> List.fold (fun (model, requests) note ->
                let cached = toCache note model
                let model, held = withHeldNote (Some (quotesBelow note)) cached model
                let model, more =
                    askForWhatItShows (Some (quotesBelow note)) cached
                        { model with
                            EventCache = model.EventCache |> withCached cached
                            Interactions = countReply note model.Interactions }
                let model, opened = openedOnArrival cached model
                model, requests @ held @ more @ opened) (model, [])
            |> fun (model, requests) -> model, batch requests

        | RepostReceived repost ->
            let model, requests = askProfiles [ repost.Author ] model
            { model with Interactions = model.Interactions |> NoteInteractions.addRepost repost }, batch requests

        | ReactionReceived reaction ->
            match model.DeletedReactions |> Map.tryFind (EventId.toBytes reaction.Id) with
            // Its deletion came first: relays send events in any order
            | Some deletedBy when AuthorId.equals deletedBy reaction.Author -> model, NoOp
            | _ ->
                let model, requests = askProfiles [ reaction.Author ] model
                { model with
                    Interactions = model.Interactions |> NoteInteractions.addReaction reaction
                    ReactionsById = model.ReactionsById |> Map.add (EventId.toBytes reaction.Id) reaction },
                batch requests

        // Only an event's author can delete it
        | ReactionsDeleted (author, eventIds) ->
            let deleted =
                eventIds
                |> List.fold (fun (model: Model) eventId ->
                    let key = EventId.toBytes eventId
                    let model = { model with DeletedReactions = model.DeletedReactions |> Map.add key author }
                    match model.ReactionsById |> Map.tryFind key with
                    | Some reaction when AuthorId.equals reaction.Author author ->
                        { model with
                            Interactions = model.Interactions |> NoteInteractions.removeReaction reaction
                            ReactionsById = model.ReactionsById |> Map.remove key }
                    | _ -> model) model
            deleted, NoOp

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
                Lists = model.Lists |> Map.map (fun _ list -> { list with Events = withAuthorName list.Events; HeldEvents = withAuthorName list.HeldEvents }) }, NoOp

        // Its notes of authors it no longer lists go; those of the authors it lists now come as
        // App sends them
        | FeedAuthors (feedOf, authors) ->
            let listed = (feedOf :: authors) |> List.map AuthorId.toBytes |> Set.ofList
            let keep (events: FeedEvent list) = events |> List.filter (fun event -> listed.Contains (AuthorId.toBytes event.Author))
            withList feedOf (fun list -> { list with Authors = listed; Events = keep list.Events; HeldEvents = keep list.HeldEvents }) model, NoOp

        // A note's info stays: it is a column of its own, beside the thread
        | ViewThread event ->
            model, OpenThread event

        | ViewAuthor author ->
            model, OpenAuthor (author, [])

        // Asked for as the pointer comes over the link, with the profile of whom it names: a
        // click then opens it at once, and its tip says what it is
        | LinkHovered target ->
            let authors =
                match target with
                | Content.MentionPart (author, _) | Content.EventPart (_, _, Some author) | Content.AddressPart (_, author, _, _) -> [ author ]
                | _ -> []
            let model, quoteRequests = wantQuotes (maxQuoteDepth + 1) [ target ] model
            let model, profileRequests = askProfiles authors model
            model, batch (profileRequests @ quoteRequests)

        // A profile opens its page, as a mention does, and so does an event no card draws (a
        // relay list, a live event...) open its author's. A note or an article opens its thread,
        // at once when loaded, else as it arrives.
        | LinkOpened target ->
            match target with
            | Content.MentionPart (author, relays) -> model, OpenAuthor (author, relays)
            | Content.AddressPart (kind, author, _, relays) when kind <> Kind.Article -> model, OpenAuthor (author, relays)
            | _ ->
                match quoteKey target with
                | None -> model, NoOp
                | Some key ->
                    match model.EventCache |> Map.tryFind key with
                    | Some note -> { model with LinkOpening = None }, OpenThread note
                    | None ->
                        let model, requests = wantQuotes (maxQuoteDepth + 1) [ target ] model
                        { model with LinkOpening = Some (key, System.DateTime.UtcNow) }, batch requests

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

        | ViewNotes source ->
            model, OpenNotes source

        | ViewList event ->
            model, OpenList event

        | ShowList eventId ->
            model, ListWanted eventId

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

        | AtTopChanged (feedOf, true) ->
            withList feedOf (fun list -> showHeldNotes { list with IsAtTop = true }) model, NoOp

        | AtTopChanged (feedOf, false) ->
            withList feedOf (fun list -> { list with IsAtTop = false }) model, NoOp

        | ShowNewNotes feedOf ->
            // Shown at once; the scroll to the top that comes with them keeps them in view
            withList feedOf (fun list -> showHeldNotes { list with IsAtTop = true; ScrollToTopRequests = list.ScrollToTopRequests + 1 }) model, NoOp

        // Replies, reposts and quotes are signed with the account's secret key: their buttons
        // are disabled without it
        | ReplyRequested (account, event) ->
            if canPublishAs account model then model, StartReply (account, event) else model, NoOp

        // Asked for once, as quoted notes, which keeps them out of the feed. Drawn as short cards,
        // so the notes they quote are not asked for.
        | QuotesWanted parts ->
            let model, requests = wantQuotes (maxQuoteDepth + 1) parts model
            model, batch requests

        // Asked for once, as for a note that arrives
        | PreviewsWanted urls ->
            let wanted = urls |> List.distinct |> List.filter (fun url -> not (model.UrlPreviewCache.ContainsKey url))
            if wanted.IsEmpty then model, NoOp
            else
                { model with UrlPreviewCache = wanted |> List.fold (fun cache url -> Map.add url PreviewPending cache) model.UrlPreviewCache },
                Batch [ for url in wanted -> RequestUrlPreview url ]

        | PicturesChanged pictures ->
            { model with Pictures = pictures }, NoOp

        | ApplicationsChanged apps ->
            { model with Applications = apps }, NoOp

        | ProfilesWanted authors ->
            let model, requests = askProfiles authors model
            model, batch requests

        | QuoteRequested (account, event) ->
            if canPublishAs account model then model, StartQuote (account, event) else model, NoOp

        | RepostRequested (account, event) ->
            if canPublishAs account model then model, RequestRepost (account, event) else model, NoOp

        | ReactRequested (account, note, content, picture) ->
            if canPublishAs account model then
                let yours = NoteInteractions.ofEvent note model.Interactions |> NoteInteractions.reactionsBy account
                match yours with
                | newest :: _ when NoteInteractions.emoji newest = NoteInteractions.emojiOf content && newest.EmojiPicture = picture ->
                    model, Unreact (account, yours)
                | _ -> model, React (account, note, content, picture, yours)
            else model, NoOp

        | UnreactRequested (account, note) ->
            if canPublishAs account model then
                match NoteInteractions.ofEvent note model.Interactions |> NoteInteractions.reactionsBy account with
                | [] -> model, NoOp
                | yours -> model, Unreact (account, yours)
            else model, NoOp

        | BookmarkRequested (account, note, bookmarked) ->
            match accountView account model with
            | Some view when view.BookmarksBlocked.IsNone -> model, BookmarkChanged (account, bookmarkItem note, bookmarked)
            | _ -> model, NoOp

        | MuteRequested (account, item) ->
            match accountView account model with
            | Some view when view.MuteBlocked.IsNone -> model, MuteWanted (account, item)
            | _ -> model, NoOp

        | ActAs (note, account) ->
            model, ActingChanged (note, account)

    /// The feed with the accounts its cards can act as, in the sidebar's order: App sets them
    /// after every update. The same model when nothing changed.
    let withAccounts (accounts: AccountView list) (model: Model) =
        let same (a: AccountView) (b: AccountView) =
            obj.ReferenceEquals(a, b)
            || (AuthorId.toBytes a.Key = AuthorId.toBytes b.Key
                && a.Name = b.Name && a.Picture = b.Picture && a.CanPublish = b.CanPublish
                && obj.ReferenceEquals(a.Mutes, b.Mutes) && obj.ReferenceEquals(a.Bookmarked, b.Bookmarked)
                && a.MuteBlocked = b.MuteBlocked && a.BookmarksBlocked = b.BookmarksBlocked
                && obj.ReferenceEquals(a.Followed, b.Followed) && obj.ReferenceEquals(a.Color, b.Color))
        if accounts.Length = model.Accounts.Length && List.forall2 same accounts model.Accounts then model
        else { model with Accounts = accounts }

    /// Whether an account's mute list hides an event: a repost too when it hides the note
    /// reposted. The account's own events are never hidden.
    let isMutedFor (view: AccountView option) (model: Model) (event: FeedEvent) =
        match view with
        | Some view when view.Mutes <> Mutes.none ->
            let own (author: AuthorId) = AuthorId.equals view.Key author
            not (own event.Author)
            && (Mutes.hides view.Mutes event
                || repostedNote model.EventCache event
                   |> Option.exists (fun note -> not (own note.Author) && Mutes.hides view.Mutes note))
        | _ -> false

    /// Whether the mute list of the account the cards act as hides an event (`isMutedFor`)
    let isMuted (model: Model) (event: FeedEvent) = isMutedFor (acting model) model event

    /// Whether it can be replied to and reacted to: a text note, a comment or an article. A reply
    /// to a note is a note (NIP-10), to the others a comment (NIP-22).
    let acceptsActions (event: FeedEvent) =
        event.Kind = Kind.Text || event.Kind = Kind.Comment || event.Kind = Kind.Article

    /// Whether it can be reposted and quoted too: a text note. Another kind's repost is another
    /// kind of event (NIP-18's generic repost), which the app does not publish yet.
    let acceptsReposts (event: FeedEvent) = event.Kind = Kind.Text

    /// Whether it can be bookmarked (NIP-51): a text note, or an article
    let acceptsBookmark (event: FeedEvent) = event.Kind = Kind.Text || event.Kind = Kind.Article

    /// What replying to it is called: an article is commented on
    let replyName (event: FeedEvent) = if event.Kind = Kind.Article then "Comment" else "Reply"

    /// How a new note quotes a note in its text (NIP-21): an nevent with its author, its kind
    /// and two of the relays it came from, which publishing turns into "q" and "p" tags (NIP-18)
    let quoteReference (model: Model) (note: FeedEvent) =
        // The cached copy has every relay it came from
        let note = model.EventCache |> Map.tryFind (EventId.toBytes note.Id) |> Option.defaultValue note
        "nostr:" + Shareable.encodeNevent (note.Id, List.truncate 2 note.Relays, Some note.Author, Some note.Kind)

    /// One of the accounts a card can act as, as its menu lists it ("On behalf of")
    type AccountChoice = {
        Key: AuthorId
        Name: string
        Picture: string option
        CanPublish: bool
        Color: IBrush
    }

    let private sameChoice (a: AccountChoice) (b: AccountChoice) =
        AuthorId.toBytes a.Key = AuthorId.toBytes b.Key && a.Name = b.Name && a.Picture = b.Picture && a.CanPublish = b.CanPublish
        && obj.ReferenceEquals(a.Color, b.Color)

    let private sameKey (a: AuthorId option) (b: AuthorId option) =
        Option.map AuthorId.toBytes a = Option.map AuthorId.toBytes b

    /// A menu item checked or not, as a radio button: the account a card acts as
    let private menuChecked (isChecked: bool) : Types.IAttr<MenuItem> list = [
        Builder.AttrBuilder<MenuItem>.CreateProperty<MenuItemToggleType>(MenuItem.ToggleTypeProperty, MenuItemToggleType.Radio, ValueNone)
        Builder.AttrBuilder<MenuItem>.CreateProperty<bool>(MenuItem.IsCheckedProperty, isChecked, ValueNone)
    ]

    /// "On behalf of": the accounts the card can act as, the column's first. One chosen makes the
    /// card act as it in its column, until the column's is chosen again. Hidden with one account,
    /// and always there: FuncUI matches the menu's items by position.
    let private onBehalfOfItem (accounts: AccountChoice list) (column: AuthorId option) (acting: AuthorId option) (event: FeedEvent) dispatch =
        let isColumns (account: AccountChoice) = sameKey (Some account.Key) column
        let ordered = (accounts |> List.filter isColumns) @ (accounts |> List.filter (isColumns >> not))
        MenuItem.create [
            MenuItem.header "On behalf of"
            MenuItem.isVisible (accounts.Length > 1)
            MenuItem.viewItems [
                for account in ordered do
                    let name = if isColumns account then $"{account.Name} (this column's)" else account.Name
                    let actsAs = if isColumns account then None else Some account.Key
                    // It changes with the note, and with what the account is
                    let changesWith = $"{EventId.toHex event.Id}:{AuthorId.toHex account.Key}:{isColumns account}"
                    yield MenuItem.create [
                        MenuItem.header (if account.CanPublish then name else $"{name} · read only")
                        yield! menuChecked (sameKey (Some account.Key) acting)
                        MenuItem.onClick ((fun _ -> dispatch (ActAs (event, actsAs))), SubPatchOptions.OnChangeOf changesWith)
                    ]
            ]
        ]

    // Context menu for each event. "Open here" and "Open right" open its thread (`Opening`), as
    // a left and a middle click on its card do; "View Author" and "Info" open in place, as a
    // click. "On behalf of" sets the account the card acts as. "Open with" opens it in Settings >
    // Content's applications, by the code they know it by (`NostrService.codeOf`). `acting`: the
    // account its actions are done as; `bookmarked`: it bookmarked it; `muteBlocked` and
    // `bookmarksBlocked`: why its lists cannot change now, if they cannot; `own`: it is the
    // account's; `canPublish`: the account has its secret key here, which a reply, a repost and
    // a quote need. The items are always there, enabled or not: FuncUI matches them by position.
    // Disabled, an item says why, as the note's buttons do.
    let private eventContextMenu (apps: ExternalApp list) (accounts: AccountChoice list) (column: AuthorId option) (acting: AuthorId option) (bookmarked: bool) (muteBlocked: string option) (bookmarksBlocked: string option) (own: bool) (canPublish: bool) (event: FeedEvent) dispatch =
        // An action needs an account: without one, the items are disabled
        let actionItem (header: string) (tip: string) (blocked: string option) (visible: bool) (msg: AuthorId -> Msg) (changesWith: obj) =
            MenuItem.create [
                MenuItem.header header
                MenuItem.isVisible visible
                yield! Common.blockedBy (if acting.IsNone then Some "Add an account to do this." else blocked) tip
                MenuItem.onClick ((fun _ -> acting |> Option.iter (msg >> dispatch)), SubPatchOptions.OnChangeOf changesWith)
            ]
        let startsThread = event.Kind = Kind.Text || event.Kind = Kind.Comment
        // The handlers act on the note, as the account
        let id = box $"{EventId.toHex event.Id}:{acting |> Option.map AuthorId.toHex}"
        let replying = (replyName event).ToLowerInvariant()
        ContextMenu.create [
            ContextMenu.viewItems [
                yield! Common.openingItems (EventId.toHex event.Id) (fun opening -> dispatch (placed opening (ViewThread event)))
                onBehalfOfItem accounts column acting event dispatch
                Separator.create []
                if acceptsActions event then
                    actionItem (replyName event) $"Write a {replying} to it." (Common.needsSecretKey canPublish replying) true
                        (fun account -> ReplyRequested (account, event)) id
                    actionItem "Repost" "Share it with the accounts that follow you." (Common.needsSecretKey canPublish "repost") (acceptsReposts event)
                        (fun account -> RepostRequested (account, event)) id
                    actionItem "Quote" "Write a note that quotes it." (Common.needsSecretKey canPublish "quote") (acceptsReposts event)
                        (fun account -> QuoteRequested (account, event)) id
                MenuItem.create [
                    MenuItem.header "View Author"
                    MenuItem.onClick (fun _ -> dispatch (ViewAuthor event.Author))
                ]
                MenuItem.create [
                    MenuItem.header "Info"
                    MenuItem.onClick (fun _ -> dispatch (ViewEventInfo event))
                ]
                // Bookmarks (NIP-51) hold notes, by their "e" tags, and articles, by their "a" tags
                actionItem
                    (if bookmarked then "Remove bookmark" else "Bookmark")
                    (if bookmarked then "Take it out of your bookmarks." else "Save it in your bookmarks, privately: only you can read what they hold.") bookmarksBlocked
                    (acceptsBookmark event) (fun account -> BookmarkRequested (account, event, not bookmarked)) (box $"{id}:{bookmarked}")
                actionItem "Mute author" "Add them to your mute list, privately: their notes no longer show." muteBlocked (not own)
                    (fun account -> MuteRequested (account, MuteList.author event.Author)) (box $"{id}:{own}")
                actionItem "Mute thread" "Add the thread to your mute list, privately: its notes no longer show." muteBlocked startsThread
                    (fun account -> MuteRequested (account, MuteList.thread (event.Root |> Option.defaultValue event.Id))) (box $"{id}:{own}")
                openWithItem apps (NostrService.codeOf event)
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
        // What its menu opens it with ("Open with")
        Applications: ExternalApp list
        // The account the card acts as: its column's, or the one its menu set ("On behalf of").
        // Every action of the card is done as it, and what the card marks is its.
        Acting: AuthorId option
        // The account of the card's column, and whether the card acts as another
        ColumnAccount: AuthorId option
        OnBehalfOf: bool
        // The accounts the card can act as, which its menu lists
        Accounts: AccountChoice list
        // The newest reaction of the account to each note the row draws (its note, or the note
        // it reposts, and those it quotes), by the note's id in hex: its react button shows it
        // (`yourReactionTo`)
        YourReactions: Map<string, Reaction>
        // What was done with each of them, by the same key, which their buttons count (`countsFor`)
        Counts: Map<string, NoteCounts>
        // Whether the account has its secret key here, which a reply, a repost, a quote and a
        // reaction need: without it, their buttons and menu items are disabled with the reason
        CanPublish: bool
        // The notes and articles the row draws (it and those it quotes) that the account
        // bookmarked, which their menus and bookmark buttons say
        Bookmarked: Set<BookmarkList.Item>
        // Why the account's mute list and bookmarks cannot change now, if they cannot: the menu says it
        MuteBlocked: string option
        BookmarksBlocked: string option
        // The authors of the notes the row draws (it and those it quotes) that the account
        // follows, by the hex of their keys: their pictures have a mark
        Followed: Set<string>
    }

    /// What a card counts of a note, beside its buttons, as its thread does
    and NoteCounts = {
        // Its replies and comments, at every depth, those muted left out (`replyTree`)
        Replies: int
        Reposts: int
        Reactions: int
        // The sats of its zaps
        Sats: int64
    }

    let private noCounts = { Replies = 0; Reposts = 0; Reactions = 0; Sats = 0L }

    /// The account's reaction to a note the row draws, which its react button shows
    let yourReactionTo (row: FeedRow) (note: FeedEvent) =
        row.YourReactions |> Map.tryFind (EventId.toHex note.Id)

    /// What was done with a note the row draws, which its buttons count
    let countsFor (row: FeedRow) (note: FeedEvent) =
        row.Counts |> Map.tryFind (EventId.toHex note.Id) |> Option.defaultValue noCounts

    /// A profile with the picture it is shown with: none when profile pictures are not shown, and
    /// not the copy Ndk saved on disk when they are not cached (the picture loads from its URL)
    let withPictureShown (choice: PictureChoice) (profile: UserProfile) =
        match choice with
        | DisplayAndCache -> profile
        | Display when profile.PictureData.IsNone -> profile
        | Display -> { profile with PictureData = None }
        | DoNotDisplay -> { profile with Picture = None; PictureData = None }

    /// Whether an account follows an author, whose pictures then have the badge
    /// (`Common.followBadge`). Never the account itself, even when it follows itself.
    let private followedBy (view: AccountView option) (author: AuthorId) =
        match view with
        | Some view ->
            let key = AuthorId.toBytes author
            view.Followed.Contains key && AuthorId.toBytes view.Key <> key
        | None -> false

    /// Whether the account the cards act as follows an author (`followedBy`)
    let follows (model: Model) (author: AuthorId) = followedBy (acting model) author

    /// Whether the author is the account the row acts as
    let isActing (row: FeedRow) (author: AuthorId) = row.Acting |> Option.exists (AuthorId.equals author)

    /// The accounts a card can act as, as its menu lists them
    let private choices (model: Model) =
        model.Accounts |> List.map (fun view -> ({ Key = view.Key; Name = view.Name; Picture = view.Picture; CanPublish = view.CanPublish; Color = view.Color } : AccountChoice))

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

    /// The replies under a note, depth first, each reply's own replies under it, oldest first,
    /// with their depth. Event ids are hashes of their content, so replies cannot form a cycle;
    /// the depth is bounded all the same. An article's replies are the comments on any of its
    /// versions. A muted reply is left out, and the replies under it with it.
    let rec replyTree (model: Model) (depth: int) (note: FeedEvent) : (int * FeedEvent) list =
        if depth > 64 then []
        else
            (NoteInteractions.ofEvent note model.Interactions).Replies
            |> Set.toList
            |> List.choose (fun key -> model.EventCache |> Map.tryFind key)
            |> List.filter (isMuted model >> not)
            |> List.sortBy _.CreatedAt
            |> List.collect (fun reply -> (depth, reply) :: replyTree model (depth + 1) reply)

    /// What was done with a note that the feed knows of: its thread counts the same
    let countsOf (model: Model) (note: FeedEvent) =
        let interactions = NoteInteractions.ofEvent note model.Interactions
        { Replies = (replyTree model 0 note).Length
          Reposts = interactions.Reposts.Count
          Reactions = interactions.Reactions.Count
          Sats = NoteInteractions.totalSats interactions }

    let feedRow (store: DomainStore) (model: Model) (event: FeedEvent) =
        let entries (cache: Map<'key, 'value>) (keys: 'key list) =
            keys
            |> List.choose (fun key -> cache |> Map.tryFind key |> Option.map (fun value -> key, value))
            |> Map.ofList
        let profileOf = profileOf store model

        let quotesOf (note: FeedEvent) =
            contentParts note.Content
            |> List.choose (quoteKey >> Option.bind (fun key -> model.EventCache |> Map.tryFind key))
        // The note a repost shares, which its card draws as its own, at the repost's level
        // (`quotesBelow`)
        let reposted = repostedNote model.EventCache event
        // The notes the card's note quotes are drawn inside it, and so are the notes they quote,
        // down to maxQuoteDepth, so the row also carries what they show (and a repost's note).
        // Counted from the repost's level, a repost's quotes stopped a level short: their cards
        // were drawn without what the row carries for them, such as their counts.
        let quotedNotes =
            let rec down depth notes =
                if depth > maxQuoteDepth || List.isEmpty notes then []
                else notes @ down (depth + 1) (List.collect quotesOf notes)
            Option.toList reposted @ down 1 (quotesOf (reposted |> Option.defaultValue event))
        let parts = contentParts event.Content @ (quotedNotes |> List.collect (fun quoted -> contentParts quoted.Content))
        // What the links of the note and of its quotes name, for their tips: the notes loaded, and
        // whom they name
        let linked = contentLinks event.Content @ (quotedNotes |> List.collect (fun quoted -> contentLinks quoted.Content))
        let linkedAuthors =
            (linked
             |> List.choose (function
                 | Content.MentionPart (author, _) | Content.EventPart (_, _, Some author) | Content.AddressPart (_, author, _, _) -> Some author
                 | _ -> None))
            @ (linked |> List.choose (quoteKey >> Option.bind (fun key -> model.EventCache |> Map.tryFind key)) |> List.map _.Author)
        let mentioned =
            (parts |> List.choose (function Content.MentionPart (author, _) -> Some author | _ -> None)) @ linkedAuthors
            |> List.map NostrService.authorIdToBytes
            |> entries model.ProfileCache
            |> Map.map (fun _ profile -> withPictureShown model.Pictures.ProfilePictures profile)
        // The notes the row draws, whose buttons act on them and count what was done with
        // them: its note, or the note a repost shares, and the notes it quotes
        let drawn =
            (reposted |> Option.defaultValue event) :: quotedNotes
            |> List.distinctBy (fun note -> EventId.toHex note.Id)
        // Whom the card acts as: set for the note it shows (a repost's note), else its column's
        let acting = actingFor (reposted |> Option.defaultValue event) model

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
            parts @ linked
            |> List.choose quoteKey
            |> entries model.EventCache
          Previews =
            parts
            |> List.choose (function Content.UrlPart url -> Some url | _ -> None)
            |> entries model.UrlPreviewCache
          Pictures = model.Pictures
          Applications = model.Applications
          YourReactions =
            match acting with
            | Some view ->
                drawn
                |> List.choose (fun note ->
                    NoteInteractions.ofEvent note model.Interactions
                    |> NoteInteractions.reactionBy view.Key
                    |> Option.map (fun reaction -> EventId.toHex note.Id, reaction))
                |> Map.ofList
            | None -> Map.empty
          Counts = drawn |> List.map (fun note -> EventId.toHex note.Id, countsOf model note) |> Map.ofList
          Acting = acting |> Option.map _.Key
          ColumnAccount = model.Acting.Account
          OnBehalfOf = not (sameKey (acting |> Option.map _.Key) model.Acting.Account)
          Accounts = choices model
          CanPublish = acting |> Option.exists _.CanPublish
          Bookmarked =
            match acting with
            | Some view when not view.Bookmarked.IsEmpty ->
                event :: quotedNotes
                |> List.map bookmarkItem
                |> List.filter view.Bookmarked.Contains
                |> Set.ofList
            | _ -> Set.empty
          MuteBlocked = acting |> Option.bind _.MuteBlocked
          BookmarksBlocked = acting |> Option.bind _.BookmarksBlocked
          Followed =
            match acting with
            | Some view when not view.Followed.IsEmpty ->
                event :: quotedNotes
                // Not the account's own notes, even when it follows itself
                |> List.filter (fun note -> followedBy acting note.Author)
                |> List.map (fun note -> AuthorId.toHex note.Author)
                |> Set.ofList
            | _ -> Set.empty }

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
        && a.Applications = b.Applications
        && a.YourReactions = b.YourReactions
        && a.Counts = b.Counts
        && sameKey a.Acting b.Acting
        && sameKey a.ColumnAccount b.ColumnAccount
        && a.OnBehalfOf = b.OnBehalfOf
        && a.Accounts.Length = b.Accounts.Length
        && List.forall2 sameChoice a.Accounts b.Accounts
        && a.CanPublish = b.CanPublish
        && a.Bookmarked = b.Bookmarked
        && a.MuteBlocked = b.MuteBlocked
        && a.BookmarksBlocked = b.BookmarksBlocked
        && a.Followed = b.Followed

    // Icons of a note, drawn with round strokes in a box of 16 by 16
    // A speech bubble
    let replyIcon = lazy (Geometry.Parse "M 4,2.5 H 12 A 2,2 0 0 1 14,4.5 V 9 A 2,2 0 0 1 12,11 H 7.5 L 4.5,13.5 V 11 H 4 A 2,2 0 0 1 2,9 V 4.5 A 2,2 0 0 1 4,2.5 Z")
    // Two arrows going round each other
    let repostIcon = lazy (Geometry.Parse "M 2.5,7.5 V 6 A 2,2 0 0 1 4.5,4 H 13 M 10.5,1.5 L 13,4 L 10.5,6.5 M 13.5,8.5 V 10 A 2,2 0 0 1 11.5,12 H 3 M 5.5,9.5 L 3,12 L 5.5,14.5")
    // Two opening quotation marks, drawn filled: a dot and a tail each
    let quoteIcon = lazy (Geometry.Parse "M 6.5,3 Q 2.5,4.5 2.5,9.5 M 4.5,8.5 A 2,2 0 1 1 4.5,12.5 A 2,2 0 1 1 4.5,8.5 M 13.5,3 Q 9.5,4.5 9.5,9.5 M 11.5,8.5 A 2,2 0 1 1 11.5,12.5 A 2,2 0 1 1 11.5,8.5")

    /// The green reposts are marked in, as most clients mark them: "reposted" in a card's header,
    /// and a repost's notification
    let repostColor = SolidColorBrush(Color.FromRgb(87uy, 187uy, 138uy)) :> IBrush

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

    // A smiling face
    let private reactIcon = lazy (Geometry.Parse "M 8,1.5 A 6.5,6.5 0 1 1 8,14.5 A 6.5,6.5 0 1 1 8,1.5 Z M 5,9.5 Q 8,12.5 11,9.5 M 5.75,6 V 6.5 M 10.25,6 V 6.5")

    /// The emoji the react button's picker offers after 👍 ("+") and 👎 ("-")
    let reactionEmoji = [ "👍"; "👎"; "❤️"; "😂"; "🔥"; "🤙"; "🙏"; "😮"; "😢"; "🎉"; "👀"; "⚡" ]

    /// What the picker's box takes: one emoji (a cluster of code points drawn as one, such as a
    /// flag or a family), "+" or "-". Not a letter, a digit, a space or a punctuation mark.
    let typedReaction (text: string) =
        let text = text.Trim()
        if text = "+" || text = "-" then Some text
        elif text = "" || System.Globalization.StringInfo(text).LengthInTextElements <> 1 then None
        elif text.Length = 1 && (System.Char.IsLetterOrDigit text[0] || System.Char.IsPunctuation text[0] || System.Char.IsWhiteSpace text[0]) then None
        else Some text

    let private emojiText (size: float) (emoji: string) =
        TextBlock.create [
            TextBlock.fontFamily Common.emojiFont
            TextBlock.fontSize size
            TextBlock.horizontalAlignment HorizontalAlignment.Center
            TextBlock.verticalAlignment VerticalAlignment.Center
            TextBlock.text (Common.emojiShown emoji)
        ]

    /// The react button of a note: a face, or the account's emoji once it reacted. A click opens
    /// a picker under it: 👍, 👎, common emoji, a box for any emoji and, once it reacted, Remove.
    /// The account's emoji again takes its reaction back. Disabled without the secret key. A
    /// custom emoji (NIP-30) of the account's, made in another client, is drawn as note pictures
    /// are (`pictures`).
    let reactButton (acting: AuthorId option) (note: FeedEvent) (yours: Reaction option) (canReact: bool) (pictures: PictureChoice) dispatch : Types.IView =
        let yourEmoji = yours |> Option.map NoteInteractions.emoji
        let yourPicture = yours |> Option.bind _.EmojiPicture
        // A component keeps what it was created with: another reaction makes another one
        // Another account makes another one too: it reacts as the account it was made with
        Component.create ($"react:{EventId.toHex note.Id}:{acting |> Option.map AuthorId.toHex}:{yourEmoji}:{yourPicture}:{pictures}:{canReact}", fun context ->
            let isOpen = context.useState false
            let typed = context.useState ""
            let react (content: string) =
                isOpen.Set false
                acting |> Option.iter (fun account -> dispatch (ReactRequested (account, note, content, None)))
            let picked = typedReaction typed.Current
            let blocked = Common.needsSecretKey canReact "react"
            Panel.create [
                Panel.children [
                    Button.create [
                        Button.padding (Thickness(8.0, 4.0))
                        yield! Common.iconButton blocked
                        Button.content (
                            match yourEmoji with
                            | Some emoji -> Common.reactionGlyph pictures 14.0 emoji yourPicture
                            | None -> icon reactIcon Colors.muted 16.0 false :> Types.IView)
                        yield! Common.blockedBy blocked (
                            match yourEmoji with
                            | Some emoji -> $"Your reaction: {emoji}. Change it or take it back."
                            | None -> "React")
                        Button.onClick (fun _ -> isOpen.Set true)
                    ]
                    Popup.create [
                        Popup.isOpen isOpen.Current
                        Popup.onClosed (fun _ -> isOpen.Set false)
                        Popup.isLightDismissEnabled true
                        // Drawn in the window, as the mentions' list: a popup window of its own is
                        // placed by screen coordinates, which XWayland reports wrong
                        Popup.shouldUseOverlayLayer true
                        Popup.placement PlacementMode.BottomEdgeAlignedLeft
                        Popup.placementConstraintAdjustment (PopupPositioning.PopupPositionerConstraintAdjustment.SlideX ||| PopupPositioning.PopupPositionerConstraintAdjustment.FlipY)
                        Popup.child (
                            Border.create [
                                Border.background Colors.popupBackground
                                Border.borderBrush Colors.borderColor
                                Border.borderThickness 1.0
                                Border.cornerRadius Radius.medium
                                Border.padding 8.0
                                // Its presses reach the note's card, which would open the thread
                                Border.onPointerPressed (fun e ->
                                    if e.Route = Avalonia.Interactivity.RoutingStrategies.Bubble then e.Handled <- true)
                                Border.child (
                                    StackPanel.create [
                                        StackPanel.orientation Orientation.Vertical
                                        StackPanel.spacing 8.0
                                        StackPanel.width 264.0
                                        StackPanel.children [
                                            WrapPanel.create [
                                                WrapPanel.children [
                                                    for emoji in reactionEmoji do
                                                        let isYours = yourEmoji = Some emoji
                                                        Button.create [
                                                            Button.width 44.0
                                                            Button.height 40.0
                                                            Button.padding 0.0
                                                            Button.background (if isYours then Colors.primaryButton else Brushes.Transparent :> IBrush)
                                                            Button.content (emojiText 20.0 emoji)
                                                            ToolTip.tip (
                                                                if isYours then "Take your reaction back"
                                                                elif emoji = "👍" then "Like (+)"
                                                                elif emoji = "👎" then "Dislike (-)"
                                                                else $"React with {emoji}")
                                                            Button.onClick (fun _ -> react (NoteInteractions.contentOf emoji))
                                                        ]
                                                ]
                                            ]
                                            DockPanel.create [
                                                DockPanel.children [
                                                    Button.create [
                                                        Button.dock Dock.Right
                                                        Button.margin (Thickness(6.0, 0.0, 0.0, 0.0))
                                                        Button.content "React"
                                                        Button.isEnabled picked.IsSome
                                                        Button.onClick (fun _ -> picked |> Option.iter react)
                                                    ]
                                                    TextBox.create [
                                                        TextBox.placeHolderText "Any emoji"
                                                        TextBox.text typed.Current
                                                        TextBox.onTextChanged typed.Set
                                                        TextBox.onKeyDown (fun e ->
                                                            if e.Key = Key.Enter then
                                                                e.Handled <- true
                                                                typedReaction typed.Current |> Option.iter react)
                                                    ]
                                                ]
                                            ]
                                            match yourEmoji with
                                            | Some emoji ->
                                                Button.create [
                                                    Button.horizontalAlignment HorizontalAlignment.Stretch
                                                    Button.horizontalContentAlignment HorizontalAlignment.Center
                                                    Button.content $"Remove your reaction ({emoji})"
                                                    Button.onClick (fun _ ->
                                                        isOpen.Set false
                                                        acting |> Option.iter (fun account -> dispatch (UnreactRequested (account, note))))
                                                ]
                                            | None -> ()
                                        ]
                                    ])
                            ])
                    ]
                ]
            ])

    // A bookmark, its lower edge notched
    let private bookmarkIcon = lazy (Geometry.Parse "M 4.5,2 H 11.5 V 14 L 8,10.75 L 4.5,14 Z")

    /// The bookmark button of a note, on the right of its buttons: filled, in the accent color,
    /// once the account bookmarked it (NIP-51). A click bookmarks it, privately, or takes its
    /// bookmark away. Disabled, with the reason, while the bookmarks cannot change.
    let bookmarkButton (row: FeedRow) (note: FeedEvent) dispatch : Types.IView =
        let bookmarked = row.Bookmarked.Contains (bookmarkItem note)
        Button.create [
            Button.content (
                icon bookmarkIcon (if bookmarked then Colors.primaryButton else Colors.muted) 16.0 bookmarked
                // Made again when it fills or empties: a patch would keep the fill
                |> View.withKey (if bookmarked then "bookmarked" else "not-bookmarked"))
            Button.padding (Thickness(8.0, 4.0))
            yield! Common.iconButton row.BookmarksBlocked
            yield! Common.blockedBy row.BookmarksBlocked (
                if bookmarked then "Remove bookmark: take it out of your bookmarks."
                else "Bookmark: save it in your bookmarks, privately. Only you can read which notes they hold.")
            // A handler is kept from the first render unless told: the button changes its meaning
            Button.onClick (
                (fun _ -> row.Acting |> Option.iter (fun account -> dispatch (BookmarkRequested (account, note, not bookmarked)))),
                SubPatchOptions.OnChangeOf $"{bookmarked}:{row.Acting |> Option.map AuthorId.toHex}")
        ]

    // A count beside a button of a note, hidden while it is zero
    let private countText (count: string) (visible: bool) =
        TextBlock.create (Attrs.caption @ [
            TextBlock.verticalAlignment VerticalAlignment.Center
            TextBlock.isVisible visible
            TextBlock.text count
        ])

    /// The buttons under a note, with what was done with it beside them (`FeedRow.Counts`): its
    /// replies, reposts, reactions and the sats it was zapped. Reply, Repost, Quote and React need
    /// the account's secret key: without it they are disabled, with the reason, as their menu
    /// items are. The note is watched while they are drawn (`WatchedNotes`): the app asks for its
    /// counts then.
    // A comment or an article takes a reply (a comment) and a reaction: its other buttons are
    // hidden, which keeps every button in its place
    let private noteActions (row: FeedRow) (event: FeedEvent) dispatch =
        let action (geometry: Lazy<Geometry>) (filled: bool) (visible: bool) (count: int) (tip: string) (action: string) (msg: AuthorId -> Msg) =
            let blocked = Common.needsSecretKey row.CanPublish action
            Button.create [
                Button.content (
                    StackPanel.create [
                        StackPanel.orientation Orientation.Horizontal
                        StackPanel.spacing 5.0
                        StackPanel.children [
                            icon geometry Colors.muted 16.0 filled
                            countText (string count) (count > 0)
                        ]
                    ])
                Button.padding (Thickness(8.0, 4.0))
                Button.isVisible visible
                yield! Common.iconButton blocked
                yield! Common.blockedBy blocked tip
                // The handler is kept from the first render unless told: the card may act as another account
                Button.onClick ((fun _ -> row.Acting |> Option.iter (msg >> dispatch)), SubPatchOptions.OnChangeOf (row.Acting |> Option.map AuthorId.toHex |> Option.defaultValue ""))
            ]
        let reposts = acceptsReposts event
        let counts = countsFor row event
        DockPanel.create [
            DockPanel.children [
                // At the bottom right of the note
                Border.create [
                    Border.dock Dock.Right
                    Border.isVisible (acceptsBookmark event)
                    Border.child (bookmarkButton row event dispatch)
                ]
                // Draws nothing
                Border.create [
                    Border.dock Dock.Right
                    Border.isVisible false
                    Border.child (WatchedNotes.watcher (EventId.toHex event.Id))
                ]
                StackPanel.create [
                    StackPanel.orientation Orientation.Horizontal
                    StackPanel.spacing 8.0
                    StackPanel.children [
                        action replyIcon false true counts.Replies (replyName event) ((replyName event).ToLowerInvariant()) (fun account -> ReplyRequested (account, event))
                        if reposts then
                            action repostIcon false true counts.Reposts "Repost" "repost" (fun account -> RepostRequested (account, event))
                        else
                            // An article is reposted by other clients (a generic repost): its count
                            // shows, as in its thread, without the button
                            StackPanel.create [
                                StackPanel.orientation Orientation.Horizontal
                                StackPanel.spacing 5.0
                                StackPanel.margin (Thickness(8.0, 4.0))
                                StackPanel.isVisible (counts.Reposts > 0)
                                StackPanel.children [
                                    icon repostIcon Colors.muted 16.0 false
                                    countText (string counts.Reposts) true
                                ]
                            ]
                        action quoteIcon true reposts 0 "Quote" "quote" (fun account -> QuoteRequested (account, event))
                        reactButton row.Acting event (yourReactionTo row event) row.CanPublish row.Pictures.NotePictures dispatch
                        countText (string counts.Reactions) (counts.Reactions > 0)
                        countText $"⚡ {counts.Sats:N0}" (counts.Sats > 0L)
                    ]
                ]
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

    /// Makes a note card open its thread on a click (`Opening`): a left click in place of what
    /// its column shows, a middle click in a new column right of it. Its menu has both. A press
    /// that moves farther than `clickRadius` before its release opens nothing (it selects text).
    let private opensThreadOnClick (event: FeedEvent) dispatch : Types.IAttr<Border> list = [
        Border.classes [ "note-card" ]
        Border.onPointerPressed (fun e ->
            match cardUnder e, Common.openingOf e with
            | Some card, Some opening when e.Route = Avalonia.Interactivity.RoutingStrategies.Bubble && not e.Handled ->
                card.Tag <- box (e.GetPosition card, opening)
                // The release comes back to the card wherever it happens
                e.Pointer.Capture card
                e.Handled <- true
            | _ -> ())
        Border.onPointerReleased (fun e ->
            match cardUnder e with
            | Some card when e.Route = Avalonia.Interactivity.RoutingStrategies.Bubble && not e.Handled ->
                match card.Tag with
                | :? (Point * Opening) as pressed ->
                    let pressedAt, opening = pressed
                    card.Tag <- null
                    e.Pointer.Capture null
                    let releasedAt = e.GetPosition card
                    if abs (releasedAt.X - pressedAt.X) < clickRadius && abs (releasedAt.Y - pressedAt.Y) < clickRadius then
                        e.Handled <- true
                        dispatch (placed opening (ViewThread event))
                | _ -> ()
            | _ -> ())
    ]

    /// The name a note card gives an author: their profile's, else the one the note was cached
    /// with (a quoted note's is set once, when it arrives: its profile may be newer). Without
    /// either, `nameLine` writes the start of their npub
    let private cardName (profile: UserProfile option) (event: FeedEvent) =
        profile
        |> Option.bind (fun p -> p.DisplayName |> Option.orElse p.Name)
        |> Option.orElse event.AuthorName

    /// A profile picture of a note card, `size` across: the picture, or the first letter of the
    /// name on the author's color, with the badge when the account shown follows them. A click on
    /// it, or on its badge, opens the author's page, not the thread (`Common.opensPage`).
    let private cardPicture dispatch (row: FeedRow) (size: float) (profile: UserProfile option) (name: string option) (author: AuthorId) (attrs: Types.IAttr<Border> list) : Types.IView<Border> =
        Border.create (Common.opensPage (AuthorId.toHex author) (fun opening -> dispatch (placed opening (ViewAuthor author))) @ attrs @ [
            Border.verticalAlignment VerticalAlignment.Top
            Border.child (
                profilePictureOf size (Some author) name (profile |> Option.bind _.PictureData) (profile |> Option.bind _.Picture) [
                    Border.verticalAlignment VerticalAlignment.Top
                ]
                |> Common.withFollowBadge (row.Followed.Contains (AuthorId.toHex author)) size)
        ])

    /// How wide the picture of a reposted note's author is, over the reposter's
    let private repostedAuthorSize = 26.0

    /// The pictures of a repost, overlapped as Amethyst draws a boost: the reposter's, as a note's,
    /// and over its bottom right corner the smaller picture of the author of the note it shares,
    /// in a ring of the card's background that keeps the two apart. The column is as wide as a
    /// note's picture, so the text of a repost lines up with a note's: the author's picture
    /// reaches a little into the gap beside it.
    let private repostPictures dispatch (row: FeedRow) (reposter: UserProfile option) (repost: FeedEvent) (author: UserProfile option) (note: FeedEvent) =
        let ring = 2.0
        Panel.create [
            Panel.dock Dock.Left
            Panel.width Dimensions.avatarSize
            Panel.height (Dimensions.avatarSize + 12.0)
            Panel.margin (Thickness(0.0, 0.0, 10.0, 0.0))
            Panel.verticalAlignment VerticalAlignment.Top
            Panel.children [
                cardPicture dispatch row Dimensions.avatarSize reposter (cardName reposter repost) repost.Author []
                Border.create [
                    Border.horizontalAlignment HorizontalAlignment.Right
                    Border.verticalAlignment VerticalAlignment.Bottom
                    Border.margin (Thickness(0.0, 0.0, -4.0, 0.0))
                    Border.padding (Thickness ring)
                    Border.cornerRadius (CornerRadius (repostedAuthorSize / 2.0 + ring))
                    Border.background Colors.contentBackground
                    Border.child (cardPicture dispatch row repostedAuthorSize author (cardName author note) note.Author [])
                ]
            ]
        ]

    /// A line of a note card's header: a name, "reposted" in green after a reposter's, and how
    /// old the event is, with its date on hover
    let private nameLine (name: string option) (author: AuthorId) (reposted: bool) (createdAt: System.DateTime) =
        DockPanel.create [
            DockPanel.children [
                TextBlock.create [
                    TextBlock.dock Dock.Left
                    TextBlock.fontWeight FontWeight.SemiBold
                    TextBlock.textTrimming TextTrimming.CharacterEllipsis
                    TextBlock.text (
                        name
                        |> Option.defaultValue (
                            let npub = NostrService.formatAuthorId author
                            npub[..15] + "..."))
                ]
                if reposted then
                    TextBlock.create (Attrs.tinyText @ [
                        TextBlock.dock Dock.Left
                        TextBlock.margin (Thickness(6.0, 0.0, 0.0, 0.0))
                        TextBlock.verticalAlignment VerticalAlignment.Center
                        TextBlock.foreground repostColor
                        TextBlock.text "reposted"
                    ])
                TextBlock.create (Attrs.tinyText @ [
                    TextBlock.margin (Thickness(8.0, 0.0, 0.0, 0.0))
                    TextBlock.verticalAlignment VerticalAlignment.Center
                    TextBlock.horizontalAlignment HorizontalAlignment.Left
                    Common.ageText createdAt
                    ToolTip.tip (Common.fullDate createdAt)
                ])
            ]
        ]

    /// A note as a card: its author's picture and name, its date, its content, the buttons under
    /// it and its context menu. The notes it quotes are drawn inside it as the same card, on the
    /// quote background, down to maxQuoteDepth; deeper quotes are drawn as a short box.
    /// `quoteDepth` is 0 for a note, 1 for a note it quotes, and so on. `bar`, when given, is
    /// drawn under the content in place of the buttons. A click on the card opens the note's thread.
    ///
    /// A repost (kind 6, or 16 for an article) is one card with the note it shares, not a card around a quote: the
    /// reposter's picture with the author's over it (`repostPictures`), the reposter's name and
    /// "reposted" over the author's name, then the note's content. Its buttons, its menu and a
    /// click act on the note. Until the note arrives, the reposter alone says it is on its way.
    let rec noteCard dispatch (row: FeedRow) (quoteDepth: int) (author: UserProfile option) (bar: Types.IView option) (event: FeedEvent) : Types.IView<Border> =
        let isQuote = quoteDepth > 0
        let isRepost = Repost.isKind event.Kind
        let reposted = repostedNote row.Events event
        // What the card shows and acts on: the note a repost shares, or the event itself
        let note = reposted |> Option.defaultValue event
        let noteAuthor =
            match reposted with
            | Some note -> row.Profiles |> Map.tryFind (NostrService.authorIdToBytes note.Author)
            | None -> author
        let quoteView =
            if quoteDepth >= maxQuoteDepth then None
            else
                Some (fun (quoted: FeedEvent) ->
                    let quotedAuthor = row.Profiles |> Map.tryFind (NostrService.authorIdToBytes quoted.Author)
                    noteCard dispatch row (quoteDepth + 1) quotedAuthor None quoted :> Types.IView)
        let clicks =
            // An article's picture comes first, above its text
            let pictures =
                (note.Article |> Option.bind _.Image |> Option.toList)
                @ (contentParts note.Content |> List.choose (function Content.ImagePart url -> Some url | _ -> None))
                |> List.distinct
            { Key = EventId.toHex note.Id
              OpenPicture = fun url -> dispatch (ViewImage (pictures, url))
              OpenVideo = fun url -> dispatch (ViewVideo url)
              OpenHashtag = fun tag opening -> dispatch (placed opening (ViewHashtag tag))
              OpenAuthor = fun author relays opening -> dispatch (placed opening (ViewMention (author, relays)))
              LinkHovered = fun target -> dispatch (LinkHovered target)
              OpenLinked = fun target opening -> dispatch (placed opening (LinkOpened target))
              Linked = row.Events
              Pictures = row.Pictures
              Media = note.Media
              Emoji = note.Emoji }

        Border.create ((if isQuote then Attrs.quotedEvent else Attrs.feedEvent) @ opensThreadOnClick note dispatch @ [
            Border.margin (Thickness(0.0, 5.0))
            // A card set to act as another account than its column's is framed in that account's
            // color ("On behalf of"); its quotes act as it too. Always as thick, so the card does
            // not move when it is set.
            if not isQuote then
                Border.borderThickness 2.0
                Border.borderBrush (
                    match row.Acting with
                    | Some account when row.OnBehalfOf ->
                        row.Accounts
                        |> List.tryFind (fun choice -> AuthorId.toBytes choice.Key = AuthorId.toBytes account)
                        |> Option.map _.Color
                        |> Option.defaultWith (fun () -> Colors.accountColor (AuthorId.toBytes account))
                    | _ -> Brushes.Transparent)
            Border.contextMenu (
                eventContextMenu row.Applications row.Accounts row.ColumnAccount row.Acting (row.Bookmarked.Contains (bookmarkItem note)) row.MuteBlocked row.BookmarksBlocked
                    (isActing row note.Author) row.CanPublish note dispatch)
            Border.child (
                DockPanel.create [
                    DockPanel.children [
                        match reposted with
                        | Some note -> repostPictures dispatch row author event noteAuthor note
                        | None ->
                            cardPicture dispatch row Dimensions.avatarSize author (cardName author event) event.Author [
                                Border.dock Dock.Left
                                Border.margin (Thickness(0.0, 0.0, 10.0, 0.0))
                            ]
                        StackPanel.create [
                            StackPanel.orientation Orientation.Vertical
                            StackPanel.spacing 5.0
                            StackPanel.children [
                                match reposted with
                                | Some note ->
                                    StackPanel.create [
                                        StackPanel.spacing 2.0
                                        StackPanel.children [
                                            nameLine (cardName author event) event.Author true event.CreatedAt
                                            nameLine (cardName noteAuthor note) note.Author false note.CreatedAt
                                        ]
                                    ]
                                | None -> nameLine (cardName author event) event.Author isRepost event.CreatedAt
                                if isRepost && reposted.IsNone then
                                    TextBlock.create (Attrs.wrappedText @ [
                                        TextBlock.foreground Colors.muted
                                        TextBlock.text (
                                            if event.Kind = Kind.GenericRepost then "What it reposts has not arrived yet."
                                            else "The note it reposts has not arrived yet.")
                                    ])
                                else
                                    match note.Article with
                                    // An article is read in full where it is shown alone, with a bar of
                                    // the page's in place of its buttons: its thread, Event Info. In a
                                    // list or a quote it shows its head, and a click opens its thread.
                                    | Some article when isQuote || bar.IsNone -> articleHead clicks false article
                                    | article -> renderContent row.Profiles row.Events row.Previews quoteView clicks article note.Content
                                match bar with
                                | Some bar -> bar
                                | None when acceptsActions note -> noteActions row note dispatch
                                | None -> ()
                            ]
                        ]
                    ]
                ]
            )
        ])
        // Made again when the note it shows changes, as a repost's when its note arrives: its
        // click and its menu keep the handlers they were made with
        |> View.withKey (EventId.toHex note.Id)

    // Takes only dispatch besides the row: the feed list keeps this view from its first render
    let feedRowView dispatch (row: FeedRow) =
        noteCard dispatch row 0 row.Author None row.Event

    /// Every author whose profile the app has: the store's, and the feed's it lacks
    let knownProfiles (store: DomainStore) (model: Model) : UserProfile seq =
        let fromStore =
            store.ProfileCache
            |> Map.toSeq
            |> Seq.map (fun (_, cached) ->
                { UserProfile.AuthorId = cached.Profile.AuthorId
                  Name = cached.Profile.Name
                  DisplayName = cached.Profile.DisplayName
                  About = cached.Profile.About
                  Picture = cached.Profile.Picture
                  PictureData = cached.PictureData
                  Nip05 = cached.Profile.Nip05 })
        let fromFeed =
            model.ProfileCache
            |> Map.toSeq
            |> Seq.filter (fun (key, _) -> not (store.ProfileCache.ContainsKey key))
            |> Seq.map snd
        Seq.append fromStore fromFeed

    /// Content written as a note's is, drawn as a note card draws its content, without the card:
    /// its Markdown, mentions by name, hashtags, links and the cards of the first ones, pictures,
    /// videos, and the notes it quotes as cards. For a private message (kind 14), whose content
    /// NIP-17 writes as a note's: `id` and `author` are the message's, `emoji` the pictures of the
    /// custom emoji it writes (NIP-30). Clicks send what a note card's send.
    let contentView (store: DomainStore) (model: Model) (id: EventId) (author: AuthorId) (content: string) (emoji: Map<string, string>) dispatch : Types.IView =
        let written : FeedEvent = {
            Id = id
            Author = author
            AuthorName = None
            Content = content
            CreatedAt = System.DateTime.MinValue
            Kind = Kind.Text
            ReplyTo = None
            Relays = []
            RawJson = ""
            ProofOfWork = None
            Media = Map.empty
            Emoji = emoji
            Hashtags = []
            Root = None
            Article = None
            ReplyToAddress = None
            RootAddress = None
            RepostedAddress = None }
        let row = feedRow store model written
        // The authors it mentions by name: the row has only those of the feed's cache
        let profiles =
            contentParts content
            |> List.choose (function Content.MentionPart (mentioned, _) -> Some mentioned | _ -> None)
            |> List.fold (fun profiles mentioned ->
                match profileOf store model mentioned with
                | Some profile -> Map.add (AuthorId.toBytes mentioned) profile profiles
                | None -> profiles) row.Profiles
        let row = { row with Profiles = profiles }
        let quoteView (quoted: FeedEvent) =
            noteCard dispatch row 1 (profileOf store model quoted.Author) None quoted :> Types.IView
        let pictures =
            contentParts content
            |> List.choose (function Content.ImagePart url -> Some url | _ -> None)
            |> List.distinct
        let clicks =
            { Key = EventId.toHex id
              OpenPicture = fun url -> dispatch (ViewImage (pictures, url))
              OpenVideo = fun url -> dispatch (ViewVideo url)
              OpenHashtag = fun tag opening -> dispatch (placed opening (ViewHashtag tag))
              OpenAuthor = fun author relays opening -> dispatch (placed opening (ViewMention (author, relays)))
              LinkHovered = fun target -> dispatch (LinkHovered target)
              OpenLinked = fun target opening -> dispatch (placed opening (LinkOpened target))
              Linked = row.Events
              Pictures = model.Pictures
              Media = Map.empty
              Emoji = emoji }
        renderContent profiles row.Events row.Previews (Some quoteView) clicks None content

    /// Content written as a note's, as one line of plain text, for a list that shows how it
    /// starts: without its Markdown, with a mention as the author's name, and a quoted note, a
    /// picture, a video or a Lightning invoice or offer in words
    let plainText (store: DomainStore) (model: Model) (content: string) =
        let ofInline (item: Markdown.Inline) =
            match item with
            | Markdown.Part (Content.TextPart text, _) -> text
            | Markdown.Part (Content.HashtagPart tag, _) -> $"#{tag}"
            | Markdown.Part (Content.MentionPart (author, _), _) ->
                let profiles =
                    profileOf store model author
                    |> Option.map (fun profile -> Map.ofList [ NostrService.authorIdToBytes author, profile ])
                    |> Option.defaultValue Map.empty
                mentionText profiles author
            | Markdown.Part (Content.UrlPart url, _) -> url
            | Markdown.Part (Content.ImagePart _, _) -> "[picture]"
            | Markdown.Part (Content.VideoPart _, _) -> "[video]"
            | Markdown.Part (Content.InvoicePart invoice, _) -> $"[{LightningInvoice.summary invoice}]"
            | Markdown.Part (Content.OfferPart offer, _) -> $"[{LightningInvoice.offerSummary offer}]"
            | Markdown.Part (Content.EventPart _, _) -> "[quoted note]"
            | Markdown.Part (Content.AddressPart (kind, _, _, _), _) -> $"[quoted {(kindName kind).ToLowerInvariant()}]"
            | Markdown.Code code -> code
            | Markdown.Link (label, _, _)
            | Markdown.NostrLink (label, _, _) -> label
        let text =
            contentBlocks content
            |> List.map (function
                | Markdown.Paragraph inlines
                | Markdown.Heading (_, inlines)
                | Markdown.Quote inlines
                | Markdown.ListItem (_, _, inlines) -> inlines |> List.map ofInline |> String.concat ""
                | Markdown.CodeBlock code -> code
                | Markdown.Rule -> "")
            |> String.concat " "
        System.Text.RegularExpressions.Regex.Replace(text, @"\s+", " ").Trim()

    /// What contents drawn with `contentView` need that the feed may not have yet: the profiles
    /// they mention, the notes they quote and the previews of their first links, each asked for
    /// once, as for a note that arrives
    let wantedBy (contents: string list) : Msg list =
        let parts = contents |> List.collect contentParts
        let mentioned = parts |> List.choose (function Content.MentionPart (author, _) -> Some author | _ -> None)
        let quoted = parts |> List.filter (quoteKey >> Option.isSome)
        let urls = contents |> List.collect previewUrlsOf
        [ if not mentioned.IsEmpty then ProfilesWanted mentioned
          if not quoted.IsEmpty then QuotesWanted quoted
          if not urls.IsEmpty then PreviewsWanted urls ]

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

    /// The notes a feed holds back while scrolled down that Show puts above the note at its top
    /// (`showHeldNotes`): those not older than it. Held notes are not all new: a relay that
    /// answers late sends its newest notes since the feed asked, mostly older than the top, and
    /// Counts brings the reposts of the notes coming on screen. Show puts those below the top,
    /// among the notes shown, where they are no new notes to scroll up to.
    let private newNotes (model: Model) (list: FeedList) =
        let held = list.HeldEvents |> List.filter (isMuted model >> not)
        match list.Events |> List.tryFind (isMuted model >> not) with
        | Some top -> held |> List.filter (fun note -> note.CreatedAt >= top.CreatedAt)
        | None -> held

    let private newNotesBanner (feedOf: AuthorId) (count: int) dispatch =
        Button.create (Attrs.primaryButton @ [
            Button.horizontalAlignment HorizontalAlignment.Center
            Button.verticalAlignment VerticalAlignment.Top
            Button.margin (Thickness(0.0, 8.0, 0.0, 0.0))
            Button.padding (Thickness(14.0, 6.0))
            Button.cornerRadius (CornerRadius 16.0)
            Button.content (if count = 1 then "↑ 1 new note" else $"↑ {count} new notes")
            Button.onClick ((fun _ -> dispatch (ShowNewNotes feedOf)), SubPatchOptions.OnChangeOf (AuthorId.toHex feedOf))
        ])

    /// The feed of `feedOf`: the notes of the authors it follows, newest first, its cards acting
    /// as the account the model acts as (`actingAs`), whose mute list hides some
    let view (store: DomainStore) (model: Model) (feedOf: AuthorId) dispatch =
        let list = feedList feedOf model |> Option.defaultWith (fun () -> FeedList.empty feedOf)
        let rows =
            list.Events |> List.filter (isMuted model >> not) |> List.map (feedRow store model)

        let feedContent =
            ScrollViewer.create [
                ScrollViewer.verticalScrollBarVisibility ScrollBarVisibility.Auto
                // Re-subscribed when IsAtTop changes, so it only reports a change
                ScrollViewer.onScrollChanged (
                    (fun args ->
                        match args.Source with
                        | :? ScrollViewer as scroller ->
                            let atTop = scroller.Offset.Y < topMargin
                            if atTop <> list.IsAtTop then dispatch (AtTopChanged (feedOf, atTop))
                        | _ -> ()),
                    SubPatchOptions.OnChangeOf (list.IsAtTop, AuthorId.toHex feedOf))
                scrollToTopOn list.ScrollToTopRequests
                ScrollViewer.content (VirtualList.create _.Key sameRow (feedRowView dispatch) rows)
            ]

        // The banner of new notes goes over the notes
        Panel.create [
            Panel.children [
                feedContent

                match newNotes model list with
                | [] -> ()
                | fresh -> newNotesBanner feedOf fresh.Length dispatch
            ]
        ]
