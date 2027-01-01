namespace Nostra.Desktop

open Avalonia
open Avalonia.Controls
open Avalonia.Controls.Documents
open Avalonia.FuncUI
open Avalonia.FuncUI.DSL
open Avalonia.Input
open Avalonia.Layout
open Avalonia.Media
open Nostra
open Nostra.Desktop.Infrastructure
open Styles

/// A note's content drawn: its Markdown blocks, their text, mentions, hashtags and NIP-19
/// links, and the pictures, link cards and quoted notes between them; an article's head
module NoteBody =
    open Pictures
    open OpenWith
    open NoteContent
    open NoteMedia

    /// How a mention reads: "@" and the mentioned profile's name, or the start of its npub
    let mentionText (profileCache: Map<byte[], UserProfile>) (authorId: AuthorId) =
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
            linkPreview click (urlPreviewCache |> Map.tryFind url) url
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

    /// The head of an article (NIP-23): its title in large letters, its summary, then its picture:
    /// as wide as the text when the article is read in full, else as a note's, at most 300 high.
    let articleHead (click: ContentClicks) (inFull: bool) (article: Article) : Types.IView =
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
    let renderContent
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
