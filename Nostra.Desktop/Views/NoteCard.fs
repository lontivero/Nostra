namespace Nostra.Desktop

open Avalonia
open Avalonia.Controls
open Avalonia.Controls.Documents
open Avalonia.FuncUI
open Avalonia.FuncUI.DSL
open Avalonia.Input
open Avalonia.Layout
open Avalonia.Media
open Avalonia.VisualTree
open Nostra
open Nostra.Desktop.Infrastructure
open Nostra.Desktop.Store
open Styles

/// A note's card: its author, its content with its quotes, and its buttons. And a note's content
/// drawn elsewhere (`contentView`, `plainText`)
module NoteCard =
    open Pictures
    open OpenWith
    open NoteContent
    open NoteMedia
    open NoteBody
    open Feed
    open FeedRows
    open NoteActions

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
