namespace Nostra.Desktop

open Avalonia
open Avalonia.Controls
open Avalonia.Controls.Primitives
open Avalonia.Controls.Primitives.PopupPositioning
open Avalonia.Controls.Shapes
open Avalonia.FuncUI.Builder
open Avalonia.FuncUI.DSL
open Avalonia.FuncUI.Types
open Avalonia.Input
open Avalonia.Layout
open Avalonia.Media
open Avalonia.VisualTree
open Nostra
open Nostra.Desktop.Infrastructure
open Nostra.Desktop.Store
open Styles

/// The compose box: its text with the list of mentions, the note's preview, its uploads, its
/// proof of work and the account it writes as; and the button that opens it
module ComposeBox =
    open Compose

    /// What the compose box writes in answer to an event: a reply to a note or a comment (NIP-10,
    /// NIP-22), a comment on an article (NIP-22)
    let private answerName (parent: FeedEvent option) =
        parent |> Option.map (Feed.replyName >> _.ToLowerInvariant()) |> Option.defaultValue "note"

    /// What the compose box writes: a note, a reply or a comment, or an article's new version
    let private writtenName (model: Model) =
        if model.Editing.IsSome then "article" else answerName model.ReplyingTo

    /// Above the text while it edits an article: what it edits, and the article's title, summary
    /// and picture. Always there, hidden unless it edits one: the text box after it keeps its place.
    let private articleFields (edit: ArticleEdit option) dispatch =
        let field (label: string) (value: string) (hint: string) (multiline: bool) (msg: string -> Msg) =
            DockPanel.create [
                DockPanel.children [
                    TextBlock.create (Attrs.caption @ [
                        TextBlock.dock Dock.Left
                        TextBlock.width 70.0
                        TextBlock.verticalAlignment VerticalAlignment.Center
                        TextBlock.text label
                    ])
                    TextBox.create [
                        TextBox.placeHolderText hint
                        TextBox.text value
                        if multiline then
                            TextBox.acceptsReturn true
                            TextBox.textWrapping TextWrapping.Wrap
                            TextBox.maxHeight 80.0
                        TextBox.onTextChanged (msg >> dispatch)
                    ]
                ]
            ]
        let valueOf (read: ArticleEdit -> string) = edit |> Option.map read |> Option.defaultValue ""
        StackPanel.create [
            StackPanel.dock Dock.Top
            StackPanel.margin (Spacing.bottom 8.0)
            StackPanel.spacing 6.0
            StackPanel.isVisible edit.IsSome
            StackPanel.children [
                TextBlock.create (Attrs.caption @ [
                    TextBlock.text "✎ Editing your article: publishing it makes a new version, which replaces it"
                ])
                field "Title" (valueOf _.Title) "Its title" false UpdateArticleTitle
                field "Summary" (valueOf _.Summary) "A sentence or two on what it is about" true UpdateArticleSummary
                field "Picture" (valueOf _.Image) "The address of the picture at its top (https://...)" false UpdateArticleImage
            ]
        ]

    /// Above the compose box while it writes a reply: the note it answers, or the article's title
    let private replyBanner (parent: FeedEvent) dispatch =
        let name =
            parent.AuthorName
            |> Option.defaultValue ((NostrService.formatAuthorId parent.Author)[..15] + "...")
        let excerpt =
            let oneLine =
                parent.Article
                |> Option.bind _.Title
                |> Option.defaultValue parent.Content
                |> _.ReplaceLineEndings(" ")
            if oneLine.Length > 100 then oneLine.Substring(0, 97) + "..." else oneLine
        let answering = if parent.Kind = Kind.Article then $"Commenting on {name}'s article" else $"Replying to {name}"
        DockPanel.create [
            DockPanel.dock Dock.Top
            DockPanel.margin (Spacing.bottom 8.0)
            DockPanel.children [
                Button.create [
                    Button.dock Dock.Right
                    Button.content "x"
                    Button.padding (Thickness(6.0, 0.0))
                    Button.onClick (fun _ -> dispatch CancelReply)
                ]
                TextBlock.create (Attrs.caption @ Attrs.ellipsisText @ [
                    TextBlock.verticalAlignment VerticalAlignment.Center
                    TextBlock.text $"↩ {answering}: {excerpt}"
                ])
            ]
        ]

    /// The button that opens the compose box floats in the bottom left corner of the feed
    let private composeButtonMargin = Thickness 20.0
    let private composeButtonShadow = BoxShadows(BoxShadow.Parse "0 4 16 0 #A0000000")
    let private composeButtonSize = 56.0

    // The theme gives a hovered or pressed button its own background: these keep the button's
    // color. Each button gets them in its own resources, which cannot be shared with another control.
    let private keepColor (button: Button) =
        button.Resources["ButtonBackgroundPointerOver"] <- Colors.composeButtonHover
        button.Resources["ButtonBackgroundPressed"] <- Colors.composeButtonPressed
        button.Resources["ButtonForegroundPointerOver"] <- Colors.buttonText
        button.Resources["ButtonForegroundPressed"] <- Colors.buttonText

    let private plusSign = lazy (Geometry.Parse "M 0,9 L 18,9 M 9,0 L 9,18")

    /// Disabled, with the reason, without the account's secret key, as every action that needs it
    let composeButton (writer: AuthorId option) (signing: Signing) dispatch =
        Border.create [
            Border.horizontalAlignment HorizontalAlignment.Left
            Border.verticalAlignment VerticalAlignment.Bottom
            Border.margin composeButtonMargin
            Border.cornerRadius (CornerRadius (composeButtonSize / 2.0))
            Border.boxShadows composeButtonShadow
            Border.child (
                Button.create [
                    Button.width composeButtonSize
                    Button.height composeButtonSize
                    Button.padding Spacing.none
                    Button.cornerRadius (CornerRadius (composeButtonSize / 2.0))
                    Button.background Colors.composeButton
                    Button.init keepColor
                    Button.horizontalContentAlignment HorizontalAlignment.Center
                    Button.verticalContentAlignment VerticalAlignment.Center
                    // No account can sign here: `signing` says whether some are locked
                    yield! Common.blockedBy
                        (match writer, signing with
                         | None, Signing.Locked -> Some "Every account that has its secret key here is locked: unlock one with its password to publish notes."
                         | None, _ -> Some "No account has its secret key here: none can publish notes."
                         | Some _, signing -> Common.needsSecretKey signing "publish notes")
                        "New note"
                    Button.onClick ((fun _ -> writer |> Option.iter (OpenComposer >> dispatch)), SubPatchOptions.OnChangeOf (writer |> Option.map AuthorId.toHex |> Option.defaultValue ""))
                    Button.content (
                        Path.create [
                            Path.data plusSign.Value
                            Path.stroke Colors.buttonText
                            Path.strokeThickness 3.0
                            Path.strokeLineCap PenLineCap.Round
                        ]
                    )
                ]
            )
        ]

    // The compose box's text is as tall as the model says, and the box grows around it with what
    // it shows besides: the note it answers, the notes it quotes. The bar along its bottom edge
    // resizes the text:
    // while it is dragged the text follows the pointer, and the height it ends at goes to the model.
    let private composerName = "composer"
    let private composerTextName = "composer-text"
    let private minComposerHeight = 60.0
    // Of the window's height, so the feed stays in view
    let private maxComposerShare = 0.7

    /// A drag of the resize bar: where the pointer and the text's height started
    type private Resize = { StartY: float; StartHeight: float }

    let private resizeCursor = lazy (new Cursor(StandardCursorType.SizeNorthSouth))

    let private named (name: string) (controls: seq<Visual>) =
        controls |> Seq.tryPick (function :? Border as border when border.Name = name -> Some border | _ -> None)

    /// The text the bar resizes, in the compose box the bar is in
    let private composerOf (bar: Border) =
        bar.GetVisualAncestors () |> named composerName
        |> Option.bind (fun composer -> composer.GetVisualDescendants () |> named composerTextName)

    // In the window, so the bar moving with the box does not change it
    let private pointerY (e: PointerEventArgs) (bar: Border) =
        (e.GetPosition (TopLevel.GetTopLevel bar)).Y

    let private resizeBar dispatch =
        let finish (bar: Border) =
            match bar.Tag, composerOf bar with
            | :? Resize, Some composer ->
                bar.Tag <- null
                dispatch (ResizeComposer composer.Height)
            | _ -> bar.Tag <- null
        Border.create [
            Border.dock Dock.Bottom
            Border.height 14.0
            // Transparent rather than none, so the whole bar takes the pointer
            Border.background Brushes.Transparent
            Border.cursor resizeCursor.Value
            ToolTip.tip "Drag to resize"
            Border.onPointerPressed (fun e ->
                match e.Source with
                | :? Border as bar when e.GetCurrentPoint(bar).Properties.IsLeftButtonPressed ->
                    composerOf bar
                    |> Option.iter (fun composer ->
                        bar.Tag <- box { StartY = pointerY e bar; StartHeight = composer.Bounds.Height }
                        e.Pointer.Capture bar
                        e.Handled <- true)
                | _ -> ())
            Border.onPointerMoved (fun e ->
                match e.Source with
                | :? Border as bar ->
                    match bar.Tag, composerOf bar with
                    | :? Resize as resize, Some composer ->
                        let maxHeight = max minComposerHeight ((TopLevel.GetTopLevel bar).Bounds.Height * maxComposerShare)
                        let height = resize.StartHeight + pointerY e bar - resize.StartY
                        composer.Height <- height |> max minComposerHeight |> min maxHeight
                    | _ -> ()
                | _ -> ())
            Border.onPointerReleased (fun e ->
                match e.Source with
                | :? Border as bar ->
                    finish bar
                    e.Pointer.Capture null
                | _ -> ())
            Border.onPointerCaptureLost (fun e ->
                match e.Source with
                | :? Border as bar -> finish bar
                | _ -> ())
            Border.child (
                // The handle, drawn only: the bar takes the pointer
                Border.create [
                    Border.width 40.0
                    Border.height 4.0
                    Border.cornerRadius (CornerRadius 2.0)
                    Border.background Colors.mutedText
                    Border.horizontalAlignment HorizontalAlignment.Center
                    Border.verticalAlignment VerticalAlignment.Center
                    Border.isHitTestVisible false
                ]
            )
        ]

    /// A note the compose box's text quotes (or an event, by its address): its short card, and a
    /// button that takes it out of the text
    let private quotePreview (store: DomainStore) (feed: Feed.Model) dispatch (quote: Content.ContentPart) : IView =
        let quoted = NoteContent.quoteKey quote |> Option.bind (fun key -> feed.EventCache |> Map.tryFind key)
        DockPanel.create [
            DockPanel.children [
                Button.create [
                    Button.dock Dock.Right
                    Button.verticalAlignment VerticalAlignment.Top
                    Button.margin (Thickness(6.0, 2.0, 0.0, 0.0))
                    Button.padding (Thickness(6.0, 0.0))
                    Button.content "x"
                    ToolTip.tip "Do not quote it"
                    // The cards shift as one is taken out: the handler follows the quote
                    Button.onClick (
                        (fun _ -> dispatch (RemoveQuote quote)),
                        SubPatchOptions.OnChangeOf (NoteContent.quoteKey quote |> Option.map System.Convert.ToHexString))
                ]
                NoteBody.shortQuoteCard (Feed.profileOf store feed) quoted quote 2
            ]
        ]

    // Text that starts a sentence
    let private capitalized (text: string) =
        if text = "" then text else string (System.Char.ToUpperInvariant text[0]) + text.Substring 1

    /// A file pasted in the compose box: uploading, or why it was not uploaded, with an × that
    /// takes the message away
    let private uploadLine (upload: Upload) dispatch : IView =
        match upload.Failure with
        | None ->
            TextBlock.create (Attrs.caption @ Attrs.wrappedText @ [ TextBlock.text $"Uploading: {upload.Label}…" ])
        | Some reason ->
            DockPanel.create [
                DockPanel.children [
                    Button.create [
                        Button.dock Dock.Right
                        Button.content "✕"
                        Button.padding (Thickness(6.0, 0.0))
                        Button.verticalAlignment VerticalAlignment.Top
                        Button.background Brushes.Transparent
                        ToolTip.tip "Dismiss"
                        Button.onClick (fun _ -> dispatch (DismissUpload upload.Id))
                    ]
                    // Not Attrs.caption, which has a foreground: of two, a patch keeps the first
                    TextBlock.create (Attrs.wrappedText @ [
                        TextBlock.fontSize FontSizes.small
                        TextBlock.foreground Colors.error
                        TextBlock.text $"Not uploaded: {upload.Label}. {capitalized (reason.TrimEnd '.')}."
                    ])
                ]
            ]

    /// The authors listed for the "@name" being typed, each with the reference choosing them puts
    /// in the text, and the one picked. None listed once Escape closed the list.
    let private mentionChoices (store: DomainStore) (feed: Feed.Model) (model: Model) (writeRelaysOf: AuthorId -> string list) =
        match model.Mention with
        | Some mention when not mention.Dismissed ->
            // The followed first: those of the account it writes as
            let writer = Feed.actingAs (Feed.Actor.ofAccount model.Account) feed
            let isFollowed = Feed.follows writer
            let shown =
                Feed.knownProfiles store feed
                |> Mentions.suggestions isFollowed mention.Typed.Query
                |> List.map (fun profile ->
                    // With the picture the settings show
                    Feed.profileOf store feed profile.AuthorId |> Option.defaultValue profile,
                    Mentions.reference (writeRelaysOf profile.AuthorId) profile.AuthorId)
            // The arrows go round the list
            let count = max 1 shown.Length
            shown, ((mention.Selected % count) + count) % count
        | _ -> [], 0

    // A preview taller than this scrolls: the feed under the compose box stays in view
    let private maxPreviewHeight = 360.0

    /// The note as it will look, drawn by the feed's own card from the text as it is typed, as
    /// `account` (the account shown) would publish it. It is not a note yet, and takes no clicks:
    /// a click on a card opens its thread.
    let private composePreview (store: DomainStore) (feed: Feed.Model) (feedDispatch: Feed.Msg -> unit) (model: Model) (account: AuthorId option) : IView =
        // Sent trimmed
        let text = model.Text.Trim()
        // An article edited is drawn as its new version will be: its title, summary and picture
        // over its text, without HTML
        let article =
            model.Editing
            |> Option.map (fun edit ->
                Article.ofTags (
                    (edit.Original.Tags |> List.filter (function Tag (("d" | "published_at"), _) -> true | _ -> false))
                    @ [ Tag ("title", [ edit.Title ]); Tag ("summary", [ edit.Summary ]); Tag ("image", [ edit.Image ]) ]))
        let card : IView option =
            match account with
            | Some author when model.Preview && text <> "" ->
                let draft : FeedEvent = {
                    Id = EventId (Array.zeroCreate 32)
                    Author = author
                    AuthorName = None
                    Content = (if article.IsSome then Article.text text else text)
                    CreatedAt = System.DateTime.UtcNow
                    Kind = (if article.IsSome then Kind.Article else Kind.Text)
                    ReplyTo = model.ReplyingTo |> Option.map _.Id
                    Relays = []
                    RawJson = ""
                    ProofOfWork = None
                    // What the note will say of the files uploaded for it
                    Media = model.Uploaded |> List.map Blossom.imetaTag |> Content.mediaOf
                    // The app writes no custom emoji yet
                    Emoji = Map.empty
                    Hashtags = []
                    Root = None
                    Article = article
                    ReplyToAddress = None
                    RootAddress = None
                    RepostedAddress = None }
                let row = FeedRows.feedRow store (Feed.actingAs (Feed.Actor.ofAccount (Some author)) feed) draft
                // The authors it mentions by name: the row has only those of the feed's cache,
                // and a mention can be chosen among the store's
                let profiles =
                    Content.parseContent text
                    |> List.choose (function Content.MentionPart (mentioned, _) -> Some mentioned | _ -> None)
                    |> List.fold (fun profiles mentioned ->
                        match Feed.profileOf store feed mentioned with
                        | Some profile -> Map.add (AuthorId.toBytes mentioned) profile profiles
                        | None -> profiles) row.Profiles
                // In place of the note's buttons
                let bar =
                    TextBlock.create (Attrs.tinyText @ [
                        TextBlock.text $"Preview of your {writtenName model}"
                    ])
                Some (NoteCard.noteCard feedDispatch { row with Profiles = profiles } 0 row.Author (Some bar) draft)
            | _ -> None
        Border.create [
            Border.dock Dock.Bottom
            Border.margin (Thickness(0.0, 8.0, 0.0, 0.0))
            Border.isVisible model.Preview
            Border.child (
                ScrollViewer.create [
                    ScrollViewer.maxHeight maxPreviewHeight
                    // So the wheel scrolls it over the card, which takes no pointer
                    ScrollViewer.background Brushes.Transparent
                    ScrollViewer.verticalScrollBarVisibility ScrollBarVisibility.Auto
                    ScrollViewer.content (
                        match card with
                        | Some card -> Border.create [ Border.isHitTestVisible false; Border.child card ] :> IView
                        | None ->
                            TextBlock.create (Attrs.caption @ [
                                TextBlock.margin (Thickness(0.0, 4.0))
                                TextBlock.text "The note shows here as you type it."
                            ]))
                ])
        ]

    /// Files dropped on the compose box are uploaded as if pasted (`ClipboardMedia.attach`), and
    /// while files are dragged over it, it says they can be dropped (`FilesDragged`). Other things
    /// dragged, such as text, are refused. The drag events start at the control under the
    /// pointer, the text box's too, and bubble up to the compose box: it hears them even when a
    /// control under the pointer handled them.
    let private acceptFileDrops (composer: Border) dispatch =
        DragDrop.SetAllowDrop(composer, true)
        let hasFiles (e: DragEventArgs) = e.DataTransfer.Contains DataFormat.File
        let effectFor (e: DragEventArgs) = if hasFiles e then DragDropEffects.Copy else DragDropEffects.None
        let handle (routedEvent: Interactivity.RoutedEvent<DragEventArgs>) (react: DragEventArgs -> unit) =
            composer.AddHandler(routedEvent, System.EventHandler<DragEventArgs>(fun _ e -> react e), Interactivity.RoutingStrategies.Bubble, true)
        handle DragDrop.DragEnterEvent (fun e ->
            e.DragEffects <- effectFor e
            if hasFiles e then dispatch (FilesDragged true))
        handle DragDrop.DragOverEvent (fun e -> e.DragEffects <- effectFor e)
        // Also when the pointer goes from one control of the compose box to another: the next
        // control's DragEnter follows at once
        handle DragDrop.DragLeaveEvent (fun _ -> dispatch (FilesDragged false))
        handle DragDrop.DropEvent (fun e ->
            dispatch (FilesDragged false)
            e.DragEffects <- effectFor e
            if hasFiles e then
                e.Handled <- true
                match e.DataTransfer.TryGetFiles() with
                | NonNull files -> ClipboardMedia.attach files (MediaAdded >> dispatch) |> ignore
                | Null -> ())

    /// Over the compose box while files are dragged over it. It takes no pointer: the controls
    /// under it still receive the drop, and hand it to the compose box.
    let private dropHint (model: Model) : IView =
        Border.create [
            Border.isVisible model.DraggingFiles
            Border.isHitTestVisible false
            Border.cornerRadius Radius.medium
            Border.borderThickness (Thickness 2.0)
            Border.borderBrush Colors.primaryButton
            Border.background Colors.dropHintBackground
            Border.child (
                TextBlock.create [
                    TextBlock.text "Drop pictures or videos to upload them"
                    TextBlock.fontSize FontSizes.medium
                    TextBlock.horizontalAlignment HorizontalAlignment.Center
                    TextBlock.verticalAlignment VerticalAlignment.Center
                ])
        ]

    /// The button that chooses pictures or videos to upload in a file dialog (the desktop's own,
    /// through its file chooser portal on Linux). Uploads are signed with the account's secret key.
    let private attachButton (signing: Signing) dispatch : IView =
        Button.create [
            Button.dock Dock.Left
            Button.margin (Thickness(0.0, 0.0, 8.0, 0.0))
            Button.content "Attach"
            yield! Common.blockedBy (Common.needsSecretKey signing "upload files")
                "Upload pictures or videos from your disk. You can also paste them, or drop them on the compose box."
            Button.onClick (fun e ->
                match e.Source with
                | :? Visual as button ->
                    match TopLevel.GetTopLevel button with
                    | NonNull window -> ClipboardMedia.pick window.StorageProvider (MediaAdded >> dispatch) |> ignore
                    | Null -> ()
                | _ -> ())
        ]

    /// The bits of proof of work (NIP-13) the note being written gets: the account's, from
    /// Settings > Content, unless changed here for this note
    let private proofOfWorkChoice (model: Model) (defaultBits: int) (signing: Signing) dispatch : IView =
        StackPanel.create [
            StackPanel.dock Dock.Left
            StackPanel.orientation Orientation.Horizontal
            StackPanel.spacing 6.0
            StackPanel.margin (Thickness(8.0, 0.0, 0.0, 0.0))
            StackPanel.verticalAlignment VerticalAlignment.Center
            // The tooltip shows over the gap between the label and the box too
            StackPanel.background Brushes.Transparent
            ToolTip.tip $"Proof of work (NIP-13): the note's id starts with this many zero bits. Each bit doubles the time it takes to compute. 0 gives none. The account's is {defaultBits}, in its Settings > Publishing."
            StackPanel.children [
                TextBlock.create (Attrs.caption @ [
                    TextBlock.verticalAlignment VerticalAlignment.Center
                    TextBlock.text "PoW"
                ])
                Common.proofOfWorkInput
                    (model.ProofOfWork |> Option.defaultValue defaultBits)
                    (Signing.isReady signing)
                    (SetComposerProofOfWork >> dispatch)
            ]
        ]

    /// The events whose proof of work is being computed before they are published, each with
    /// a button that stops it
    let miningView (mining: Mining list) dispatch : IView =
        StackPanel.create [
            Grid.row 1
            StackPanel.spacing 6.0
            StackPanel.margin (Spacing.bottom 10.0)
            StackPanel.children [
                for work in mining ->
                    Border.create (Attrs.card @ [
                        Border.child (
                            DockPanel.create [
                                DockPanel.children [
                                    Button.create [
                                        Button.dock Dock.Right
                                        Button.margin (Thickness(10.0, 0.0, 0.0, 0.0))
                                        Button.content "Cancel"
                                        ToolTip.tip "Stops computing it: it is not published"
                                        Button.onClick (fun _ -> dispatch (CancelMining work.Id))
                                    ]
                                    StackPanel.create [
                                        StackPanel.spacing 6.0
                                        StackPanel.verticalAlignment VerticalAlignment.Center
                                        StackPanel.children [
                                            TextBlock.create (Attrs.caption @ Attrs.wrappedText @ [
                                                TextBlock.text $"{work.What}: computing its proof of work ({work.Bits} bits) before publishing it…"
                                            ])
                                            ProgressBar.create [ ProgressBar.isIndeterminate true ]
                                        ]
                                    ]
                                ]
                            ]
                        )
                    ])
            ]
        ]

    /// At the top of the compose box, whom it writes as: the account's picture and name, which a
    /// click changes for another account's, while there are several. One without its secret key
    /// is shown, disabled with the reason.
    let private composeAsChoice (store: DomainStore) (feed: Feed.Model) (model: Model) dispatch : IView =
        let accounts = feed.Accounts
        let pictureOf (account: Feed.AccountView) size =
            Pictures.profilePicture size (Some account.Key) (Feed.profileOf store feed account.Key) []
        let current = model.Account |> Option.bind (fun account -> Feed.accountView account feed)
        // A component keeps what it was made with: the accounts and the one chosen are its key
        let key =
            let named = accounts |> List.map (fun account -> $"{AuthorId.toHex account.Key}:{account.Name}:{account.Picture}:{account.Signing}")
            let editing = if model.Editing.IsSome then "editing:" else ""
            "compose-as:" + editing + String.concat "," (Option.toList (current |> Option.map (_.Key >> AuthorId.toHex)) @ named)
        Avalonia.FuncUI.Component.create (key, fun context ->
            let isOpen = context.useState false
            let label (account: Feed.AccountView) =
                StackPanel.create [
                    StackPanel.orientation Orientation.Horizontal
                    StackPanel.spacing 8.0
                    StackPanel.children [
                        pictureOf account 22.0
                        TextBlock.create (Attrs.ellipsisText @ [
                            TextBlock.verticalAlignment VerticalAlignment.Center
                            TextBlock.text account.Name
                        ])
                    ]
                ]
            DockPanel.create [
                DockPanel.dock Dock.Top
                DockPanel.margin (Spacing.bottom 8.0)
                DockPanel.children [
                    TextBlock.create (Attrs.caption @ [
                        TextBlock.dock Dock.Left
                        TextBlock.verticalAlignment VerticalAlignment.Center
                        TextBlock.margin (Thickness(0.0, 0.0, 8.0, 0.0))
                        TextBlock.text "As"
                    ])
                    Panel.create [
                        Panel.horizontalAlignment HorizontalAlignment.Left
                        Panel.children [
                            Button.create [
                                Button.padding (Thickness(6.0, 3.0))
                                // An article is published again as its author
                                Button.isEnabled (accounts.Length > 1 && model.Editing.IsNone)
                                ToolTip.tip (if model.Editing.IsSome then "The article is published again as its author." else "The account the note is published as. A click chooses another.")
                                Button.onClick (fun _ -> isOpen.Set true)
                                Button.content (
                                    StackPanel.create [
                                        StackPanel.orientation Orientation.Horizontal
                                        StackPanel.spacing 8.0
                                        StackPanel.children [
                                            match current with
                                            | Some account -> label account
                                            | None -> TextBlock.create [ TextBlock.text "No account" ]
                                            TextBlock.create (Attrs.caption @ [
                                                TextBlock.verticalAlignment VerticalAlignment.Center
                                                TextBlock.isVisible (accounts.Length > 1 && model.Editing.IsNone)
                                                TextBlock.text "▾"
                                            ])
                                        ]
                                    ])
                            ]
                            Popup.create [
                                Popup.isOpen isOpen.Current
                                Popup.onClosed (fun _ -> isOpen.Set false)
                                Popup.isLightDismissEnabled true
                                // Drawn in the window, as the mentions' list: a popup window of its
                                // own is placed by screen coordinates, which XWayland reports wrong
                                Popup.shouldUseOverlayLayer true
                                Popup.placement PlacementMode.BottomEdgeAlignedLeft
                                Popup.child (
                                    Border.create [
                                        Border.background Colors.popupBackground
                                        Border.borderBrush Colors.borderColor
                                        Border.borderThickness 1.0
                                        Border.cornerRadius Radius.medium
                                        Border.padding 6.0
                                        Border.child (
                                            StackPanel.create [
                                                StackPanel.spacing 2.0
                                                StackPanel.minWidth 220.0
                                                StackPanel.children [
                                                    for account in accounts ->
                                                        let chosen = current |> Option.exists (fun shown -> AuthorId.equals shown.Key account.Key)
                                                        Button.create [
                                                            Button.horizontalAlignment HorizontalAlignment.Stretch
                                                            Button.horizontalContentAlignment HorizontalAlignment.Left
                                                            Button.padding (Thickness(8.0, 4.0))
                                                            Button.background (if chosen then Colors.primaryButton else Brushes.Transparent :> IBrush)
                                                            yield! Common.blockedBy (Common.needsSecretKey account.Signing "publish notes") account.Name
                                                            Button.onClick (fun _ ->
                                                                isOpen.Set false
                                                                dispatch (ComposeAs account.Key))
                                                            Button.content (label account)
                                                        ]
                                                ]
                                            ])
                                    ])
                            ]
                        ]
                    ]
                ]
            ]) :> IView

    /// The compose box, writing as `account`. `feed` gives the profiles, the accounts and the
    /// notes it quotes, and draws the preview's card, whose messages go to `feedDispatch`.
    let composeAreaView (store: DomainStore) (feed: Feed.Model) (feedDispatch: Feed.Msg -> unit) (model: Model) (signing: Signing) (defaultProofOfWork: int) (account: AuthorId option) (writeRelaysOf: AuthorId -> string list) dispatch =
        let answer = answerName model.ReplyingTo
        let mentioned, picked = mentionChoices store feed model writeRelaysOf
        Border.create [
            Grid.row 0
            Border.name composerName
            Border.margin (Spacing.bottom 10.0)
            // No bottom padding: the resize bar is the bottom edge
            Border.padding (Thickness(10.0, 10.0, 10.0, 0.0))
            Border.cornerRadius Radius.medium
            Border.background Colors.cardBackground
            // In the color of the account it writes as, while there are several
            Border.borderThickness 2.0
            Border.borderBrush (
                match account with
                | Some account when feed.Accounts.Length > 1 -> Feed.colorIn feed.Accounts account
                | _ -> Brushes.Transparent)
            Border.init (fun composer -> acceptFileDrops composer dispatch)
            Border.child (
                // The compose box, and over it, while files are dragged over it, what they will do
                Panel.create [
                    Panel.children [
                        DockPanel.create [
                            DockPanel.children [
                                composeAsChoice store feed model dispatch
                                resizeBar dispatch
                                DockPanel.create [
                                    DockPanel.dock Dock.Bottom
                                    DockPanel.margin (Thickness(0.0, 10.0, 0.0, 0.0))
                                    DockPanel.children [
                                        attachButton signing dispatch
                                        Button.create [
                                            Button.dock Dock.Left
                                            Button.content (if model.Preview then "Hide preview" else "Preview")
                                            ToolTip.tip "How the note will look, as you type it"
                                            Button.onClick (fun _ -> dispatch ToggleComposerPreview)
                                        ]
                                        proofOfWorkChoice model defaultProofOfWork signing dispatch
                                        StackPanel.create [
                                            StackPanel.orientation Orientation.Horizontal
                                            StackPanel.horizontalAlignment HorizontalAlignment.Right
                                            StackPanel.children [
                                                Button.create [
                                                    Button.content "Cancel"
                                                    Button.margin (Thickness(0.0, 0.0, 10.0, 0.0))
                                                    Button.onClick (fun _ -> dispatch CancelCompose)
                                                ]
                                                Button.create (Attrs.primaryButton @ [
                                                    Button.content (if model.Editing.IsSome then "Publish edit" else $"Send {answer}")
                                                    // A file still uploading would be missing from the note
                                                    yield! Common.blockedUntil (Common.needsSecretKey signing "publish notes")
                                                        (model.Text.Trim().Length > 0 && not (isUploading model))
                                                        (if model.Editing.IsSome then "Sign its new version and publish it on your relays: it replaces the article" else "Sign it and publish it on your relays")
                                                    Button.onClick (fun _ -> dispatch SendNote)
                                                ])
                                            ]
                                        ]
                                    ]
                                ]
                                // Over the buttons, the note as it will look. Always there, hidden unless
                                // asked for: the text box after it keeps its place, and its caret.
                                composePreview store feed feedDispatch model account
                                // Under the text, the notes it quotes. Always there, hidden without any:
                                // the text box after it keeps its place, and its caret.
                                let quoted = quotedIn model.Text
                                StackPanel.create [
                                    StackPanel.dock Dock.Bottom
                                    StackPanel.spacing 4.0
                                    StackPanel.margin (Thickness(0.0, 6.0, 0.0, 0.0))
                                    StackPanel.isVisible (not quoted.IsEmpty)
                                    StackPanel.children [ for quote in quoted -> quotePreview store feed dispatch quote ]
                                ]
                                // The files pasted that are uploading, or were not uploaded. Always there too.
                                StackPanel.create [
                                    StackPanel.dock Dock.Bottom
                                    StackPanel.spacing 4.0
                                    StackPanel.margin (Thickness(0.0, 6.0, 0.0, 0.0))
                                    StackPanel.isVisible (not model.Uploads.IsEmpty)
                                    StackPanel.children [ for upload in model.Uploads -> uploadLine upload dispatch ]
                                ]
                                articleFields model.Editing dispatch
                                match model.ReplyingTo with
                                | Some parent -> replyBanner parent dispatch
                                | None -> ()
                                // As tall as the model says: the bar resizes it
                                Border.create [
                                    Border.name composerTextName
                                    Border.height model.Height
                                    Border.child (
                                        // The text, and the list of authors for the "@name" being typed (see
                                        // Mentions), which the popup shows under the "@"
                                        Panel.create [
                                            Panel.children [
                                                TextBox.create [
                                                    TextBox.acceptsReturn true
                                                    TextBox.textWrapping TextWrapping.Wrap
                                                    TextBox.verticalContentAlignment VerticalAlignment.Top
                                                    TextBox.placeHolderText (if model.Editing.IsSome then "Write your article, in Markdown..." elif model.ReplyingTo.IsSome then $"Write your {answer}..." else "Type your message here...")
                                                    TextBox.text model.Text
                                                    TextBox.onTextChanged (UpdateComposeText >> dispatch)
                                                    // What the keys act on while the list is shown
                                                    TextBox.tag (nonNull (box ({ Choices = List.map snd mentioned; Selected = picked } : Mentions.Menu)))
                                                    TextBox.init (fun textBox ->
                                                        // The compose box is created each time it opens: typing can start at once
                                                        textBox.Loaded.Add (fun _ -> textBox.Focus () |> ignore)
                                                        // The box pastes text only: a picture or video is uploaded, and its
                                                        // address added to the text
                                                        textBox.PastingFromClipboard.Add (fun e ->
                                                            match TopLevel.GetTopLevel textBox |> Option.ofObj |> Option.bind (fun top -> Option.ofObj top.Clipboard) with
                                                            | Some clipboard ->
                                                                e.Handled <- true
                                                                ClipboardMedia.paste clipboard textBox (MediaAdded >> dispatch) |> ignore
                                                            | None -> ())
                                                        Mentions.watch textBox (MentionTyped >> dispatch) (MoveMentionChoice >> dispatch) (fun () -> dispatch DismissMention))
                                                ]
                                                Popup.create [
                                                    Popup.isOpen (not mentioned.IsEmpty)
                                                    // Drawn in the window: a popup window of its own is placed by
                                                    // screen coordinates, which XWayland reports wrong, and was
                                                    // squeezed to a few pixels to fit the screen it thought it was in
                                                    Popup.shouldUseOverlayLayer true
                                                    // By the "@": Mentions.watch places its rectangle, and puts the
                                                    // list under or above it, as tall as the room there
                                                    Popup.placement PlacementMode.AnchorAndGravity
                                                    Popup.placementAnchor PopupAnchor.BottomLeft
                                                    Popup.placementGravity PopupGravity.BottomRight
                                                    // Kept in the window from side to side
                                                    Popup.placementConstraintAdjustment PopupPositionerConstraintAdjustment.SlideX
                                                    Popup.child (Mentions.listView (Feed.follows (Feed.actingAs (Feed.Actor.ofAccount model.Account) feed)) mentioned picked)
                                                ]
                                            ]
                                        ])
                                ]
                            ]
                        ]
                        dropHint model
                    ]
                ]
            )
        ]
