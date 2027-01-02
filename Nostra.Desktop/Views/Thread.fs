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
open Nostra.Desktop.Infrastructure
open Nostra.Desktop.Store
open Styles

/// A note shown alone, as a thread. Under it are its counts: replies, reposts, the sats it was
/// zapped and its reactions by emoji. Then tabs list its replies (as a tree, each reply's own
/// replies under it), zaps, reposts, reactions and the relays it was received from.
module Thread =

    type Tab =
        | RepliesTab
        | ZapsTab
        | RepostsTab
        | ReactionsTab
        | RelaysTab

    type Model = {
        Note: FeedEvent
        Tab: Tab
        // The relays Ndk received the note from
        SeenOn: string list
    }

    type Msg =
        | SelectTab of Tab
        | RelaysSeen of EventId * string list

    // Home closes the column the thread is in: the thread tells it nothing
    type ExternalMsg =
        | NoOp

    let init (note: FeedEvent) = { Note = note; Tab = RepliesTab; SeenOn = [] }

    let isShowing (note: EventId) (model: Model) =
        EventId.toBytes model.Note.Id = EventId.toBytes note

    let update (msg: Msg) (model: Model) : Model * ExternalMsg =
        match msg with
        | SelectTab tab ->
            { model with Tab = tab }, NoOp
        | RelaysSeen (note, relays) when isShowing note model ->
            { model with SeenOn = relays }, NoOp
        | RelaysSeen _ ->
            model, NoOp

    // ---- What the thread shows ----

    let private nameOf (profile: UserProfile option) (author: AuthorId) =
        profile
        |> Option.bind (fun p -> p.DisplayName |> Option.orElse p.Name)
        |> Option.filter (String.IsNullOrWhiteSpace >> not)
        |> Option.defaultWith (fun () -> (NostrService.formatAuthorId author)[..15] + "...")

    /// The people who reacted with an emoji, or with a custom emoji (NIP-30) and its picture
    type private ReactionGroup = { Emoji: string; Picture: string option; Names: string list }

    /// Everything the note at the top shows: its card, its counts and the tabs
    type private Focus = {
        Card: FeedRows.FeedRow
        Replies: int
        Reposts: int
        Zaps: int
        Sats: int64
        // The largest zaps, with who sent them
        // Each with who paid, and whether the account follows them (their picture has the badge)
        TopZaps: (Zap * UserProfile option * bool) list
        Reactions: ReactionGroup list
        ReactionCount: int
        Relays: int
        Tab: Tab
    }

    type private Row =
        // The note the shown one replies to, once it is loaded, with its author's name
        | Parent of (FeedEvent * string) option
        | Top of Focus
        | Reply of depth: int * FeedRows.FeedRow
        // Each with whether the account follows who did it (their picture has the badge), and
        // what its menu opens it with ("Open with")
        | ZapRow of Zap * UserProfile option * followed: bool * apps: ExternalApp list
        | RepostRow of NoteRepost * UserProfile option * followed: bool * apps: ExternalApp list
        | ReactionRow of Reaction * UserProfile option * followed: bool * pictures: PictureChoice * apps: ExternalApp list
        // A relay it came from, with its information document (NIP-11)
        | RelayRow of string * RelayDocument option
        | Notice of string

    let private keyOf (row: Row) =
        let hex (eventId: EventId) = Convert.ToHexString(EventId.toBytes eventId)
        match row with
        | Parent _ -> "parent"
        | Top _ -> "top"
        | Reply (_, card) -> $"reply-{card.Key}"
        | ZapRow (zap, _, _, _) -> $"zap-{hex zap.Id}"
        | RepostRow (repost, _, _, _) -> $"repost-{hex repost.Id}"
        | ReactionRow (reaction, _, _, _, _) -> $"reaction-{hex reaction.Id}"
        | RelayRow (relay, _) -> $"relay-{relay}"
        | Notice _ -> "notice"

    let private sameFocus (a: Focus) (b: Focus) =
        FeedRows.sameRow a.Card b.Card
        && { a with Card = b.Card; TopZaps = [] } = { b with TopZaps = [] }
        && a.TopZaps.Length = b.TopZaps.Length
        && List.forall2 (fun (zapA, senderA, followedA) (zapB, senderB, followedB) ->
            zapA = zapB && followedA = followedB && FeedRows.sameOption FeedRows.sameProfile senderA senderB) a.TopZaps b.TopZaps

    let private sameRow (a: Row) (b: Row) =
        let sameWho (x, profileX) (y, profileY) = x = y && FeedRows.sameOption FeedRows.sameProfile profileX profileY
        match a, b with
        | Parent x, Parent y -> FeedRows.sameOption (fun (noteX, nameX) (noteY, nameY) -> FeedRows.sameEvent noteX noteY && nameX = nameY) x y
        | Top x, Top y -> sameFocus x y
        | Reply (depthX, x), Reply (depthY, y) -> depthX = depthY && FeedRows.sameRow x y
        | ZapRow (x, px, fx, appsX), ZapRow (y, py, fy, appsY) -> sameWho (x, px) (y, py) && fx = fy && appsX = appsY
        | RepostRow (x, px, fx, appsX), RepostRow (y, py, fy, appsY) -> sameWho (x, px) (y, py) && fx = fy && appsX = appsY
        | ReactionRow (x, px, fx, picturesX, appsX), ReactionRow (y, py, fy, picturesY, appsY) ->
            sameWho (x, px) (y, py) && fx = fy && picturesX = picturesY && appsX = appsY
        | RelayRow (x, documentX), RelayRow (y, documentY) -> x = y && documentX = documentY
        | Notice x, Notice y -> x = y
        | _ -> false

    /// The relays the note came from: those Ndk knows, and those of the feed's copy of it
    let relaysOf (feed: Feed.Model) (model: Model) =
        let note = feed.EventCache |> Map.tryFind (EventId.toBytes model.Note.Id) |> Option.defaultValue model.Note
        model.SeenOn @ note.Relays |> List.filter (String.IsNullOrWhiteSpace >> not) |> List.distinct |> List.sort

    let private rows (store: DomainStore) (feed: Feed.Model) (model: Model) : Row list =
        // The cached copy has the author's name and every relay it came from
        let note = feed.EventCache |> Map.tryFind (EventId.toBytes model.Note.Id) |> Option.defaultValue model.Note
        let profileOf = Feed.profileOf store feed
        // Whether the account follows them: their picture has the badge
        let followed (author: AuthorId option) = author |> Option.exists (Feed.follows feed)
        let interactions = NoteInteractions.ofEvent note feed.Interactions
        let replies = Feed.replyTree feed 0 note
        let zaps = interactions.Zaps |> Map.values |> Seq.sortByDescending _.Sats |> List.ofSeq
        let reactions = interactions.Reactions |> Map.values |> Seq.sortByDescending _.CreatedAt |> List.ofSeq
        let reposts = interactions.Reposts |> Map.values |> Seq.sortByDescending _.CreatedAt |> List.ofSeq
        let relays = relaysOf feed model
        let parent =
            note.ReplyTo
            |> Option.bind (fun parent -> feed.EventCache |> Map.tryFind (EventId.toBytes parent))
            |> Option.map (fun parent -> parent, nameOf (profileOf parent.Author) parent.Author)
        let top =
            { Card = FeedRows.feedRow store feed note
              Replies = replies.Length
              Reposts = reposts.Length
              Zaps = zaps.Length
              Sats = NoteInteractions.totalSats interactions
              TopZaps = zaps |> List.truncate 3 |> List.map (fun zap -> zap, zap.Sender |> Option.bind profileOf, followed zap.Sender)
              Reactions =
                reactions
                |> List.groupBy (fun reaction -> NoteInteractions.emoji reaction, reaction.EmojiPicture)
                |> List.map (fun ((emoji, picture), group) ->
                    { Emoji = emoji; Picture = picture; Names = group |> List.map (fun reaction -> nameOf (profileOf reaction.Author) reaction.Author) })
                |> List.sortByDescending _.Names.Length
              ReactionCount = reactions.Length
              Relays = relays.Length
              Tab = model.Tab }
        let listed =
            match model.Tab with
            | RepliesTab ->
                replies |> List.map (fun (depth, reply) -> Reply (depth, FeedRows.feedRow store feed reply))
            | ZapsTab ->
                zaps |> List.map (fun zap -> ZapRow (zap, zap.Sender |> Option.bind profileOf, followed zap.Sender, feed.Applications))
            | RepostsTab ->
                reposts |> List.map (fun repost -> RepostRow (repost, profileOf repost.Author, followed (Some repost.Author), feed.Applications))
            | ReactionsTab ->
                reactions |> List.map (fun reaction ->
                    ReactionRow (reaction, profileOf reaction.Author, followed (Some reaction.Author), feed.Pictures.NotePictures, feed.Applications))
            | RelaysTab ->
                relays |> List.map (fun relay -> RelayRow (relay, DomainStore.relayDocument relay store))
        let empty =
            match model.Tab with
            | RepliesTab when note.Kind = Kind.Article -> "No comments yet."
            | RepliesTab -> "No replies yet."
            | ZapsTab -> "No zaps yet."
            | RepostsTab -> "No reposts yet."
            | ReactionsTab -> "No reactions yet."
            | RelaysTab -> "No relay has sent it yet: it was loaded from this computer. The relays are being asked for it."
        [ if note.ReplyTo.IsSome then Parent parent
          Top top
          yield! (if listed.IsEmpty then [ Notice empty ] else listed) ]

    // ---- Drawing ----

    // Zaps can be anonymous: they have no sender
    let private whoName (author: AuthorId option) (profile: UserProfile option) =
        author |> Option.map (nameOf profile) |> Option.defaultValue "Anonymous"

    /// A picture, which opens its author's page when clicked, with the badge when the account follows
    /// them (`followed`)
    let private avatar feedDispatch (followed: bool) (size: float) (author: AuthorId option) (profile: UserProfile option) =
        let opensPage =
            match author with
            | Some author -> Common.opensPage (AuthorId.toHex author) (fun opening -> feedDispatch (Feed.placed opening (Feed.ViewAuthor author)))
            | None -> []
        Pictures.profilePicture size author profile (opensPage @ [ Border.verticalAlignment VerticalAlignment.Center ])
        |> Common.withFollowBadge followed size

    let private sats (amount: int64) = amount.ToString("N0")

    let private chip (content: IView) (tip: string option) =
        Border.create [
            Border.padding (Thickness(8.0, 3.0))
            Border.cornerRadius (CornerRadius 12.0)
            Border.background Colors.cardBackgroundAlt
            Border.borderBrush Colors.borderColor
            Border.borderThickness 1.0
            match tip with
            | Some tip -> ToolTip.tip tip
            | None -> ()
            Border.child content
        ]

    // A count beside the icon of the feed's button for it (`NoteActions.replyIcon`, `NoteActions.repostIcon`)
    let private countContent (geometry: Lazy<Geometry>) (count: int) : IView =
        StackPanel.create [
            StackPanel.orientation Orientation.Horizontal
            StackPanel.spacing 5.0
            StackPanel.children [
                NoteActions.icon geometry Colors.muted 16.0 false
                TextBlock.create (Attrs.caption @ [
                    TextBlock.verticalAlignment VerticalAlignment.Center
                    TextBlock.text (string count)
                ])
            ]
        ]

    // The count of the note's replies or reposts, which acts as the feed's button of that icon:
    // disabled, with the reason, without the account's secret key (`action` completes "it cannot ...")
    let private countButton (geometry: Lazy<Geometry>) (count: int) (tip: string) (acting: AuthorId option) (signing: Signing) (action: string) (msg: AuthorId -> Feed.Msg) feedDispatch =
        let blocked = Common.needsSecretKey signing action
        Button.create [
            Button.content (countContent geometry count)
            Button.padding (Thickness(8.0, 4.0))
            yield! Common.iconButton blocked
            yield! Common.blockedBy blocked tip
            // The handler is kept from the first render unless told: the note may act as another account
            Button.onClick ((fun _ -> acting |> Option.iter (msg >> feedDispatch)), SubPatchOptions.OnChangeOf (acting |> Option.map AuthorId.toHex |> Option.defaultValue ""))
        ]

    // The feed's Quote button, which has no count: quotes are not counted
    let private quoteButton (acting: AuthorId option) (signing: Signing) (note: FeedEvent) feedDispatch =
        let blocked = Common.needsSecretKey signing "quote"
        Button.create [
            Button.content (NoteActions.icon NoteActions.quoteIcon Colors.muted 16.0 true)
            Button.padding (Thickness(8.0, 4.0))
            Button.verticalAlignment VerticalAlignment.Center
            yield! Common.iconButton blocked
            yield! Common.blockedBy blocked "Quote"
            Button.onClick (
                (fun _ -> acting |> Option.iter (fun account -> feedDispatch (Feed.QuoteRequested (account, note)))),
                SubPatchOptions.OnChangeOf (acting |> Option.map AuthorId.toHex |> Option.defaultValue ""))
        ]

    // An article of the account's takes a new version (NIP-23), as the card's pencil gives it
    let private editButton (acting: AuthorId option) (signing: Signing) (note: FeedEvent) feedDispatch =
        let blocked = Common.needsSecretKey signing "edit"
        Button.create [
            Button.content (NoteActions.icon NoteActions.editIcon Colors.muted 16.0 false)
            Button.padding (Thickness(8.0, 4.0))
            Button.verticalAlignment VerticalAlignment.Center
            yield! Common.iconButton blocked
            yield! Common.blockedBy blocked "Edit"
            Button.onClick (
                (fun _ -> acting |> Option.iter (fun account -> feedDispatch (Feed.EditRequested (account, note)))),
                SubPatchOptions.OnChangeOf (acting |> Option.map AuthorId.toHex |> Option.defaultValue ""))
        ]

    // The same count, for a note that takes no reply or repost here
    let private countLabel (geometry: Lazy<Geometry>) (count: int) =
        Border.create [
            Border.padding (Thickness(8.0, 4.0))
            Border.verticalAlignment VerticalAlignment.Center
            Border.child (countContent geometry count)
        ]

    let private mutedText (text: string) =
        TextBlock.create (Attrs.caption @ [
            TextBlock.verticalAlignment VerticalAlignment.Center
            TextBlock.text text
        ])

    /// Under the note: its largest zaps, then its counts, its react button and its reactions by
    /// emoji, each emoji with the names of who reacted with it on hover. A click on an emoji
    /// reacts with it, or takes back the account's reaction when it is that emoji.
    let private statsBar (focus: Focus) feedDispatch =
        let note = focus.Card.Event
        let yours = FeedRows.yourReactionTo focus.Card note
        let yourEmoji = yours |> Option.map NoteInteractions.emoji
        let yourPicture = yours |> Option.bind _.EmojiPicture
        let pictures = focus.Card.Pictures.NotePictures
        let canReact = Feed.acceptsActions note && Signing.isReady focus.Card.Signing
        StackPanel.create [
            StackPanel.spacing 6.0
            StackPanel.margin (Spacing.top 4.0)
            StackPanel.children [
                if not focus.TopZaps.IsEmpty then
                    WrapPanel.create [
                        WrapPanel.children [
                            for zap, sender, senderFollowed in focus.TopZaps do
                                let who = whoName zap.Sender sender
                                let tip = if String.IsNullOrWhiteSpace zap.Comment then who else $"{who}: {zap.Comment}"
                                Border.create [
                                    Border.margin (Thickness(0.0, 0.0, 6.0, 0.0))
                                    Border.child (
                                        chip (
                                            StackPanel.create [
                                                StackPanel.orientation Orientation.Horizontal
                                                StackPanel.spacing 6.0
                                                StackPanel.children [
                                                    TextBlock.create [
                                                        TextBlock.verticalAlignment VerticalAlignment.Center
                                                        TextBlock.text $"⚡ {sats zap.Sats}"
                                                    ]
                                                    avatar feedDispatch senderFollowed 18.0 zap.Sender sender
                                                ]
                                            ]) (Some tip)
                                    )
                                ]
                        ]
                    ]
                // The bookmark on the right, as under the feed's notes. The page is made again for
                // each note, so whether it is there never changes.
                DockPanel.create [
                    DockPanel.children [
                        if Feed.acceptsBookmark note then
                            Border.create [
                                Border.dock Dock.Right
                                Border.verticalAlignment VerticalAlignment.Top
                                Border.child (NoteActions.bookmarkButton focus.Card note feedDispatch)
                            ]
                        WrapPanel.create [
                            WrapPanel.children [
                                let canAct = Feed.acceptsActions note
                                let replying = Feed.replyName note
                                if canAct then countButton NoteActions.replyIcon focus.Replies replying focus.Card.Acting focus.Card.Signing (replying.ToLowerInvariant()) (fun account -> Feed.ReplyRequested (account, note)) feedDispatch
                                else countLabel NoteActions.replyIcon focus.Replies
                                if Feed.acceptsReposts note then countButton NoteActions.repostIcon focus.Reposts "Repost" focus.Card.Acting focus.Card.Signing "repost" (fun account -> Feed.RepostRequested (account, note)) feedDispatch
                                else countLabel NoteActions.repostIcon focus.Reposts
                                if Feed.acceptsReposts note then quoteButton focus.Card.Acting focus.Card.Signing note feedDispatch
                                if canAct then NoteActions.reactButton focus.Card.Acting note yours focus.Card.Signing pictures feedDispatch
                                // The sats it was zapped, beside the zap button where it takes one
                                if canAct then
                                    NoteActions.zapButton focus.Card.Acting note (FeedRows.authorOf focus.Card note) focus.Card.ZapAmounts focus.Card.Signing feedDispatch
                                TextBlock.create (Attrs.caption @ [
                                    TextBlock.verticalAlignment VerticalAlignment.Center
                                    TextBlock.margin (Thickness((if canAct then 0.0 else 8.0), 0.0, 8.0, 0.0))
                                    TextBlock.text (if canAct then sats focus.Sats else $"⚡ {sats focus.Sats}")
                                ])
                                if focus.Card.Acting |> Option.exists (fun account -> Feed.acceptsEdit account note) then
                                    editButton focus.Card.Acting focus.Card.Signing note feedDispatch
                                if not focus.Reactions.IsEmpty then
                                    Border.create [
                                        Border.width 1.0
                                        Border.height 18.0
                                        Border.margin (Thickness(6.0, 0.0, 10.0, 0.0))
                                        Border.verticalAlignment VerticalAlignment.Center
                                        Border.background Colors.borderColor
                                    ]
                                for group in focus.Reactions do
                                    let isYours = yourEmoji = Some group.Emoji && yourPicture = group.Picture
                                    let names = String.Join("\n", group.Names)
                                    let tip =
                                        // Said as the react button says it
                                        match Common.needsSecretKey focus.Card.Signing "react" with
                                        | Some reason when canAct -> names + "\n\n" + reason
                                        | _ when not canReact -> names
                                        | _ when isYours -> $"{names}\n\nClick to take your reaction back."
                                        | _ -> $"{names}\n\nClick to react with {group.Emoji}."
                                    // The emoji font draws emojis wider than they measure: the count goes
                                    // in its own text, and groups are spaced well apart, so a count stays
                                    // with its emoji
                                    chip (
                                        StackPanel.create [
                                            StackPanel.orientation Orientation.Horizontal
                                            StackPanel.spacing 6.0
                                            StackPanel.children [
                                                Common.reactionGlyph pictures 14.0 group.Emoji group.Picture
                                                if group.Names.Length > 1 then
                                                    TextBlock.create [
                                                        TextBlock.verticalAlignment VerticalAlignment.Center
                                                        TextBlock.text (string group.Names.Length)
                                                    ]
                                            ]
                                        ]) (Some tip)
                                    |> fun reactionChip ->
                                        Border.create ([
                                            Border.margin (Thickness(0.0, 0.0, 6.0, 0.0))
                                            // The account's own reaction is ringed
                                            Border.cornerRadius (CornerRadius 14.0)
                                            Border.borderThickness 1.5
                                            Border.borderBrush (if isYours then Colors.primaryButton else Brushes.Transparent :> IBrush)
                                            Border.child reactionChip ]
                                            @ (if canReact then
                                                Common.opensOnClick $"{EventId.toHex note.Id}:{group.Emoji}:{group.Picture}:{focus.Card.Acting |> Option.map AuthorId.toHex}" (fun () ->
                                                    focus.Card.Acting |> Option.iter (fun account ->
                                                        feedDispatch (Feed.ReactRequested (account, note, NoteInteractions.contentOf group.Emoji, group.Picture))))
                                               else []))
                            ]
                        ]
                    ]
                ]
            ]
        ]

    let private tabs (focus: Focus) dispatch =
        let tab (tab: Tab) (label: string) = Common.tab (focus.Tab = tab) label 0 "" (fun () -> dispatch (SelectTab tab))
        // An article is commented on
        let replies = if focus.Card.Event.Kind = Kind.Article then "Comments" else "Replies"
        Common.tabBar [ WrapPanel.margin (Thickness(0.0, 4.0, 0.0, 3.0)) ] [
            tab RepliesTab $"{replies} ({focus.Replies})"
            tab ZapsTab $"Zaps ({focus.Zaps})"
            tab RepostsTab $"Reposts ({focus.Reposts})"
            tab ReactionsTab $"Reactions ({focus.ReactionCount})"
            tab RelaysTab $"Relays ({focus.Relays})"
        ]

    // A person in a list: their picture and name, then what they did, and the Info of its event.
    // `code` names the event for the applications of its menu ("Open with").
    let private personRow feedDispatch (apps: ExternalApp list) (code: string) (event: EventId) (author: AuthorId option) (profile: UserProfile option) (followed: bool) (what: IView list) (date: DateTime) =
        Border.create (Attrs.feedEvent @ [
            Border.margin (Thickness(0.0, 3.0))
            Border.contextMenu (OpenWith.openWithMenu apps code)
            Border.child (
                DockPanel.create [
                    DockPanel.children [
                        Button.create [
                            Button.dock Dock.Right
                            Button.margin (Thickness(10.0, 0.0, 0.0, 0.0))
                            Button.verticalAlignment VerticalAlignment.Center
                            Button.content "Info"
                            yield! Common.buttonOpens (EventId.toHex event) (fun opening -> feedDispatch (Feed.placed opening (Feed.InspectEvent event)))
                        ]
                        TextBlock.create (Attrs.tinyText @ [
                            TextBlock.dock Dock.Right
                            TextBlock.verticalAlignment VerticalAlignment.Center
                            TextBlock.text (date.ToString("MMM dd, HH:mm"))
                        ])
                        StackPanel.create [
                            StackPanel.orientation Orientation.Horizontal
                            StackPanel.spacing 10.0
                            StackPanel.children [
                                avatar feedDispatch followed 28.0 author profile
                                TextBlock.create [
                                    TextBlock.verticalAlignment VerticalAlignment.Center
                                    TextBlock.fontWeight FontWeight.SemiBold
                                    TextBlock.text (whoName author profile)
                                ]
                                yield! what
                            ]
                        ]
                    ]
                ]
            )
        ])

    // Replies deeper than this are drawn at this depth
    let private maxIndent = 6

    let private rowContent feedDispatch dispatch (row: Row) : IView =
        match row with
        | Parent parent ->
            let label =
                match parent with
                | Some (note, name) ->
                    let excerpt = note.Content.ReplaceLineEndings " "
                    let excerpt = if excerpt.Length > 80 then excerpt.Substring(0, 77) + "..." else excerpt
                    $"↑ Replying to {name}: {excerpt}"
                | None -> "↑ Replying to a note that has not arrived yet"
            Button.create [
                Button.content (TextBlock.create (Attrs.ellipsisText @ [ TextBlock.text label ]))
                Button.horizontalAlignment HorizontalAlignment.Stretch
                Button.horizontalContentAlignment HorizontalAlignment.Left
                Button.background Brushes.Transparent
                Button.foreground Colors.muted
                Button.isEnabled parent.IsSome
                // Drawn before the parent arrives, the button would keep a handler that has none
                yield! Common.buttonOpens
                    (parent |> Option.map (fun (note, _) -> Convert.ToHexString(EventId.toBytes note.Id)) |> Option.defaultValue "")
                    (fun opening -> parent |> Option.iter (fun (note, _) -> feedDispatch (Feed.placed opening (Feed.ViewThread note))))
            ]
        | Top focus ->
            StackPanel.create [
                StackPanel.children [
                    // The shown note is marked by a bar along its left side
                    Border.create [
                        Border.borderBrush Colors.primaryButton
                        Border.borderThickness (Thickness(3.0, 0.0, 0.0, 0.0))
                        Border.padding (Thickness(6.0, 0.0, 0.0, 0.0))
                        Border.child (NoteCard.noteCard feedDispatch focus.Card 0 focus.Card.Author (Some (statsBar focus feedDispatch)) focus.Card.Event)
                    ]
                    tabs focus dispatch
                ]
            ]
        | Reply (depth, card) ->
            Border.create [
                Border.margin (Thickness(float (min depth maxIndent) * 22.0, 0.0, 0.0, 0.0))
                Border.borderBrush Colors.borderColor
                Border.borderThickness (Thickness(2.0, 0.0, 0.0, 0.0))
                Border.padding (Thickness(8.0, 0.0, 0.0, 0.0))
                Border.child (NoteCard.noteCard feedDispatch card 0 card.Author None card.Event)
            ]
        | ZapRow (zap, sender, followed, apps) ->
            // A zap receipt is signed by the recipient's wallet service, not by who paid
            let code = Shareable.codeFor zap.Id Kind.ZapReceipt None (fun () -> "") []
            personRow feedDispatch apps code zap.Id zap.Sender sender followed [
                TextBlock.create [
                    TextBlock.verticalAlignment VerticalAlignment.Center
                    TextBlock.text $"⚡ {sats zap.Sats}"
                ]
                if not (String.IsNullOrWhiteSpace zap.Comment) then
                    TextBlock.create (Attrs.caption @ Attrs.ellipsisText @ [
                        TextBlock.verticalAlignment VerticalAlignment.Center
                        TextBlock.maxWidth 360.0
                        TextBlock.text zap.Comment
                    ])
            ] zap.CreatedAt
        | RepostRow (repost, profile, followed, apps) ->
            let code = Shareable.codeFor repost.Id Kind.Repost (Some repost.Author) (fun () -> "") []
            personRow feedDispatch apps code repost.Id (Some repost.Author) profile followed [ mutedText "reposted" ] repost.CreatedAt
        | ReactionRow (reaction, profile, followed, pictures, apps) ->
            let code = Shareable.codeFor reaction.Id Kind.Reaction (Some reaction.Author) (fun () -> "") []
            personRow feedDispatch apps code reaction.Id (Some reaction.Author) profile followed [
                Common.reactionGlyph pictures 14.0 (NoteInteractions.emoji reaction) reaction.EmojiPicture
            ] reaction.CreatedAt
        | RelayRow (relay, document) ->
            Border.create (Attrs.feedEvent @ [
                Border.margin (Thickness(0.0, 3.0))
                Border.child (Common.relayRow relay document (fun opening -> feedDispatch (Feed.placed opening (Feed.ViewRelay relay))) [])
            ])
        | Notice text ->
            TextBlock.create (Attrs.caption @ Attrs.wrappedText @ [
                TextBlock.margin (Thickness(4.0, 8.0))
                TextBlock.text text
            ])

    // The list draws its rows as one kind of control
    let private rowView feedDispatch dispatch (row: Row) =
        Border.create [ Border.child (rowContent feedDispatch dispatch row) ]

    /// The thread, in a column of Home's, which `frame` closes, maximizes and takes back to the
    /// page it showed before. Its cards send the feed's messages.
    let view (store: DomainStore) (feed: Feed.Model) (model: Model) (frame: Common.ColumnFrame) feedDispatch dispatch =
        DockPanel.create [
            DockPanel.children [
                Common.columnHeader "Thread" [] frame
                // A new list for each note, which starts at the top
                ScrollViewer.create [
                    ScrollViewer.verticalScrollBarVisibility ScrollBarVisibility.Auto
                    ScrollViewer.content (VirtualList.create keyOf sameRow (rowView feedDispatch dispatch) (rows store feed model))
                ]
                |> View.withKey (Convert.ToHexString(EventId.toBytes model.Note.Id))
            ]
        ]
