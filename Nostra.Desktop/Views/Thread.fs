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
        // The notes shown before this one, the last first: Back goes to them
        History: FeedEvent list
        Tab: Tab
        // The relays Ndk received the note from
        SeenOn: string list
    }

    type Msg =
        | SelectTab of Tab
        | Back
        | RelaysSeen of EventId * string list

    type ExternalMsg =
        | NoOp
        | Close

    let init (note: FeedEvent) = { Note = note; History = []; Tab = RepliesTab; SeenOn = [] }

    let isShowing (note: EventId) (model: Model) =
        EventId.toBytes model.Note.Id = EventId.toBytes note

    /// Shows another note, keeping the one shown to come back to
    let show (note: FeedEvent) (model: Model) =
        { init note with History = model.Note :: model.History }

    let update (msg: Msg) (model: Model) : Model * ExternalMsg =
        match msg with
        | SelectTab tab ->
            { model with Tab = tab }, NoOp
        | Back ->
            match model.History with
            | previous :: earlier -> { init previous with History = earlier }, NoOp
            | [] -> model, Close
        | RelaysSeen (note, relays) when isShowing note model ->
            { model with SeenOn = relays }, NoOp
        | RelaysSeen _ ->
            model, NoOp

    // ---- What the thread shows ----

    // The replies under a note, depth first, each reply's own replies under it, oldest first.
    // Event ids are hashes of their content, so replies cannot form a cycle; the depth is
    // bounded all the same.
    // An article's replies are the comments on any of its versions
    let rec private replyTree (feed: Feed.Model) (depth: int) (note: FeedEvent) : (int * FeedEvent) list =
        if depth > 64 then []
        else
            (NoteInteractions.ofEvent note feed.Interactions).Replies
            |> Set.toList
            |> List.choose (fun key -> feed.EventCache |> Map.tryFind key)
            // A muted reply is hidden, and the replies under it with it
            |> List.filter (Feed.isMuted feed >> not)
            |> List.sortBy _.CreatedAt
            |> List.collect (fun reply -> (depth, reply) :: replyTree feed (depth + 1) reply)

    let private nameOf (profile: UserProfile option) (author: AuthorId) =
        profile
        |> Option.bind (fun p -> p.DisplayName |> Option.orElse p.Name)
        |> Option.filter (String.IsNullOrWhiteSpace >> not)
        |> Option.defaultWith (fun () -> (NostrService.formatAuthorId author)[..15] + "...")

    /// The people who reacted with an emoji, or with a custom emoji (NIP-30) and its picture
    type private ReactionGroup = { Emoji: string; Picture: string option; Names: string list }

    /// Everything the note at the top shows: its card, its counts and the tabs
    type private Focus = {
        Card: Feed.FeedRow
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
        | Reply of depth: int * Feed.FeedRow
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
        Feed.sameRow a.Card b.Card
        && { a with Card = b.Card; TopZaps = [] } = { b with TopZaps = [] }
        && a.TopZaps.Length = b.TopZaps.Length
        && List.forall2 (fun (zapA, senderA, followedA) (zapB, senderB, followedB) ->
            zapA = zapB && followedA = followedB && Feed.sameOption Feed.sameProfile senderA senderB) a.TopZaps b.TopZaps

    let private sameRow (a: Row) (b: Row) =
        let sameWho (x, profileX) (y, profileY) = x = y && Feed.sameOption Feed.sameProfile profileX profileY
        match a, b with
        | Parent x, Parent y -> Feed.sameOption (fun (noteX, nameX) (noteY, nameY) -> Feed.sameEvent noteX noteY && nameX = nameY) x y
        | Top x, Top y -> sameFocus x y
        | Reply (depthX, x), Reply (depthY, y) -> depthX = depthY && Feed.sameRow x y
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
        let replies = replyTree feed 0 note
        let zaps = interactions.Zaps |> Map.values |> Seq.sortByDescending _.Sats |> List.ofSeq
        let reactions = interactions.Reactions |> Map.values |> Seq.sortByDescending _.CreatedAt |> List.ofSeq
        let reposts = interactions.Reposts |> Map.values |> Seq.sortByDescending _.CreatedAt |> List.ofSeq
        let relays = relaysOf feed model
        let parent =
            note.ReplyTo
            |> Option.bind (fun parent -> feed.EventCache |> Map.tryFind (EventId.toBytes parent))
            |> Option.map (fun parent -> parent, nameOf (profileOf parent.Author) parent.Author)
        let top =
            { Card = Feed.feedRow store feed note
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
                replies |> List.map (fun (depth, reply) -> Reply (depth, Feed.feedRow store feed reply))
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
        let hasPicture = profile |> Option.exists (fun p -> p.PictureData.IsSome || p.Picture.IsSome)
        let opensPage =
            match author with
            | Some author -> Common.opensOnClick (AuthorId.toHex author) (fun () -> feedDispatch (Feed.ViewAuthor author))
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
                        // The name's initial, as in the feed; "?" until the profile is known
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

    // A count beside the icon of the feed's button for it (`Feed.replyIcon`, `Feed.repostIcon`)
    let private countContent (geometry: Lazy<Geometry>) (count: int) : IView =
        StackPanel.create [
            StackPanel.orientation Orientation.Horizontal
            StackPanel.spacing 5.0
            StackPanel.children [
                Feed.icon geometry Colors.muted 16.0 false
                TextBlock.create (Attrs.caption @ [
                    TextBlock.verticalAlignment VerticalAlignment.Center
                    TextBlock.text (string count)
                ])
            ]
        ]

    // The count of the note's replies or reposts, which acts as the feed's button of that icon:
    // disabled, with the reason, without the account's secret key (`action` completes "it cannot ...")
    let private countButton (geometry: Lazy<Geometry>) (count: int) (tip: string) (canPublish: bool) (action: string) (msg: Feed.Msg) feedDispatch =
        let blocked = Common.needsSecretKey canPublish action
        Button.create [
            Button.content (countContent geometry count)
            Button.padding (Thickness(8.0, 4.0))
            yield! Common.iconButton blocked
            yield! Common.blockedBy blocked tip
            Button.onClick (fun _ -> feedDispatch msg)
        ]

    // The feed's Quote button, which has no count: quotes are not counted
    let private quoteButton (canPublish: bool) (note: FeedEvent) feedDispatch =
        let blocked = Common.needsSecretKey canPublish "quote"
        Button.create [
            Button.content (Feed.icon Feed.quoteIcon Colors.muted 16.0 true)
            Button.padding (Thickness(8.0, 4.0))
            Button.verticalAlignment VerticalAlignment.Center
            yield! Common.iconButton blocked
            yield! Common.blockedBy blocked "Quote"
            Button.onClick (fun _ -> feedDispatch (Feed.QuoteRequested note))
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
        let yours = focus.Card.YourReaction
        let yourEmoji = yours |> Option.map NoteInteractions.emoji
        let yourPicture = yours |> Option.bind _.EmojiPicture
        let pictures = focus.Card.Pictures.NotePictures
        let canReact = Feed.acceptsActions note && focus.Card.CanPublish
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
                                Border.child (Feed.bookmarkButton focus.Card note feedDispatch)
                            ]
                        WrapPanel.create [
                            WrapPanel.children [
                                let canAct = Feed.acceptsActions note
                                let replying = Feed.replyName note
                                if canAct then countButton Feed.replyIcon focus.Replies replying focus.Card.CanPublish (replying.ToLowerInvariant()) (Feed.ReplyRequested note) feedDispatch
                                else countLabel Feed.replyIcon focus.Replies
                                if Feed.acceptsReposts note then countButton Feed.repostIcon focus.Reposts "Repost" focus.Card.CanPublish "repost" (Feed.RepostRequested note) feedDispatch
                                else countLabel Feed.repostIcon focus.Reposts
                                if Feed.acceptsReposts note then quoteButton focus.Card.CanPublish note feedDispatch
                                if canAct then Feed.reactButton note yours focus.Card.CanPublish pictures feedDispatch
                                TextBlock.create (Attrs.caption @ [
                                    TextBlock.verticalAlignment VerticalAlignment.Center
                                    TextBlock.margin (Thickness(8.0, 0.0))
                                    TextBlock.text $"⚡ {sats focus.Sats}"
                                ])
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
                                        if canAct && not focus.Card.CanPublish then names + "\n\n" + Common.noSecretKey "react"
                                        elif not canReact then names
                                        elif isYours then $"{names}\n\nClick to take your reaction back."
                                        else $"{names}\n\nClick to react with {group.Emoji}."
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
                                                Common.opensOnClick $"{EventId.toHex note.Id}:{group.Emoji}:{group.Picture}" (fun () ->
                                                    feedDispatch (Feed.ReactRequested (note, NoteInteractions.contentOf group.Emoji, group.Picture)))
                                               else []))
                            ]
                        ]
                    ]
                ]
            ]
        ]

    let private tabs (focus: Focus) dispatch =
        let tab (tab: Tab) (label: string) =
            let selected = focus.Tab = tab
            Button.create [
                Button.content label
                Button.padding (Thickness(14.0, 5.0))
                Button.margin (Thickness(0.0, 0.0, 6.0, 0.0))
                Button.cornerRadius (CornerRadius 14.0)
                Button.fontWeight (if selected then FontWeight.SemiBold else FontWeight.Normal)
                Button.background (if selected then Colors.primaryButton else Brushes.Transparent :> IBrush)
                Button.foreground (if selected then Colors.buttonText else Colors.normalText)
                Button.onClick (fun _ -> dispatch (SelectTab tab))
            ]
        // An article is commented on
        let replies = if focus.Card.Event.Kind = Kind.Article then "Comments" else "Replies"
        WrapPanel.create [
            WrapPanel.margin (Thickness(0.0, 4.0, 0.0, 8.0))
            WrapPanel.children [
                tab RepliesTab $"{replies} ({focus.Replies})"
                tab ZapsTab $"Zaps ({focus.Zaps})"
                tab RepostsTab $"Reposts ({focus.Reposts})"
                tab ReactionsTab $"Reactions ({focus.ReactionCount})"
                tab RelaysTab $"Relays ({focus.Relays})"
            ]
        ]

    // A person in a list: their picture and name, then what they did, and the Info of its event.
    // `code` names the event for the applications of its menu ("Open with").
    let private personRow feedDispatch (apps: ExternalApp list) (code: string) (event: EventId) (author: AuthorId option) (profile: UserProfile option) (followed: bool) (what: IView list) (date: DateTime) =
        Border.create (Attrs.feedEvent @ [
            Border.margin (Thickness(0.0, 3.0))
            Border.contextMenu (Feed.openWithMenu apps code)
            Border.child (
                DockPanel.create [
                    DockPanel.children [
                        Button.create [
                            Button.dock Dock.Right
                            Button.margin (Thickness(10.0, 0.0, 0.0, 0.0))
                            Button.verticalAlignment VerticalAlignment.Center
                            Button.content "Info"
                            Button.onClick (fun _ -> feedDispatch (Feed.InspectEvent event))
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
                Button.onClick (
                    (fun _ -> parent |> Option.iter (fun (note, _) -> feedDispatch (Feed.ViewThread note))),
                    SubPatchOptions.OnChangeOf (parent |> Option.map (fun (note, _) -> Convert.ToHexString(EventId.toBytes note.Id))))
            ]
        | Top focus ->
            StackPanel.create [
                StackPanel.children [
                    // The shown note is marked by a bar along its left side
                    Border.create [
                        Border.borderBrush Colors.primaryButton
                        Border.borderThickness (Thickness(3.0, 0.0, 0.0, 0.0))
                        Border.padding (Thickness(6.0, 0.0, 0.0, 0.0))
                        Border.child (Feed.noteCard feedDispatch focus.Card 0 focus.Card.Author (Some (statsBar focus feedDispatch)) focus.Card.Event)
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
                Border.child (Feed.noteCard feedDispatch card 0 card.Author None card.Event)
            ]
        | ZapRow (zap, sender, followed, apps) ->
            // A zap receipt is signed by the recipient's wallet service, not by who paid
            let code = NostrService.codeFor zap.Id Kind.ZapReceipt None (fun () -> "") []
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
            let code = NostrService.codeFor repost.Id Kind.Repost (Some repost.Author) (fun () -> "") []
            personRow feedDispatch apps code repost.Id (Some repost.Author) profile followed [ mutedText "reposted" ] repost.CreatedAt
        | ReactionRow (reaction, profile, followed, pictures, apps) ->
            let code = NostrService.codeFor reaction.Id Kind.Reaction (Some reaction.Author) (fun () -> "") []
            personRow feedDispatch apps code reaction.Id (Some reaction.Author) profile followed [
                Common.reactionGlyph pictures 14.0 (NoteInteractions.emoji reaction) reaction.EmojiPicture
            ] reaction.CreatedAt
        | RelayRow (relay, document) ->
            Border.create (Attrs.feedEvent @ [
                Border.margin (Thickness(0.0, 3.0))
                Border.child (Common.relayRow relay document (fun () -> feedDispatch (Feed.ViewRelay relay)) [])
            ])
        | Notice text ->
            TextBlock.create (Attrs.caption @ Attrs.wrappedText @ [
                TextBlock.margin (Thickness(4.0, 8.0))
                TextBlock.text text
            ])

    // The list draws its rows as one kind of control
    let private rowView feedDispatch dispatch (row: Row) =
        Border.create [ Border.child (rowContent feedDispatch dispatch row) ]

    let private header dispatch =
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
                    TextBlock.text "Thread"
                ])
            ]
        ]

    /// The thread. Its cards' context menus send the feed's messages.
    let view (store: DomainStore) (feed: Feed.Model) (model: Model) feedDispatch dispatch =
        DockPanel.create [
            DockPanel.children [
                header dispatch
                // A new list for each note, which starts at the top
                ScrollViewer.create [
                    ScrollViewer.verticalScrollBarVisibility ScrollBarVisibility.Auto
                    ScrollViewer.content (VirtualList.create keyOf sameRow (rowView feedDispatch dispatch) (rows store feed model))
                ]
                |> View.withKey (Convert.ToHexString(EventId.toBytes model.Note.Id))
            ]
        ]
