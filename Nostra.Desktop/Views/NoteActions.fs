namespace Nostra.Desktop

open System.IO
open Avalonia
open Avalonia.Controls
open Avalonia.Controls.Primitives
open Avalonia.Controls.Shapes
open Avalonia.FuncUI
open Avalonia.FuncUI.DSL
open Avalonia.Input
open Avalonia.Layout
open Avalonia.Media
open Nostra
open Nostra.Desktop.Infrastructure
open Styles

/// A note card's buttons (reply, repost, quote, react, bookmark), what they count, and its menu
module NoteActions =
    open OpenWith
    open NoteContent
    open Feed
    open FeedRows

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
                        MenuItem.header (
                            match account.Signing with
                            | Signing.Ready -> name
                            | Signing.Locked -> $"{name} · locked"
                            | Signing.NoKey -> $"{name} · read only")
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
    // account's; `signing`: whether the account can sign here, which a reply, a repost, a quote and
    // an edit (of an article of its own) need. The items are always there, enabled or not: FuncUI
    // matches them by position.
    // Disabled, an item says why, as the note's buttons do.
    let eventContextMenu (apps: ExternalApp list) (accounts: AccountChoice list) (column: AuthorId option) (acting: AuthorId option) (bookmarked: bool) (muteBlocked: string option) (bookmarksBlocked: string option) (own: bool) (signing: Signing) (event: FeedEvent) dispatch =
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
                    actionItem (replyName event) $"Write a {replying} to it." (Common.needsSecretKey signing replying) true
                        (fun account -> ReplyRequested (account, event)) id
                    actionItem "Repost" "Share it with the accounts that follow you." (Common.needsSecretKey signing "repost") (acceptsReposts event)
                        (fun account -> RepostRequested (account, event)) id
                    actionItem "Quote" "Write a note that quotes it." (Common.needsSecretKey signing "quote") (acceptsReposts event)
                        (fun account -> QuoteRequested (account, event)) id
                    // An article of the account's takes a new version (NIP-23)
                    actionItem "Edit" "Write a new version of it, which replaces it." (Common.needsSecretKey signing "edit") (own && event.Article.IsSome)
                        (fun account -> EditRequested (account, event)) (box $"{id}:{own}")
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

    // Icons of a note, drawn with round strokes in a box of 16 by 16
    // A speech bubble
    let replyIcon = lazy (Geometry.Parse "M 4,2.5 H 12 A 2,2 0 0 1 14,4.5 V 9 A 2,2 0 0 1 12,11 H 7.5 L 4.5,13.5 V 11 H 4 A 2,2 0 0 1 2,9 V 4.5 A 2,2 0 0 1 4,2.5 Z")
    // Two arrows going round each other
    let repostIcon = lazy (Geometry.Parse "M 2.5,7.5 V 6 A 2,2 0 0 1 4.5,4 H 13 M 10.5,1.5 L 13,4 L 10.5,6.5 M 13.5,8.5 V 10 A 2,2 0 0 1 11.5,12 H 3 M 5.5,9.5 L 3,12 L 5.5,14.5")
    // Two opening quotation marks, drawn filled: a dot and a tail each
    let quoteIcon = lazy (Geometry.Parse "M 6.5,3 Q 2.5,4.5 2.5,9.5 M 4.5,8.5 A 2,2 0 1 1 4.5,12.5 A 2,2 0 1 1 4.5,8.5 M 13.5,3 Q 9.5,4.5 9.5,9.5 M 11.5,8.5 A 2,2 0 1 1 11.5,12.5 A 2,2 0 1 1 11.5,8.5")
    // A pencil
    let editIcon = lazy (Geometry.Parse "M 10.5,2.5 L 13.5,5.5 L 5.5,13.5 H 2.5 V 10.5 Z M 8.5,4.5 L 11.5,7.5")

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
    let reactButton (acting: AuthorId option) (note: FeedEvent) (yours: Reaction option) (signing: Signing) (pictures: PictureChoice) dispatch : Types.IView =
        let yourEmoji = yours |> Option.map NoteInteractions.emoji
        let yourPicture = yours |> Option.bind _.EmojiPicture
        // A component keeps what it was created with: another reaction makes another one
        // Another account makes another one too: it reacts as the account it was made with
        Component.create ($"react:{EventId.toHex note.Id}:{acting |> Option.map AuthorId.toHex}:{yourEmoji}:{yourPicture}:{pictures}:{signing}", fun context ->
            let isOpen = context.useState false
            let typed = context.useState ""
            let react (content: string) =
                isOpen.Set false
                acting |> Option.iter (fun account -> dispatch (ReactRequested (account, note, content, None)))
            let picked = typedReaction typed.Current
            let blocked = Common.needsSecretKey signing "react"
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

    /// Why someone cannot be zapped, or none when they can: their profile gives no Lightning
    /// address (`UserProfile.Lightning`)
    let cannotZap (author: UserProfile option) =
        match author with
        | Some profile when profile.Lightning.IsSome -> None
        | _ ->
            let name = author |> Option.bind Pictures.profileName |> Option.defaultValue "The author"
            Some $"{name} has no Lightning address in their profile: they cannot be zapped."

    /// A zap button (NIP-57): a bolt. A click opens a picker under it: public or private (see
    /// Zaps), the amounts of App settings > Zaps (`amounts`) and a box for any amount; one chosen
    /// calls `zap`, after which the zap dialog shows the invoice to pay. Disabled with the reason
    /// `blocked`. `key` names what it zaps and as which account: the component keeps the `zap` it
    /// was created with.
    let private zapButtonFor (key: string) (name: string) (blocked: string option) (amounts: int64 list) (zap: int64 -> Nostra.Zap.Privacy -> unit) : Types.IView =
        let amountsKey = amounts |> List.map string |> String.concat ","
        Component.create ($"zap:{key}:{blocked}:{amountsKey}:{name}", fun context ->
            let isOpen = context.useState false
            let typed = context.useState ""
            let privacy = context.useState Nostra.Zap.Public
            let zapWith (sats: int64) =
                isOpen.Set false
                typed.Set ""
                zap sats privacy.Current
            let picked = ZapAmounts.parse typed.Current
            let refusal = ZapAmounts.refusal typed.Current
            Panel.create [
                Panel.children [
                    Button.create [
                        Button.padding (Thickness(8.0, 4.0))
                        yield! Common.iconButton blocked
                        Button.content (icon LightningInvoice.boltIcon Colors.muted 16.0 false)
                        yield! Common.blockedBy blocked $"Zap {name}: send them sats over Lightning"
                        Button.onClick (fun _ -> isOpen.Set true)
                    ]
                    Popup.create [
                        Popup.isOpen isOpen.Current
                        Popup.onClosed (fun _ -> isOpen.Set false)
                        Popup.isLightDismissEnabled true
                        // Drawn in the window, as the react button's picker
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
                                            TextBlock.create (Attrs.caption @ Attrs.ellipsisText @ [ TextBlock.text $"Zap {name}" ])
                                            Common.switch [
                                                { Label = "Public"
                                                  Tip = $"{name} and everyone who reads the zap see that you sent it"
                                                  Chosen = (privacy.Current = Nostra.Zap.Public)
                                                  Choose = fun () -> privacy.Set Nostra.Zap.Public }
                                                { Label = "Private"
                                                  Tip = $"Only {name} will know it was you, and read what you wrote: everyone else sees an anonymous zap. Damus and Amethyst read private zaps; other apps show them as anonymous, to {name} too."
                                                  Chosen = (privacy.Current = Nostra.Zap.Private)
                                                  Choose = fun () -> privacy.Set Nostra.Zap.Private } ] None
                                            WrapPanel.create [
                                                WrapPanel.children [
                                                    for sats in amounts do
                                                        Button.create [
                                                            Button.width 84.0
                                                            Button.height 36.0
                                                            Button.margin (Thickness(0.0, 0.0, 4.0, 4.0))
                                                            Button.horizontalContentAlignment HorizontalAlignment.Center
                                                            Button.verticalContentAlignment VerticalAlignment.Center
                                                            Button.content $"""⚡ {sats.ToString "N0"}"""
                                                            ToolTip.tip $"""Zap {sats.ToString "N0"} sats"""
                                                            Button.onClick (fun _ -> zapWith sats)
                                                        ]
                                                ]
                                            ]
                                            DockPanel.create [
                                                DockPanel.children [
                                                    Button.create [
                                                        Button.dock Dock.Right
                                                        Button.margin (Thickness(6.0, 0.0, 0.0, 0.0))
                                                        Button.content "Zap"
                                                        yield! Common.blockedUntil refusal picked.IsSome (
                                                            match picked with
                                                            | Some sats -> $"""Zap {sats.ToString "N0"} sats"""
                                                            | None -> "Type the sats to send")
                                                        Button.onClick ((fun _ -> picked |> Option.iter zapWith), SubPatchOptions.OnChangeOf picked)
                                                    ]
                                                    TextBox.create [
                                                        TextBox.placeHolderText "Any amount (sats)"
                                                        TextBox.text typed.Current
                                                        TextBox.onTextChanged typed.Set
                                                        TextBox.onKeyDown (fun e ->
                                                            if e.Key = Key.Enter then
                                                                e.Handled <- true
                                                                ZapAmounts.parse typed.Current |> Option.iter zapWith)
                                                    ]
                                                ]
                                            ]
                                            Common.note Colors.error refusal
                                            TextBlock.create (Attrs.tinyText @ Attrs.wrappedText @ [
                                                TextBlock.text "The buttons' amounts are set in App settings > Zaps."
                                            ])
                                        ]
                                    ])
                            ])
                    ]
                ]
            ])

    /// The zap button of a note: zaps its author (`author`, their profile) as the account the
    /// card acts as. Disabled, with the reason, when their profile gives no Lightning address, or
    /// without the secret key, which signs the zap request.
    let zapButton (acting: AuthorId option) (note: FeedEvent) (author: UserProfile option) (amounts: int64 list) (signing: Signing) dispatch : Types.IView =
        let lightning = author |> Option.bind _.Lightning
        let blocked = cannotZap author |> Option.orElse (Common.needsSecretKey signing "zap")
        let name = author |> Option.bind Pictures.profileName |> Option.defaultValue "the author"
        zapButtonFor $"note:{EventId.toHex note.Id}:{acting |> Option.map AuthorId.toHex}:{lightning}" name blocked amounts (fun sats privacy ->
            match acting, lightning with
            | Some account, Some lightning -> dispatch (ZapRequested (account, ZapNote note, lightning, sats, privacy))
            | _ -> ())

    /// The zap button of an author's page, beside their Lightning address: zaps their profile as
    /// the account the page acts as, disabled as a note's
    let zapProfileButton (acting: AuthorId option) (author: AuthorId) (profile: UserProfile option) (amounts: int64 list) (signing: Signing) dispatch : Types.IView =
        let lightning = profile |> Option.bind _.Lightning
        let blocked = cannotZap profile |> Option.orElse (Common.needsSecretKey signing "zap")
        let name = profile |> Option.bind Pictures.profileName |> Option.defaultValue "them"
        zapButtonFor $"profile:{AuthorId.toHex author}:{acting |> Option.map AuthorId.toHex}:{lightning}" name blocked amounts (fun sats privacy ->
            match acting, lightning with
            | Some account, Some lightning -> dispatch (ZapRequested (account, ZapProfile author, lightning, sats, privacy))
            | _ -> ())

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
    /// replies, reposts, reactions and the sats it was zapped. Reply, Repost, Quote, React, Zap and
    /// Edit need the account's secret key: without it they are disabled, with the reason, as their
    /// menu items are. The note is watched while they are drawn (`WatchedNotes`): the app asks for
    /// its counts then.
    // A comment takes a reply and a reaction: its other buttons are hidden, which keeps every
    // button in its place. Edit, last, shows on an article of the account's the card acts as.
    let noteActions (row: FeedRow) (event: FeedEvent) dispatch =
        let action (geometry: Lazy<Geometry>) (filled: bool) (visible: bool) (count: int) (tip: string) (action: string) (msg: AuthorId -> Msg) =
            let blocked = Common.needsSecretKey row.Signing action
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
                            // What takes no repost here (a comment) may be reposted by other
                            // clients (a generic repost): its count shows, as in its thread, without the button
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
                        reactButton row.Acting event (yourReactionTo row event) row.Signing row.Pictures.NotePictures dispatch
                        countText (string counts.Reactions) (counts.Reactions > 0)
                        zapButton row.Acting event (authorOf row event) row.ZapAmounts row.Signing dispatch
                        countText $"{counts.Sats:N0}" (counts.Sats > 0L)
                        // Last, so the others keep their places: an article of the account's
                        action editIcon false (row.Acting |> Option.exists (fun account -> acceptsEdit account event)) 0 "Edit" "edit" (fun account -> EditRequested (account, event))
                    ]
                ]
            ]
        ]
