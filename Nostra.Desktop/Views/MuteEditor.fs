namespace Nostra.Desktop

open System
open Avalonia
open Avalonia.Controls
open Avalonia.FuncUI
open Avalonia.FuncUI.DSL
open Avalonia.FuncUI.Types
open Avalonia.Layout
open Avalonia.Media
open Nostra
open Styles

/// The account's mute list, in Settings > Muted (NIP-51, kind 10000): the people, hashtags, words
/// and threads it does not want to see (`Mutes`, what the app hides). App fetches it with the
/// account's profile, reads its private items with the account's key and publishes it again after
/// each change, with what it adds private (`PrivateList`).
module MuteEditor =

    type Model = {
        List: PrivateList.Model
        /// What is being typed: a word, a #hashtag or someone's key
        NewItem: string
        /// Why what was typed was not muted
        Refusal: string option
    }

    type Msg =
        | UpdateNewItem of string
        | AddTyped
        /// From a note's menu or an author's page too
        | Mute of MuteList.Item
        | Unmute of MuteList.Item
        | ShowAuthor of AuthorId * Opening
        /// Info: the list as the event it is, in Event Info
        | ShowInfo of Opening
        /// From the app: a version of the account's list, with its private items as App read them
        | ListReceived of Event * PrivateList.Private
        /// From the app: the relays answered for the account's lists, or took too long
        | SearchEnded
        /// From the app: what the relays did with the list sent from here
        | DeliveryChanged of string

    type ExternalMsg =
        | NoOp
        /// The list changed: App encrypts its private items and publishes it
        | ListChanged of PrivateList.Change
        /// An author of the list was clicked: their page is wanted, in Home
        | OpenAuthor of AuthorId * Opening
        /// The event of the list is to be shown in Event Info: the newest Ndk holds
        | InspectList of Opening

    let init () = {
        List = PrivateList.init ()
        NewItem = ""
        Refusal = None
    }

    /// What the list hides: its public and private items
    let mutes (model: Model) = Mutes.ofTags (PrivateList.tags model.List)

    /// How many muted authors' profiles are asked for: a list can name thousands
    let private profilesWanted = 200

    /// The muted authors whose profiles the list draws (their picture, name and address), the
    /// newest first, at most `profilesWanted`. App asks for them as each version of the list
    /// arrives or changes: muted, their notes no longer bring them.
    let authorsWanted (model: Model) =
        MuteList.itemsOf (PrivateList.tags model.List)
        |> List.rev
        |> List.choose (function MuteList.Author key -> Some key | _ -> None)
        |> List.truncate profilesWanted
        |> List.choose (AuthorId.parse >> Result.toOption)

    /// Why the list cannot change now, if it cannot: an author's page says it on its Mute button
    let whyNotEditable (signing: Signing) (model: Model) =
        PrivateList.whyNotEditable signing "mute list" model.List

    let private changed (model: Model) (list: PrivateList.Model, change: PrivateList.Change option) =
        match change with
        | Some change -> { model with List = list; Refusal = None }, ListChanged change
        | None -> model, NoOp

    /// What is typed: someone's key, a #hashtag, or else a word
    let private itemTyped (text: string) =
        let text = text.Trim()
        match TypedKey.read text with
        | TypedKey.Blank -> Ok None
        | TypedKey.Secret _ | TypedKey.Encrypted _ -> Error (TypedKey.secretRefusal "mute someone")
        | TypedKey.Public (author, _) -> Ok (Some (MuteList.author author))
        | TypedKey.OtherCode | TypedKey.NotAKey ->
            if text.StartsWith "#" then
                let hashtag = text.TrimStart('#').Trim().ToLowerInvariant()
                if hashtag = "" || hashtag |> Seq.exists Char.IsWhiteSpace then
                    Error "A hashtag is one word after its #."
                else
                    Ok (Some (MuteList.Hashtag hashtag))
            else
                Ok (Some (MuteList.Word (text.ToLowerInvariant())))

    let update (msg: Msg) (model: Model) : Model * ExternalMsg =
        match msg with
        // The box reports the text the model gave it too, as when what was muted is cleared:
        // that must not clear a refusal
        | UpdateNewItem text when text = model.NewItem -> model, NoOp
        | UpdateNewItem text -> { model with NewItem = text; Refusal = None }, NoOp

        | AddTyped ->
            match itemTyped model.NewItem with
            | Ok None -> model, NoOp
            | Error reason ->
                // A secret key is not kept on screen
                { model with Refusal = Some reason; NewItem = (if TypedKey.holdsSecret model.NewItem then "" else model.NewItem) }, NoOp
            | Ok (Some item) when PrivateList.tags model.List |> List.exists (MuteList.names item) ->
                { model with Refusal = Some "That is in your mute list already." }, NoOp
            | Ok (Some item) ->
                let model, external = PrivateList.add (MuteList.tagOf item) (MuteList.names item) model.List |> changed model
                (if external = NoOp then model else { model with NewItem = "" }), external

        | Mute item ->
            PrivateList.add (MuteList.tagOf item) (MuteList.names item) model.List |> changed model

        | Unmute item ->
            PrivateList.remove (MuteList.names item) model.List |> changed model

        | ShowAuthor (author, opening) -> model, OpenAuthor (author, opening)

        | ShowInfo opening ->
            if model.List.PublishedAt.IsSome then model, InspectList opening else model, NoOp

        | ListReceived (event, items) ->
            { model with List = PrivateList.receive event items model.List }, NoOp

        | SearchEnded -> { model with List = PrivateList.searchEnded model.List }, NoOp

        | DeliveryChanged text -> { model with List = { model.List with Delivery = Some text } }, NoOp

    // ---- View ----

    /// A row: a section's title, someone muted, or a hashtag, word or thread
    type private Row =
        | Section of title: string
        | Person of AuthorId * UserProfile option * followed: bool * isPublic: bool * canChange: bool
        | Other of MuteList.Item * isPublic: bool * canChange: bool

    let private keyOf (row: Row) =
        match row with
        | Section title -> $"section:{title}"
        | Person (author, _, _, _, _) -> $"p:{AuthorId.toHex author}"
        | Other (MuteList.Hashtag hashtag, _, _) -> $"t:{hashtag}"
        | Other (MuteList.Word word, _, _) -> $"word:{word}"
        | Other (MuteList.Thread id, _, _) -> $"e:{id}"
        | Other (MuteList.Author key, _, _) -> $"p:{key}"

    let private sameRow (a: Row) (b: Row) =
        match a, b with
        | Section x, Section y -> x = y
        | Person (x, xProfile, xFollowed, xPublic, xChange), Person (y, yProfile, yFollowed, yPublic, yChange) ->
            AuthorId.equals x y && xFollowed = yFollowed && xPublic = yPublic && xChange = yChange
            && FeedRows.sameOption FeedRows.sameProfile xProfile yProfile
        | Other (x, xPublic, xChange), Other (y, yPublic, yChange) -> x = y && xPublic = yPublic && xChange = yChange
        | _ -> false

    // Each section, newest first: a list adds its items at its end. Private items follow the
    // public ones in the list, but are no older for it: each section takes them in their order.
    let private rows (model: Model) (canChange: bool) (profileOf: AuthorId -> UserProfile option) (followed: AuthorId -> bool) =
        let items = MuteList.itemsOf (PrivateList.tags model.List) |> List.rev
        let isPublic item = PrivateList.isPublic (MuteList.names item) model.List
        let section (title: string) (rows: Row list) =
            if rows.IsEmpty then [] else Section $"{title} ({rows.Length})" :: rows
        let people =
            items
            |> List.choose (function
                | MuteList.Author key as item ->
                    AuthorId.parse key
                    |> Result.toOption
                    |> Option.map (fun author -> Person (author, profileOf author, followed author, isPublic item, canChange))
                | _ -> None)
        let others (keep: MuteList.Item -> bool) =
            items |> List.filter keep |> List.map (fun item -> Other (item, isPublic item, canChange))
        section "People" people
        @ section "Hashtags" (others (function MuteList.Hashtag _ -> true | _ -> false))
        @ section "Words" (others (function MuteList.Word _ -> true | _ -> false))
        @ section "Threads" (others (function MuteList.Thread _ -> true | _ -> false))

    let private publicTag (isPublic: bool) : IView =
        Border.create [
            Border.dock Dock.Right
            Border.isVisible isPublic
            Border.child (EventLists.tag "Public" "Another client added it publicly: anyone can read that you muted it. Unmute it and mute it again here to make it private." false)
        ]

    let private unmuteButton (canChange: bool) (onClick: unit -> unit) : IView =
        Button.create [
            Button.dock Dock.Right
            Button.content "Unmute"
            Button.padding (Thickness(10.0, 4.0))
            Button.margin (Thickness(10.0, 0.0, 0.0, 0.0))
            Button.verticalAlignment VerticalAlignment.Center
            Button.isVisible canChange
            Button.onClick (fun _ -> onClick ())
        ]

    let private rowContent dispatch (row: Row) : IView =
        match row with
        | Section title ->
            TextBlock.create (Attrs.subheading @ [
                TextBlock.margin (Thickness(0.0, 10.0, 0.0, 8.0))
                TextBlock.text title
            ])
        | Person (author, profile, followed, isPublic, canChange) ->
            EventLists.rowCard [ Border.margin (Thickness(0.0, 0.0, EventLists.rowRoom, 8.0)) ] (
                DockPanel.create [
                    DockPanel.children [
                        unmuteButton canChange (fun () -> dispatch (Unmute (MuteList.author author)))
                        publicTag isPublic
                        Border.create (Common.opensPage (AuthorId.toHex author) (fun opening -> dispatch (ShowAuthor (author, opening))) @ [
                            Border.background Brushes.Transparent
                            ToolTip.tip "Open their page"
                            Border.child (
                                DockPanel.create [
                                    DockPanel.children [
                                        Border.create [
                                            Border.dock Dock.Left
                                            Border.verticalAlignment VerticalAlignment.Center
                                            Border.margin (Thickness(0.0, 0.0, 10.0, 0.0))
                                            Border.child (EventLists.avatar followed 40.0 author profile)
                                        ]
                                        StackPanel.create [
                                            StackPanel.verticalAlignment VerticalAlignment.Center
                                            StackPanel.children [
                                                TextBlock.create (Attrs.ellipsisText @ [
                                                    TextBlock.fontWeight FontWeight.SemiBold
                                                    TextBlock.text (EventLists.displayName author profile)
                                                ])
                                                TextBlock.create (Attrs.caption @ Attrs.ellipsisText @ [
                                                    TextBlock.text (EventLists.addressOf profile |> Option.defaultWith (fun () -> NostrService.formatAuthorId author))
                                                ])
                                            ]
                                        ]
                                    ]
                                ])
                        ])
                    ]
                ])
        | Other (item, isPublic, canChange) ->
            let text =
                match item with
                | MuteList.Hashtag hashtag -> $"#{hashtag}"
                | MuteList.Word word -> $"“{word}”"
                | MuteList.Thread id ->
                    match EventId.parse id with
                    | Ok eventId -> $"The thread of {(Shareable.encodeNote eventId)[..20]}…"
                    | Error _ -> id
                | MuteList.Author key -> key
            EventLists.rowCard [ Border.margin (Thickness(0.0, 0.0, EventLists.rowRoom, 8.0)) ] (
                DockPanel.create [
                    DockPanel.children [
                        unmuteButton canChange (fun () -> dispatch (Unmute item))
                        publicTag isPublic
                        TextBlock.create (Attrs.ellipsisText @ [
                            TextBlock.verticalAlignment VerticalAlignment.Center
                            TextBlock.text text
                        ])
                    ]
                ])

    // The list keeps the view of its first render, and draws its rows as one kind of control
    let private rowView dispatch (row: Row) =
        Border.create [ Border.child (rowContent dispatch row) ]

    /// What the list's head says
    let texts: PublishedList.Texts = {
        Title = "Muted"
        Name = "mute list"
        InfoKey = "mutes"
        Description =
            "Your mute list (NIP-51), published on your relays: the people, hashtags, words and threads you do "
            + "not want to see. Their notes and replies are hidden from your feed, threads, lists of notes and "
            + "Search, and they do not notify you. What you mute here is private: it is encrypted so that only "
            + "you can read it. A note's menu mutes its author or its thread, and an author's page has Mute too."
        NoList = "Your relays have no mute list of yours. What you mute starts one."
        Empty = "mutes nothing."
        Broadcast = None }

    /// The list, by section, newest first, with a box to mute a word, a hashtag or someone.
    /// `signing`: whether the account can sign here. `profileOf` gives the profile an author
    /// is drawn with, and `followed` whether their picture has the badge (`Feed.follows`): one can
    /// mute someone one follows.
    let view (model: Model) (signing: Signing) (profileOf: AuthorId -> UserProfile option) (followed: AuthorId -> bool) dispatch : IView =
        let list = model.List
        let blocked = whyNotEditable signing model
        let items = MuteList.itemsOf (PrivateList.tags list)
        let rows = rows model blocked.IsNone profileOf followed
        // How many items are private, and how many public: anyone reads those
        let held =
            match PrivateList.privateTags list |> MuteList.itemsOf |> List.length, MuteList.itemsOf list.Public |> List.length with
            | 0, 0 -> ""
            | _, 0 -> " Every item is private."
            | 0, _ -> " Every item is public: anyone can read it."
            | privately, publicly -> $" {privately} private, {publicly} public: anyone can read the public ones."
        Grid.create [
            // As the other tabs leave room for their scroll bar
            Grid.margin (Thickness(0.0, 0.0, EventLists.rowRoom, 0.0))
            Grid.rowDefinitions "Auto,*"
            Grid.children [
                StackPanel.create [
                    Grid.row 0
                    StackPanel.spacing 10.0
                    StackPanel.margin (Spacing.bottom 10.0)
                    StackPanel.children [
                        PublishedList.header texts items.Length list.PublishedAt.IsSome (ShowInfo >> dispatch) ignore
                        Common.note Colors.muted (Some texts.Description)
                        // Right under the description: the lines after it, shown or not, cannot move it
                        PublishedList.addBox texts "Mute" "Mute a word, a #hashtag, or someone by their npub or public key" model.NewItem blocked
                            (UpdateNewItem >> dispatch) (fun () -> dispatch AddTyped)
                        Common.note Colors.error model.Refusal
                        PublishedList.blockedNote blocked signing list.Status
                        // `held` is empty while the list holds nothing
                        Common.note Colors.muted (Some (
                            PublishedList.statusText texts items.IsEmpty list.Status list.PublishedAt
                            + (if list.Status = AccountList.Searched then held else "")))
                        Common.note Colors.muted list.Delivery
                    ]
                ]
                ScrollViewer.create [
                    Grid.row 1
                    // Past the right edge of the rest, as far as the rows leave room for its scroll bar
                    ScrollViewer.margin (Thickness(0.0, 0.0, -EventLists.rowRoom, 0.0))
                    ScrollViewer.verticalScrollBarVisibility Primitives.ScrollBarVisibility.Auto
                    ScrollViewer.content (VirtualList.create keyOf sameRow (rowView dispatch) rows)
                ]
            ]
        ]
