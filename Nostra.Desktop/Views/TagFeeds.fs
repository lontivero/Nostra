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

/// The account's tag feeds, in Settings > Feeds: each a name and its hashtags, whose notes a feed
/// shows, whoever wrote them. Each is an interest set of the account's (NIP-51, kind 30015,
/// addressable by its "d" tag), published on its relays, so other clients can show it too. App
/// fetches them with the account's profile, publishes each change, and publishes a deletion
/// request (NIP-09, by its address) for one deleted. A right click on the account in the sidebar
/// chooses what its Home shows: whom it follows, or one of these.
module TagFeeds =

    /// One of the account's tag feeds
    type Feed = {
        /// The set as published: a change changes its "t" tags and keeps the rest
        List: PublishedList.Model
        /// The hashtags being typed in its box
        NewTags: string
    }

    type Model = {
        /// The account's tag feeds, by their "d" tag
        Feeds: Map<string, Feed>
        /// When each set deleted was deleted, by its "d" tag: a version no newer is not shown
        /// again, as relays that do not honour the deletion still send it
        Deleted: Map<string, DateTime>
        /// Whether the account's relays answered for its lists: none can change before
        Status: AccountList.Status
        /// The name and the hashtags of the feed being created
        NewName: string
        NewTags: string
        /// Why the feed typed was not created
        Refusal: string option
        /// The feed whose deletion asks to be confirmed
        Confirming: string option
        /// What the relays did with the change published last
        Delivery: string option
    }

    type Msg =
        | UpdateNewName of string
        | UpdateNewTags of string
        | Create
        | UpdateFeedTags of identifier: string * string
        | AddTags of identifier: string
        | RemoveTag of identifier: string * hashtag: string
        /// "Show": the account's Home shows the feed
        | ShowFeed of identifier: string
        | AskDeletion of identifier: string
        | CancelDeletion
        | ConfirmDeletion of identifier: string
        /// From the app: a version of one of the account's sets, from Ndk's store, a relay or here
        | SetReceived of Event
        /// From the app: a version made here, as it was signed and published
        | SetSigned of Event
        /// From the app: a deletion request of the account's, which may delete some of its sets
        | DeletionReceived of Event
        /// From the app: the relays answered for the account's lists, or took too long
        | SearchEnded
        /// From the app: what the relays did with the change published from here
        | DeliveryChanged of string

    type ExternalMsg =
        | NoOp
        /// A set was created or changed: App publishes it, with these tags, dated at that time
        | SetChanged of tags: Tag list * publishedAt: DateTime
        /// A set was deleted: App publishes a deletion request of its address and of the ids of its
        /// versions known, dated at that
        /// time, and Home shows whom the account follows in its place
        | SetDeleted of identifier: string * versions: EventId list * deletedAt: DateTime
        /// Its Home is to show the feed
        | FeedChosen of identifier: string

    let init () = {
        Feeds = Map.empty
        Deleted = Map.empty
        Status = AccountList.Searching
        NewName = ""
        NewTags = ""
        Refusal = None
        Confirming = None
        Delivery = None
    }

    /// What Settings calls them, in the reasons they cannot change
    let private name = "tag feeds"

    /// A feed's set: its "d" tag, title and hashtags, as published
    let private setOf (identifier: string) (feed: Feed) : InterestSet.InterestSet =
        InterestSet.ofTags feed.List.Tags
        |> Option.defaultValue { Identifier = identifier; Title = identifier; Hashtags = [] }

    /// The account's tag feeds, by title
    let sets (model: Model) =
        model.Feeds |> Map.toList |> List.map (fun (identifier, feed) -> setOf identifier feed) |> List.sortBy (fun set -> set.Title.ToLowerInvariant())

    /// One of them, by its "d" tag
    let tryFind (identifier: string) (model: Model) =
        model.Feeds |> Map.tryFind identifier |> Option.map (setOf identifier)

    /// The feed as it changes from here: published at once, the next change dated after it
    let private changeFeed (identifier: string) (tags: Tag list) (model: Model) =
        match model.Feeds |> Map.tryFind identifier with
        | None -> model, NoOp
        | Some feed ->
            match PublishedList.change tags "" feed.List with
            | None -> model, NoOp
            | Some (list, publishedAt) ->
                { model with Feeds = model.Feeds |> Map.add identifier { feed with List = list; NewTags = "" }; Delivery = None },
                SetChanged (list.Tags, publishedAt)

    /// Whether a version of a set is older than its deletion known here
    let private isDeleted (identifier: string) (createdAt: DateTime) (model: Model) =
        model.Deleted |> Map.tryFind identifier |> Option.exists (fun deletedAt -> createdAt <= deletedAt)

    let update (msg: Msg) (model: Model) : Model * ExternalMsg =
        match msg with
        // The boxes report the text the model gave them too, as when a feed created clears them:
        // that must not clear a refusal
        | UpdateNewName text when text = model.NewName -> model, NoOp
        | UpdateNewName text -> { model with NewName = text; Refusal = None }, NoOp
        | UpdateNewTags text when text = model.NewTags -> model, NoOp
        | UpdateNewTags text -> { model with NewTags = text; Refusal = None }, NoOp

        | Create when model.Status <> AccountList.Searched -> model, NoOp
        | Create ->
            let title = model.NewName.Trim()
            let hashtags = InterestSet.hashtagsIn model.NewTags
            let refuse reason = { model with Refusal = Some reason }, NoOp
            if title = "" then refuse "Give the feed a name: Bitcoin."
            elif hashtags.IsEmpty then refuse "Give it a hashtag or more: #bitcoin #lightning."
            elif sets model |> List.exists (fun set -> String.Equals(set.Title, title, StringComparison.OrdinalIgnoreCase)) then
                refuse $"There is a tag feed named {title} already."
            else
                let taken = (Map.keys model.Feeds |> List.ofSeq) @ (Map.keys model.Deleted |> List.ofSeq)
                let identifier = InterestSet.identifierFor title taken
                let created = { List = { PublishedList.init () with Status = AccountList.Searched }; NewTags = "" }
                let model = { model with Feeds = model.Feeds |> Map.add identifier created; NewName = ""; NewTags = ""; Refusal = None }
                changeFeed identifier (InterestSet.create identifier title hashtags) model

        | UpdateFeedTags (identifier, text) ->
            match model.Feeds |> Map.tryFind identifier with
            | Some feed when feed.NewTags <> text -> { model with Feeds = model.Feeds |> Map.add identifier { feed with NewTags = text } }, NoOp
            | _ -> model, NoOp

        | AddTags identifier ->
            match model.Feeds |> Map.tryFind identifier with
            | Some feed ->
                let hashtags = (setOf identifier feed).Hashtags @ InterestSet.hashtagsIn feed.NewTags |> List.distinct
                changeFeed identifier (InterestSet.withHashtags hashtags feed.List.Tags) model
            | None -> model, NoOp

        | RemoveTag (identifier, hashtag) ->
            match model.Feeds |> Map.tryFind identifier with
            | Some feed ->
                let hashtags = (setOf identifier feed).Hashtags |> List.filter ((<>) hashtag)
                changeFeed identifier (InterestSet.withHashtags hashtags feed.List.Tags) model
            | None -> model, NoOp

        | ShowFeed identifier when model.Feeds.ContainsKey identifier -> model, FeedChosen identifier
        | ShowFeed _ -> model, NoOp

        | AskDeletion identifier -> { model with Confirming = Some identifier }, NoOp
        | CancelDeletion -> { model with Confirming = None }, NoOp
        | ConfirmDeletion identifier ->
            match model.Feeds |> Map.tryFind identifier with
            | Some feed when model.Confirming = Some identifier && PublishedList.isEditable feed.List ->
                // After the version it deletes, as a relay deletes what is no newer
                let deletedAt = Event.replacementTime DateTime.UtcNow feed.List.PublishedAt
                { model with
                    Feeds = model.Feeds |> Map.remove identifier
                    Deleted = model.Deleted |> Map.add identifier deletedAt
                    Confirming = None },
                SetDeleted (identifier, Option.toList feed.List.PublishedId, deletedAt)
            | _ -> { model with Confirming = None }, NoOp

        | SetReceived event ->
            match InterestSet.ofEvent event with
            | Some set when not (isDeleted set.Identifier event.CreatedAt model) ->
                let feed =
                    model.Feeds
                    |> Map.tryFind set.Identifier
                    |> Option.defaultValue { List = { PublishedList.init () with Status = model.Status }; NewTags = "" }
                { model with Feeds = model.Feeds |> Map.add set.Identifier { feed with List = PublishedList.receive event feed.List } }, NoOp
            | _ -> model, NoOp

        | SetSigned event ->
            match InterestSet.ofEvent event |> Option.bind (fun set -> model.Feeds |> Map.tryFind set.Identifier |> Option.map (fun feed -> set.Identifier, feed)) with
            | Some (identifier, feed) -> { model with Feeds = model.Feeds |> Map.add identifier { feed with List = PublishedList.signed event feed.List } }, NoOp
            | None -> model, NoOp

        | DeletionReceived deletion ->
            InterestSet.deletedBy deletion
            |> List.fold (fun model identifier ->
                let deletedAt =
                    model.Deleted |> Map.tryFind identifier |> Option.map (max deletion.CreatedAt) |> Option.defaultValue deletion.CreatedAt
                let feeds =
                    match model.Feeds |> Map.tryFind identifier with
                    | Some feed when feed.List.PublishedAt |> Option.forall (fun publishedAt -> publishedAt <= deletedAt) -> model.Feeds |> Map.remove identifier
                    | _ -> model.Feeds
                { model with Feeds = feeds; Deleted = model.Deleted |> Map.add identifier deletedAt }) model,
            NoOp

        | SearchEnded ->
            { model with
                Status = AccountList.Searched
                Feeds = model.Feeds |> Map.map (fun _ feed -> { feed with List = PublishedList.searchEnded feed.List }) },
            NoOp

        | DeliveryChanged text -> { model with Delivery = Some text }, NoOp

    // ---- View ----

    /// What the add box's button says when it is blocked, and its tip
    let private texts: PublishedList.Texts = {
        Title = "Tag feeds"
        Name = "tag feed"
        InfoKey = "tag-feeds"
        Description =
            "Feeds of the notes tagged with hashtags, whoever wrote them: each has a name and its hashtags. They "
            + "are published on your relays as interest sets (NIP-51), so other clients can show them too. A right "
            + "click on the account in the sidebar chooses what its Home shows: the accounts it follows, or one of these."
        NoList = "Your relays have no tag feed of yours. Create one above."
        Empty = "has no hashtag."
        Broadcast = None }

    /// A hashtag of a feed, with its ✕ where the feed can change
    let private chip (identifier: string) (hashtag: string) (editable: bool) dispatch : IView =
        Border.create [
            Border.margin (Thickness(0.0, 0.0, 6.0, 6.0))
            Border.padding (Thickness(10.0, 2.0, (if editable then 2.0 else 10.0), 2.0))
            Border.cornerRadius (CornerRadius 12.0)
            Border.background Colors.selectedBackground
            Border.child (
                StackPanel.create [
                    StackPanel.orientation Orientation.Horizontal
                    StackPanel.spacing 2.0
                    StackPanel.children [
                        TextBlock.create [
                            TextBlock.verticalAlignment VerticalAlignment.Center
                            TextBlock.text $"#{hashtag}"
                        ]
                        Button.create [
                            Button.isVisible editable
                            Button.padding (Thickness(6.0, 0.0))
                            Button.background Brushes.Transparent
                            Button.content "✕"
                            ToolTip.tip $"Take #{hashtag} out of the feed"
                            Button.onClick ((fun _ -> dispatch (RemoveTag (identifier, hashtag))), SubPatchOptions.OnChangeOf (identifier, hashtag))
                        ]
                    ]
                ]
            )
        ]

    /// A feed's card: its name, Show and Delete, its hashtags, the box to add some, and the
    /// confirmation of its deletion. Keyed by its "d" tag: its controls' handlers name it.
    let private feedCard (model: Model) (set: InterestSet.InterestSet) (feed: Feed) (blocked: string option) (shown: bool) dispatch : IView =
        let identifier = set.Identifier
        let confirming = model.Confirming = Some identifier
        let described =
            match set.Hashtags.Length, feed.List.PublishedAt with
            | 0, _ -> "No hashtag: it shows no note."
            | count, Some publishedAt -> $"""{count} {(if count = 1 then "hashtag" else "hashtags")}, published {Common.fullDate publishedAt}."""
            | count, None -> $"""{count} {(if count = 1 then "hashtag" else "hashtags")}."""
        let card =
            Common.infoCard set.Title
              [ Button.create [
                    Button.content (if shown then "Shown" else "Show")
                    yield! Common.blockedBy (if shown then Some "Its Home shows this feed now." else None) "Show this feed in the account's Home, in place of the one shown there"
                    Button.onClick (fun _ -> dispatch (ShowFeed identifier))
                ]
                Button.create (Attrs.dangerButton @ [
                    Button.content "Delete"
                    Button.isVisible (not confirming)
                    yield! Common.blockedBy blocked "Delete this tag feed, from your relays too"
                    Button.onClick (fun _ -> dispatch (AskDeletion identifier))
                ]) ]
              described
              [ WrapPanel.create [
                    WrapPanel.orientation Orientation.Horizontal
                    WrapPanel.children [ for hashtag in set.Hashtags -> chip identifier hashtag blocked.IsNone dispatch ]
                ]
                PublishedList.addBox texts "Add" "Add hashtags: #nixos #linux" feed.NewTags blocked
                    (fun text -> dispatch (UpdateFeedTags (identifier, text))) (fun () -> dispatch (AddTags identifier))
                StackPanel.create [
                    StackPanel.spacing 8.0
                    StackPanel.isVisible confirming
                    StackPanel.children [
                        TextBlock.create (Attrs.wrappedText @ [
                            TextBlock.foreground Colors.error
                            TextBlock.text $"Delete {set.Title}? A deletion request goes to your relays (NIP-09): most delete it, and other clients stop showing it."
                        ])
                        StackPanel.create [
                            StackPanel.orientation Orientation.Horizontal
                            StackPanel.spacing 8.0
                            StackPanel.children [
                                Button.create (Attrs.dangerButton @ [
                                    Button.content "Delete"
                                    Button.onClick (fun _ -> dispatch (ConfirmDeletion identifier))
                                ])
                                Button.create [
                                    Button.content "Cancel"
                                    Button.onClick (fun _ -> dispatch CancelDeletion)
                                ]
                            ]
                        ]
                    ]
                ] ]
        Border.create [ Border.child card ] |> View.withKey identifier :> IView

    /// The account's tag feeds, under the boxes that create one. `signing`: whether the account
    /// can sign here. `shown`: the feed its Home shows, if it is one of these.
    let view (model: Model) (signing: Signing) (shown: string option) dispatch : IView =
        let blocked = PublishedList.whyBlocked signing "tag feeds" model.Status
        let sets = sets model
        let status =
            match model.Status with
            | AccountList.Searching -> Some $"Looking for your {name} on your relays…"
            | AccountList.Searched when sets.IsEmpty -> Some texts.NoList
            | AccountList.Searched -> None
        ScrollViewer.create [
            ScrollViewer.verticalScrollBarVisibility Primitives.ScrollBarVisibility.Auto
            ScrollViewer.content (
                StackPanel.create [
                    StackPanel.orientation Orientation.Vertical
                    StackPanel.spacing 10.0
                    // Room for the scroll bar
                    StackPanel.margin (Thickness(0.0, 0.0, 16.0, 12.0))
                    StackPanel.children [
                        EventLists.settingsHeader (if sets.IsEmpty then texts.Title else $"{texts.Title} ({sets.Length})") []
                        Common.note Colors.muted (Some texts.Description)
                        // Right under the description: the lines after it, shown or not, cannot move it
                        TextBox.create [
                            TextBox.placeHolderText "Name: Bitcoin"
                            TextBox.text model.NewName
                            TextBox.isEnabled blocked.IsNone
                            TextBox.onTextChanged (UpdateNewName >> dispatch)
                        ]
                        DockPanel.create [
                            DockPanel.children [
                                Button.create [
                                    Button.dock Dock.Right
                                    Button.content "Create"
                                    Button.margin (Thickness(10.0, 0.0, 0.0, 0.0))
                                    yield! Common.blockedUntil blocked (model.NewName.Trim() <> "" && model.NewTags.Trim() <> "") "Publish a new tag feed with this name and these hashtags"
                                    Button.onClick (fun _ -> dispatch Create)
                                ]
                                TextBox.create [
                                    TextBox.placeHolderText "Hashtags: #bitcoin #lightning"
                                    TextBox.text model.NewTags
                                    TextBox.isEnabled blocked.IsNone
                                    TextBox.onTextChanged (UpdateNewTags >> dispatch)
                                    TextBox.onKeyDown (fun e -> if e.Key = Avalonia.Input.Key.Enter then dispatch Create)
                                ]
                            ]
                        ]
                        Common.note Colors.error model.Refusal
                        PublishedList.blockedNote blocked signing model.Status
                        Common.note Colors.muted status
                        Common.note Colors.muted model.Delivery
                        StackPanel.create [
                            StackPanel.orientation Orientation.Vertical
                            StackPanel.spacing 10.0
                            StackPanel.children [
                                for set in sets ->
                                    feedCard model set model.Feeds[set.Identifier] blocked (shown = Some set.Identifier) dispatch
                            ]
                        ]
                    ]
                ]
            )
        ]
