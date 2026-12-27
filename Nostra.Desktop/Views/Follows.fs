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

/// The accounts the account follows, in Settings: its follow list (NIP-02, kind 3), published on
/// its relays. It makes the home feed, and other clients go by the same list. App fetches it with
/// the account's profile, and publishes the whole list again after each change.
module Follows =

    type Model = {
        /// The list's tags, as published: a change adds or removes "p" tags and keeps the rest
        /// (the relays and petnames of the others, tags of other kinds)
        Tags: Tag list
        /// The list's content, kept as it is: old clients put their relays there
        Content: string
        /// When the list shown was published; None while none is known
        PublishedAt: DateTime option
        Status: AccountList.Status
        /// What the list shown is filtered by
        Filter: string
        /// The key being typed
        NewFollow: string
        /// Why the key typed was not followed
        Refusal: string option
        /// The author last unfollowed, with the tags that followed them, to follow them again
        Unfollowed: (AuthorId * Tag list) option
        /// What became of the list last published or broadcast from here
        Delivery: string option
    }

    type Msg =
        | UpdateFilter of string
        | UpdateNewFollow of string
        | AddFollow
        /// From an author's page too, with a relay where to find them
        | Follow of AuthorId * relay: string option
        | Unfollow of AuthorId
        | FollowAgain
        | ShowAuthor of AuthorId
        | Broadcast
        /// Info: the list as the event it is, in Event Info
        | ShowInfo
        /// From the app: a version of the account's list, from Ndk's store, a relay or here
        | ListReceived of Event
        /// From the app: the relays answered for the account's list, or took too long
        | SearchEnded
        /// From the app: what the relays did with the list sent from here
        | DeliveryChanged of string

    type ExternalMsg =
        | NoOp
        /// The list changed: App publishes it, dated at that time
        | ListChanged of tags: Tag list * content: string * publishedAt: DateTime
        /// App sends the list again, as it was published, to the app's relays and the account's
        | BroadcastList
        /// An author of the list was clicked: their page is wanted, in Home
        | OpenAuthor of AuthorId
        /// The event of the list is to be shown in Event Info: the newest Ndk holds
        | InspectList

    let init () = {
        Tags = []
        Content = ""
        PublishedAt = None
        Status = AccountList.Searching
        Filter = ""
        NewFollow = ""
        Refusal = None
        Unfollowed = None
        Delivery = None
    }

    /// Whether the list can be changed: not while the account's own may still arrive, as the list
    /// published would replace it
    let isEditable (model: Model) = model.Status = AccountList.Searched

    /// Why the list cannot be changed now, if it cannot: an author's page says it on its Follow button
    let whyNotEditable (canPublish: bool) (model: Model) =
        if not canPublish then Some "This account has no secret key here: its follow list cannot be changed."
        elif not (isEditable model) then Some "Looking for your follow list on your relays: it can be changed once they answer."
        else None

    let follows (model: Model) = FollowList.follows model.Tags

    // The list is taken as published at once, so the next change is dated after it. The author
    // last unfollowed is forgotten once followed again, however.
    let private change (tags: Tag list) (model: Model) =
        if not (isEditable model) || tags = model.Tags then model, NoOp
        else
            let publishedAt = AccountList.publicationTime DateTime.UtcNow model.PublishedAt
            let unfollowed = model.Unfollowed |> Option.filter (fun (author, _) -> not (FollowList.isFollowing author tags))
            { model with Tags = tags; PublishedAt = Some publishedAt; Refusal = None; Delivery = None; Unfollowed = unfollowed },
            ListChanged (tags, model.Content, publishedAt)

    // The tags that follow an author: those they had when they were just unfollowed, with their
    // relay and petname, or else a new one
    let private followTags (author: AuthorId) (relay: string option) (model: Model) =
        match model.Unfollowed with
        | Some (unfollowed, removed) when AuthorId.equals unfollowed author && not (FollowList.isFollowing author model.Tags) ->
            model.Tags @ removed
        | _ -> FollowList.follow author relay model.Tags

    /// What a key typed is
    type Typed =
        | Blank
        | PublicKey of AuthorId * relay: string option
        | Secret
        | NotAKey

    /// Reads an npub, an nprofile (its first relay is where to find them) or a public key in hex,
    /// alone or after "nostr:"
    let parseKey (text: string) =
        let text = text.Trim()
        let text = if text.StartsWith("nostr:", StringComparison.OrdinalIgnoreCase) then text.Substring 6 else text
        if text = "" then Blank
        else
            match Shareable.decode text with
            | Some (NPub author) -> PublicKey (author, None)
            | Some (NProfile (author, relays)) -> PublicKey (author, List.tryHead relays)
            | Some (NSec _) -> Secret
            | Some _ -> NotAKey
            | None ->
                match AuthorId.parse (text.ToLowerInvariant()) with
                | Ok author -> PublicKey (author, None)
                | Error _ -> NotAKey

    let update (msg: Msg) (model: Model) : Model * ExternalMsg =
        match msg with
        | UpdateFilter text -> { model with Filter = text }, NoOp

        // The box reports the text the model gave it too, as when a refused key is cleared: that
        // must not clear the refusal
        | UpdateNewFollow text when text = model.NewFollow -> model, NoOp
        | UpdateNewFollow text -> { model with NewFollow = text; Refusal = None }, NoOp

        | AddFollow ->
            match parseKey model.NewFollow with
            | Blank -> model, NoOp
            | Secret ->
                // Not kept on screen: it gives whoever sees it the account
                { model with
                    NewFollow = ""
                    Refusal = Some "That is a secret key (nsec): it gives whoever has it your account. To follow someone, paste their public key (npub)." },
                NoOp
            | NotAKey ->
                { model with
                    Refusal = Some "That is not a public key: paste an npub, an nprofile or a key in hex. To follow someone by their address (name@domain), find them with Search and follow them on their page." },
                NoOp
            | PublicKey (author, _) when FollowList.isFollowing author model.Tags ->
                { model with Refusal = Some "You follow them already." }, NoOp
            | PublicKey (author, relay) ->
                let changed, external = change (followTags author relay model) model
                (if external = NoOp then changed else { changed with NewFollow = "" }), external

        | Follow (author, relay) ->
            change (followTags author relay model) model

        | Unfollow author ->
            let removed = model.Tags |> List.filter (fun tag -> FollowList.unfollow author [ tag ] |> List.isEmpty)
            let changed, external = change (FollowList.unfollow author model.Tags) model
            (if external = NoOp then changed else { changed with Unfollowed = Some (author, removed) }), external

        | FollowAgain ->
            match model.Unfollowed with
            | Some (author, _) when FollowList.isFollowing author model.Tags -> { model with Unfollowed = None }, NoOp
            | Some (author, _) -> change (followTags author None model) model
            | None -> model, NoOp

        | ShowAuthor author -> model, OpenAuthor author

        | ShowInfo ->
            if model.PublishedAt.IsSome then model, InspectList else model, NoOp

        | Broadcast ->
            if model.PublishedAt.IsSome then model, BroadcastList else model, NoOp

        | ListReceived event ->
            // Not an older version, from a relay that did not have the latest
            if AccountList.isNewer event model.PublishedAt then
                { model with Tags = event.Tags; Content = event.Content; PublishedAt = Some event.CreatedAt }, NoOp
            else
                model, NoOp

        | SearchEnded -> { model with Status = AccountList.Searched }, NoOp

        | DeliveryChanged text -> { model with Delivery = Some text }, NoOp

    // ---- View ----

    // A line of text, hidden when there is none. Every child is always there: FuncUI matches
    // children by position, and a shift would make a new text box, which loses the focus.
    let private note (color: IBrush) (text: string option) : IView =
        // Not Attrs.caption, which has a foreground: of two, a patch keeps the first
        TextBlock.create (Attrs.wrappedText @ [
            TextBlock.fontSize FontSizes.small
            TextBlock.dock Dock.Top
            TextBlock.margin (Spacing.bottom 8.0)
            TextBlock.foreground color
            TextBlock.text (text |> Option.defaultValue "")
            TextBlock.isVisible text.IsSome
        ])

    /// The list, newest follows first, with a box to follow a key, a filter, Info and Broadcast.
    /// Its rows are those of a list's own page (`EventLists`), with Unfollow. `canPublish`: the
    /// account has its secret key here. `profileOf` gives the profile an author is drawn with, and
    /// `followed` whether their picture has the badge (`Feed.follows`).
    let view (model: Model) (canPublish: bool) (profileOf: AuthorId -> UserProfile option) (followed: AuthorId -> bool) dispatch : IView =
        let editable = canPublish && isEditable model
        let follows = follows model
        let rows = EventLists.followRows follows profileOf model.Filter editable (fun _ -> false) followed
        DockPanel.create [
            // As the other tabs leave room for their scroll bar
            DockPanel.margin (Thickness(0.0, 0.0, EventLists.rowRoom, 0.0))
            DockPanel.children [
                Border.create [
                    Border.dock Dock.Top
                    Border.margin (Spacing.bottom 10.0)
                    Border.child (
                        EventLists.settingsHeader (if model.PublishedAt.IsSome then $"Following ({follows.Length})" else "Following") [
                            EventLists.infoButton "follows" model.PublishedAt.IsSome (fun () -> dispatch ShowInfo)
                            Button.create [
                                Button.content "Broadcast"
                                Button.isEnabled model.PublishedAt.IsSome
                                Builder.AttrBuilder<Button>.CreateProperty<bool>(ToolTip.ShowOnDisabledProperty, true, ValueNone)
                                ToolTip.tip (
                                    if model.PublishedAt.IsSome then
                                        "Send your list again, as it was published, to the app's relays and to those of your relay list: the relays that lost it or never had it get it."
                                    else
                                        "There is no list of yours to send.")
                                Button.onClick (fun _ -> dispatch Broadcast)
                            ]
                        ])
                ]
                note Colors.muted (Some (
                    "Your follow list (NIP-02), published on your relays. The accounts you follow make your home feed, "
                    + "and other clients use the list too: each change here publishes the whole list again. Newest "
                    + "follows first. An author's page has Follow and Unfollow too."))

                // Right under the description: the texts after it, shown or not, cannot move it
                DockPanel.create [
                    DockPanel.dock Dock.Top
                    DockPanel.margin (Spacing.bottom 8.0)
                    DockPanel.children [
                        Button.create [
                            Button.dock Dock.Right
                            Button.content "Follow"
                            Button.margin (Thickness(10.0, 0.0, 0.0, 0.0))
                            Button.isEnabled (editable && model.NewFollow.Trim() <> "")
                            Button.onClick (fun _ -> dispatch AddFollow)
                        ]
                        TextBox.create [
                            TextBox.placeHolderText "Follow someone: their npub, nprofile or public key in hex"
                            TextBox.text model.NewFollow
                            TextBox.isEnabled editable
                            TextBox.onTextChanged (UpdateNewFollow >> dispatch)
                            TextBox.onKeyDown (fun e ->
                                if e.Key = Avalonia.Input.Key.Enter then
                                    dispatch AddFollow)
                        ]
                    ]
                ]
                note Colors.error model.Refusal

                note Colors.warning (
                    if canPublish then None
                    else Some "This account has no secret key here: its list can be seen and broadcast, not changed.")

                note Colors.muted (
                    match model.Status, model.PublishedAt with
                    | AccountList.Searching, None -> Some "Looking for your follow list on your relays…"
                    | AccountList.Searching, Some _ -> Some "Looking for a newer version of your list on your relays: it can be changed once they answer."
                    | AccountList.Searched, None -> Some "Your relays have no follow list of yours. The accounts you follow start one."
                    | AccountList.Searched, Some published when follows.IsEmpty -> Some $"Your list, published {Common.fullDate published}, follows no one."
                    | AccountList.Searched, Some published -> Some $"Published {Common.fullDate published}.")

                // The author last unfollowed, until they are followed again or the page changes
                DockPanel.create [
                    DockPanel.dock Dock.Top
                    DockPanel.margin (Spacing.bottom 8.0)
                    DockPanel.isVisible (editable && model.Unfollowed |> Option.exists (fun (author, _) -> not (FollowList.isFollowing author model.Tags)))
                    DockPanel.children [
                        Button.create [
                            Button.dock Dock.Right
                            Button.content "Follow again"
                            Button.padding (Thickness(10.0, 4.0))
                            Button.onClick (fun _ -> dispatch FollowAgain)
                        ]
                        TextBlock.create (Attrs.caption @ Attrs.ellipsisText @ [
                            TextBlock.verticalAlignment VerticalAlignment.Center
                            TextBlock.text (
                                match model.Unfollowed with
                                | Some (author, _) -> $"You unfollowed {EventLists.displayName author (profileOf author)}."
                                | None -> "")
                        ])
                    ]
                ]

                note Colors.muted model.Delivery

                Border.create [
                    Border.dock Dock.Top
                    Border.margin (Spacing.bottom 10.0)
                    Border.isVisible (not follows.IsEmpty)
                    Border.child (EventLists.followFilter model.Filter (not follows.IsEmpty) (UpdateFilter >> dispatch))
                ]

                note Colors.muted (
                    if not follows.IsEmpty && rows.IsEmpty then Some $"No one in your list matches “{model.Filter.Trim()}”."
                    else None)

                ScrollViewer.create [
                    // Past the right edge of the rest, as far as the rows leave room for its scroll bar
                    ScrollViewer.margin (Thickness(0.0, 0.0, -EventLists.rowRoom, 0.0))
                    ScrollViewer.verticalScrollBarVisibility Primitives.ScrollBarVisibility.Auto
                    ScrollViewer.content (EventLists.followRowsView (ShowAuthor >> dispatch) (Unfollow >> dispatch) rows)
                ]
            ]
        ]
