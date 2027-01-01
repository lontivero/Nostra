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
        /// The list as published: a change adds or removes "p" tags and keeps the rest (the
        /// relays and petnames of the others, tags of other kinds, and the content, where old
        /// clients put their relays)
        List: PublishedList.Model
        /// What the list shown is filtered by
        Filter: string
        /// The key being typed
        NewFollow: string
        /// Why the key typed was not followed
        Refusal: string option
        /// The author last unfollowed, with the tags that followed them, to follow them again
        Unfollowed: (AuthorId * Tag list) option
    }

    type Msg =
        | UpdateFilter of string
        | UpdateNewFollow of string
        | AddFollow
        /// From an author's page too, with a relay where to find them
        | Follow of AuthorId * relay: string option
        | Unfollow of AuthorId
        | FollowAgain
        | ShowAuthor of AuthorId * Opening
        | Broadcast
        /// Info: the list as the event it is, in Event Info
        | ShowInfo of Opening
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
        | OpenAuthor of AuthorId * Opening
        /// The event of the list is to be shown in Event Info: the newest Ndk holds
        | InspectList of Opening

    let init () = {
        List = PublishedList.init ()
        Filter = ""
        NewFollow = ""
        Refusal = None
        Unfollowed = None
    }

    /// What the list's head says
    let texts: PublishedList.Texts = {
        Title = "Following"
        Name = "follow list"
        InfoKey = "follows"
        Description =
            "Your follow list (NIP-02), published on your relays. The accounts you follow make your home feed, "
            + "and other clients use the list too: each change here publishes the whole list again. Newest "
            + "follows first. An author's page has Follow and Unfollow too."
        NoList = "Your relays have no follow list of yours. The accounts you follow start one."
        Empty = "follows no one."
        Broadcast =
            Some "Send your list again, as it was published, to the app's relays and to those of your relay list: the relays that lost it or never had it get it." }

    /// Why the list cannot be changed now, if it cannot: an author's page says it on its Follow button
    let whyNotEditable (signing: Signing) (model: Model) =
        PublishedList.whyNotEditable signing texts.Name model.List

    let follows (model: Model) = FollowList.follows model.List.Tags

    // The author last unfollowed is forgotten once followed again
    let private change (tags: Tag list) (model: Model) =
        match PublishedList.change tags model.List.Content model.List with
        | None -> model, NoOp
        | Some (list, publishedAt) ->
            let unfollowed = model.Unfollowed |> Option.filter (fun (author, _) -> not (FollowList.isFollowing author tags))
            { model with List = list; Refusal = None; Unfollowed = unfollowed },
            ListChanged (tags, list.Content, publishedAt)

    // The tags that follow an author: those they had when they were just unfollowed, with their
    // relay and petname, or else a new one
    let private followTags (author: AuthorId) (relay: string option) (model: Model) =
        match model.Unfollowed with
        | Some (unfollowed, removed) when AuthorId.equals unfollowed author && not (FollowList.isFollowing author model.List.Tags) ->
            model.List.Tags @ removed
        | _ -> FollowList.follow author relay model.List.Tags

    let update (msg: Msg) (model: Model) : Model * ExternalMsg =
        match msg with
        | UpdateFilter text -> { model with Filter = text }, NoOp

        // The box reports the text the model gave it too, as when a refused key is cleared: that
        // must not clear the refusal
        | UpdateNewFollow text when text = model.NewFollow -> model, NoOp
        | UpdateNewFollow text -> { model with NewFollow = text; Refusal = None }, NoOp

        | AddFollow ->
            match TypedKey.read model.NewFollow with
            | TypedKey.Blank -> model, NoOp
            | TypedKey.Secret _ | TypedKey.Encrypted _ ->
                // Not kept on screen: it gives whoever sees it the account
                { model with NewFollow = ""; Refusal = Some (TypedKey.secretRefusal "follow someone") }, NoOp
            | TypedKey.OtherCode | TypedKey.NotAKey ->
                { model with
                    Refusal = Some "That is not a public key: paste an npub, an nprofile or a key in hex. To follow someone by their address (name@domain), find them with Search and follow them on their page." },
                NoOp
            | TypedKey.Public (author, _) when FollowList.isFollowing author model.List.Tags ->
                { model with Refusal = Some "You follow them already." }, NoOp
            // An nprofile's first relay is where to find them
            | TypedKey.Public (author, relays) ->
                let changed, external = change (followTags author (List.tryHead relays) model) model
                (if external = NoOp then changed else { changed with NewFollow = "" }), external

        | Follow (author, relay) ->
            change (followTags author relay model) model

        | Unfollow author ->
            let removed = model.List.Tags |> List.filter (fun tag -> FollowList.unfollow author [ tag ] |> List.isEmpty)
            let changed, external = change (FollowList.unfollow author model.List.Tags) model
            (if external = NoOp then changed else { changed with Unfollowed = Some (author, removed) }), external

        | FollowAgain ->
            match model.Unfollowed with
            | Some (author, _) when FollowList.isFollowing author model.List.Tags -> { model with Unfollowed = None }, NoOp
            | Some (author, _) -> change (followTags author None model) model
            | None -> model, NoOp

        | ShowAuthor (author, opening) -> model, OpenAuthor (author, opening)

        | ShowInfo opening ->
            if PublishedList.isPublished model.List then model, InspectList opening else model, NoOp

        | Broadcast ->
            if PublishedList.isPublished model.List then model, BroadcastList else model, NoOp

        | ListReceived event -> { model with List = PublishedList.receive event model.List }, NoOp

        | SearchEnded -> { model with List = PublishedList.searchEnded model.List }, NoOp

        | DeliveryChanged text -> { model with List = PublishedList.delivered text model.List }, NoOp

    // ---- View ----

    /// The list, newest follows first, with a box to follow a key, a filter, Info and Broadcast.
    /// Its rows are those of a list's own page (`EventLists`), with Unfollow. `signing`: whether the
    /// account has its secret key here. `profileOf` gives the profile an author is drawn with, and
    /// `followed` whether their picture has the badge (`Feed.follows`).
    let view (model: Model) (signing: Signing) (profileOf: AuthorId -> UserProfile option) (followed: AuthorId -> bool) dispatch : IView =
        let blocked = whyNotEditable signing model
        let editable = blocked.IsNone
        let follows = follows model
        let rows = EventLists.followRows follows profileOf model.Filter editable (fun _ -> false) followed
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
                        PublishedList.header texts follows.Length (PublishedList.isPublished model.List) (ShowInfo >> dispatch) (fun () -> dispatch Broadcast)
                        Common.note Colors.muted (Some texts.Description)
                        // Right under the description: the lines after it, shown or not, cannot move it
                        PublishedList.addBox texts "Follow" "Follow someone: their npub, nprofile or public key in hex" model.NewFollow blocked
                            (UpdateNewFollow >> dispatch) (fun () -> dispatch AddFollow)
                        Common.note Colors.error model.Refusal
                        PublishedList.blockedNote blocked signing model.List.Status
                        PublishedList.statusNote texts follows.IsEmpty model.List
                        // The author last unfollowed, until they are followed again or the page changes
                        PublishedList.undoLine
                            (match model.Unfollowed with
                             | Some (author, _) when editable && not (FollowList.isFollowing author model.List.Tags) ->
                                 Some $"You unfollowed {EventLists.displayName author (profileOf author)}."
                             | _ -> None)
                            "Follow again" (fun () -> dispatch FollowAgain)
                        Common.note Colors.muted model.List.Delivery
                        Border.create [
                            Border.isVisible (not follows.IsEmpty)
                            Border.child (EventLists.followFilter model.Filter (not follows.IsEmpty) (UpdateFilter >> dispatch))
                        ]
                        Common.note Colors.muted (
                            if not follows.IsEmpty && rows.IsEmpty then Some $"No one in your list matches “{model.Filter.Trim()}”."
                            else None)
                    ]
                ]
                ScrollViewer.create [
                    Grid.row 1
                    // Past the right edge of the rest, as far as the rows leave room for its scroll bar
                    ScrollViewer.margin (Thickness(0.0, 0.0, -EventLists.rowRoom, 0.0))
                    ScrollViewer.verticalScrollBarVisibility Primitives.ScrollBarVisibility.Auto
                    ScrollViewer.content (EventLists.followRowsView (fun author opening -> dispatch (ShowAuthor (author, opening))) (Unfollow >> dispatch) rows)
                ]
            ]
        ]
