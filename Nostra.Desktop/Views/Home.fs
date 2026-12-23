namespace Nostra.Desktop

open Avalonia
open Avalonia.Controls
open Avalonia.Controls.Primitives
open Avalonia.FuncUI.DSL
open Avalonia.Layout
open Nostra
open Nostra.Desktop.Infrastructure
open Nostra.Desktop.Store
open Styles

module Home =

    type Model = {
        Feed: Feed.Model
        FollowedAuthors: Set<byte[]>  // Just the set of who is followed
        ComposeText: string
        // The note the compose box answers, when it is writing a reply
        ReplyingTo: FeedEvent option
    }

    type Msg =
        | FeedMsg of Feed.Msg
        | Follow of AuthorId
        | AddToFollowed of AuthorId  // Just adds to FollowedAuthors, no external message
        | Unfollow of AuthorId
        | ProfileUpdated of byte[] * UserProfile
        | UpdateComposeText of string
        | SendNote
        // Clears the compose box
        | CancelCompose
        // Turns the reply back into a note, keeping its text
        | CancelReply
        // A note or reply that could not be published goes back into the compose box
        | RestoreDraft of string * FeedEvent option

    type ExternalMsg =
        | NoOp
        | SubscribeToAuthor of AuthorId
        | RequestProfile of AuthorId
        | RequestEvents of EventId list
        | PublishNote of string
        | PublishReply of parent: FeedEvent * content: string
        | Repost of FeedEvent
        // A reply was started: what it takes to deliver it can be fetched while it is written
        | PrepareReply of FeedEvent
        | RequestUrlPreview of string
        | Batch of ExternalMsg list

    let rec private fromFeed (feedMsg: Feed.ExternalMsg) =
        match feedMsg with
        | Feed.NoOp -> NoOp
        | Feed.RequestProfile author -> RequestProfile author
        | Feed.RequestEvents eventIds -> RequestEvents eventIds
        | Feed.SubscribeAuthor author -> SubscribeToAuthor author
        | Feed.RequestUrlPreview url -> RequestUrlPreview url
        | Feed.StartReply parent -> PrepareReply parent
        | Feed.RequestRepost note -> Repost note
        | Feed.Batch feedMsgs -> Batch (List.map fromFeed feedMsgs)

    let init () = {
        Feed = Feed.init ()
        FollowedAuthors = Set.empty
        ComposeText = ""
        ReplyingTo = None
    }

    /// Home for another account: its feed and follows are dropped, and so is the draft, which
    /// must not be published as the other account
    let forAnotherAccount (model: Model) =
        { init () with Feed = Feed.forAnotherAccount model.Feed }

    let update (msg: Msg) (model: Model) : Model * ExternalMsg =
        match msg with
        | FeedMsg subMsg ->
            let newFeed, extMsg = Feed.update subMsg model.Feed
            let replyingTo =
                match extMsg with
                | Feed.StartReply parent -> Some parent
                | _ -> model.ReplyingTo
            { model with Feed = newFeed; ReplyingTo = replyingTo }, fromFeed extMsg

        | Follow author ->
            let bytes = NostrService.authorIdToBytes author
            let updatedFollowed = model.FollowedAuthors |> Set.add bytes
            // Also notify Feed about the follow
            let newFeed, _ = Feed.update (Feed.AuthorFollowed author) model.Feed
            { model with FollowedAuthors = updatedFollowed; Feed = newFeed }, SubscribeToAuthor author

        | AddToFollowed author ->
            let bytes = NostrService.authorIdToBytes author
            let updatedFollowed = model.FollowedAuthors |> Set.add bytes
            // Also notify Feed about the follow
            let newFeed, _ = Feed.update (Feed.AuthorFollowed author) model.Feed
            { model with FollowedAuthors = updatedFollowed; Feed = newFeed }, NoOp

        | Unfollow author ->
            let bytes = NostrService.authorIdToBytes author
            let updatedFollowed = model.FollowedAuthors |> Set.remove bytes
            // Also notify Feed about the unfollow
            let newFeed, _ = Feed.update (Feed.AuthorUnfollowed author) model.Feed
            { model with FollowedAuthors = updatedFollowed; Feed = newFeed }, NoOp

        | ProfileUpdated (authorBytes, profile) ->
            // Forward to Feed's profile cache
            let newFeed, _ = Feed.update (Feed.ProfileUpdated (authorBytes, profile)) model.Feed
            { model with Feed = newFeed }, NoOp

        | UpdateComposeText text ->
            { model with ComposeText = text }, NoOp

        | SendNote ->
            let text = model.ComposeText
            if text.Trim().Length > 0 then
                let publication =
                    match model.ReplyingTo with
                    | Some parent -> PublishReply (parent, text)
                    | None -> PublishNote text
                { model with ComposeText = ""; ReplyingTo = None }, publication
            else
                model, NoOp

        | CancelCompose ->
            { model with ComposeText = ""; ReplyingTo = None }, NoOp

        | CancelReply ->
            { model with ReplyingTo = None }, NoOp

        | RestoreDraft (text, replyingTo) ->
            { model with ComposeText = text; ReplyingTo = replyingTo }, NoOp

    /// Above the compose box while it writes a reply: the note it answers
    let private replyBanner (parent: FeedEvent) dispatch =
        let name =
            parent.AuthorName
            |> Option.defaultValue ((NostrService.formatAuthorId parent.Author)[..15] + "...")
        let excerpt =
            let oneLine = parent.Content.ReplaceLineEndings " "
            if oneLine.Length > 100 then oneLine.Substring(0, 97) + "..." else oneLine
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
                    TextBlock.text $"↩ Replying to {name}: {excerpt}"
                ])
            ]
        ]

    let private composeAreaView (model: Model) (canPublish: bool) dispatch =
        let isReply = model.ReplyingTo.IsSome
        Border.create [
            Border.padding Spacing.small
            Border.margin (Spacing.bottom 10.0)
            Border.cornerRadius Radius.medium
            Border.background Colors.cardBackground
            Border.child (
                DockPanel.create [
                    DockPanel.children [
                        StackPanel.create [
                            StackPanel.dock Dock.Bottom
                            StackPanel.orientation Orientation.Horizontal
                            StackPanel.horizontalAlignment HorizontalAlignment.Right
                            StackPanel.margin (Thickness(0.0, 10.0, 0.0, 0.0))
                            StackPanel.children [
                                if not canPublish then
                                    TextBlock.create (Attrs.caption @ [
                                        TextBlock.verticalAlignment VerticalAlignment.Center
                                        TextBlock.margin (Thickness(0.0, 0.0, 10.0, 0.0))
                                        TextBlock.text "Add your secret key in Settings > Account to publish"
                                    ])
                                Button.create [
                                    Button.content "Cancel"
                                    Button.margin (Thickness(0.0, 0.0, 10.0, 0.0))
                                    Button.isEnabled (model.ComposeText.Length > 0 || isReply)
                                    Button.onClick (fun _ -> dispatch CancelCompose)
                                ]
                                Button.create (Attrs.primaryButton @ [
                                    Button.content (if isReply then "Send reply" else "Send note")
                                    Button.isEnabled (canPublish && model.ComposeText.Trim().Length > 0)
                                    Button.onClick (fun _ -> dispatch SendNote)
                                ])
                            ]
                        ]
                        match model.ReplyingTo with
                        | Some parent -> replyBanner parent dispatch
                        | None -> ()
                        TextBox.create [
                            TextBox.acceptsReturn true
                            TextBox.minHeight 60.0
                            TextBox.maxHeight 150.0
                            TextBox.placeHolderText (if isReply then "Write your reply..." else "Type your message here...")
                            TextBox.text model.ComposeText
                            TextBox.onTextChanged (UpdateComposeText >> dispatch)
                        ]
                    ]
                ]
            )
        ]

    let private feedHeaderView (model: Model) dispatch =
        DockPanel.create [
            DockPanel.margin (Spacing.bottom 10.0)
            DockPanel.children [
                TextBlock.create (Attrs.subheading @ [
                    TextBlock.dock Dock.Left
                    TextBlock.text $"Feed ({model.Feed.Events.Length})"
                ])
            ]
        ]

    let private followedUsersPanelView (store: DomainStore) (model: Model) dispatch =
        // Get profiles for followed authors from DomainStore, falling back to Feed's cache
        let followedProfiles =
            model.FollowedAuthors
            |> Set.toList
            |> List.choose (fun authorBytes ->
                // Try DomainStore first
                store.ProfileCache
                |> Map.tryFind authorBytes
                |> Option.map (fun cached ->
                    // Convert to UserProfile for display
                    let profile: UserProfile = {
                        AuthorId = cached.Profile.AuthorId
                        Name = cached.Profile.Name
                        DisplayName = cached.Profile.DisplayName
                        About = cached.Profile.About
                        Picture = cached.Profile.Picture
                        PictureData = cached.PictureData
                        Nip05 = cached.Profile.Nip05
                    }
                    (authorBytes, profile))
                // Fall back to Feed's legacy cache
                |> Option.orElse (
                    model.Feed.ProfileCache
                    |> Map.tryFind authorBytes
                    |> Option.map (fun profile -> (authorBytes, profile))))

        Border.create [
            Border.dock Dock.Right
            Border.width Dimensions.followedPanelWidth
            Border.padding Spacing.small
            Border.background Colors.cardBackgroundAlt
            Border.child (
                DockPanel.create [
                    DockPanel.children [
                        TextBlock.create (Attrs.subheading @ [
                            TextBlock.dock Dock.Top
                            TextBlock.text $"Following ({model.FollowedAuthors.Count})"
                            TextBlock.margin (Spacing.bottom 10.0)
                        ])

                        ScrollViewer.create [
                            ScrollViewer.verticalScrollBarVisibility ScrollBarVisibility.Auto
                            ScrollViewer.content (
                                StackPanel.create [
                                    StackPanel.orientation Orientation.Vertical
                                    StackPanel.spacing 5.0
                                    StackPanel.children [
                                        for _, profile in followedProfiles do
                                            Border.create (Attrs.cardSmall @ [
                                                Border.child (
                                                    DockPanel.create [
                                                        DockPanel.children [
                                                            Button.create [
                                                                Button.dock Dock.Right
                                                                Button.content "x"
                                                                Button.padding (Thickness(5.0, 0.0))
                                                                Button.onClick (fun _ -> dispatch (Unfollow profile.AuthorId))
                                                            ]
                                                            TextBlock.create (Attrs.ellipsisText @ [
                                                                TextBlock.text (
                                                                    profile.DisplayName
                                                                    |> Option.orElse profile.Name
                                                                    |> Option.defaultValue (
                                                                        let npub = NostrService.formatAuthorId profile.AuthorId
                                                                        npub[..10] + "..."
                                                                    )
                                                                )
                                                            ])
                                                        ]
                                                    ]
                                                )
                                            ])
                                    ]
                                ]
                            )
                        ]
                    ]
                ]
            )
        ]

    let view (store: DomainStore) (model: Model) (canPublish: bool) dispatch =
        DockPanel.create [
            DockPanel.margin Spacing.small
            DockPanel.children [
                // Compose area at top
                Border.create [
                    Border.dock Dock.Top
                    Border.child (composeAreaView model canPublish dispatch)
                ]

                // Feed header
                Border.create [
                    Border.dock Dock.Top
                    Border.child (feedHeaderView model dispatch)
                ]

                // Feed content
                Feed.view store model.Feed (FeedMsg >> dispatch)
            ]
        ]
