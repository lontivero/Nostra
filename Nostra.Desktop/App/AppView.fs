namespace Nostra.Desktop

open System
open Avalonia.Controls
open Avalonia.FuncUI.DSL
open Avalonia.Layout
open Avalonia.Media
open Nostra
open Nostra.Client.Request
open Nostra.Desktop.Domain
open Nostra.Desktop.Infrastructure
open Nostra.Desktop.Store
open Styles

/// The window's content: the sidebar, Home's columns with the pages of the sidebar's menu, and
/// the relay traffic panel
module AppView =
    open NostrService
    open global.Elmish
    open App
    open AppPublishing

    /// Home before an account is added: there is no feed to show, and the form to add one
    let private welcomeView (navigation: Navigation.Model) dispatch : Avalonia.FuncUI.Types.IView =
        StackPanel.create [
            StackPanel.orientation Orientation.Vertical
            StackPanel.horizontalAlignment HorizontalAlignment.Center
            StackPanel.verticalAlignment VerticalAlignment.Center
            StackPanel.width 420.0
            StackPanel.spacing 12.0
            StackPanel.children [
                TextBlock.create (Attrs.heading @ [
                    TextBlock.horizontalAlignment HorizontalAlignment.Center
                    TextBlock.text "Welcome to Nostra"
                ])
                TextBlock.create (Attrs.caption @ Attrs.wrappedText @ [
                    TextBlock.textAlignment TextAlignment.Center
                    TextBlock.text "Add an account to see its feed: its nsec to read and publish, or its npub, hex public key or NIP-05 address to read only."
                ])
                Navigation.addAccountForm "nsec, npub, hex public key or NIP-05 address" navigation (NavigationMsg >> dispatch)
            ]
        ]

    /// Whether an account follows an author
    let private follows (model: Model) (account: AuthorId) (author: AuthorId) =
        Feed.accountView account model.Home.Feed |> Option.exists (fun view -> view.Followed.Contains (authorIdToBytes author))

    /// Why an account cannot send private messages: none when it can
    let private whyCannotMessage (account: AuthorId) (model: Model) =
        match accountOf account model, sessionOf account model with
        | None, _ | _, None -> Some "Add an account to send private messages."
        // Messages are sealed and signed with it
        | Some ({ SecretKey = None } as account), _ -> Common.needsSecretKey (Account.signing account) "send private messages"
        | Some _, Some session ->
            match RelayTagList.known session.Settings.MessageRelays with
            | None -> Some "Looking for your relays for private messages on your relays…"
            | Some [] -> Some "You have no relays for private messages (kind 10050): no one could answer you, and your other clients would not have what you send. Add them in your Settings > Relays."
            | Some _ -> None

    /// A relay's status in the last relay snapshot
    let private relayStatusOf (model: Model) (relay: string) =
        NdkClient.statusIn model.RelayStatuses relay |> Option.defaultValue RelayDisconnected

    /// An account's page of the sidebar, in its column of Home's, with what the column's head has
    /// besides its title (`HomeView.view`'s `menuPage`), drawn with the column's feed (`feed`): its
    /// cards act as the account, or as the one each is set to. Its Home is its feed's column.
    let private menuPageView (model: Model) dispatch (feed: Feed.Model) (account: AuthorId) (page: AppPage) (frame: Common.ColumnFrame) : Avalonia.FuncUI.Types.IView =
        match sessionOf account model with
        | None -> TextBlock.create [] :> Avalonia.FuncUI.Types.IView
        | Some session ->
        match page with
        | NotificationsPage ->
            Notifications.view model.Store feed (Some account) session.Notifications frame
                (fun msg -> dispatch (FromNotifications (account, msg))) (fun msg -> dispatch (NotificationsMsg (account, msg)))

        | MessagesPage ->
            let relaysMissing = RelayTagList.known session.Settings.MessageRelays = Some []
            Messages.view model.Store feed (follows model account) (whyCannotMessage account model) relaysMissing session.Messages frame
                (fun msg -> dispatch (FromMessages (account, msg))) (fun msg -> dispatch (MessagesMsg (account, msg)))

        | ArticlesPage ->
            NoteList.articlesView model.Store feed (Some account) session.Articles frame
                (fun msg -> dispatch (FromArticles (account, msg))) (fun msg -> dispatch (ArticlesMsg (account, msg)))

        | BookmarksPage ->
            Bookmarks.view model.Store feed (Some account) (Feed.signingAs account model.Home.Feed) session.Bookmarks frame
                (fun msg -> dispatch (FromBookmarks (account, msg))) (fun msg -> dispatch (BookmarksMsg (account, msg)))

        | SearchPage ->
            Search.view model.Store feed (follows model account) session.Search (isConnectedToAnyRelay model) frame
                (fun msg -> dispatch (FromSearch (account, msg))) (fun msg -> dispatch (SearchMsg (account, msg)))

        | SettingsPage ->
            let followed = Feed.accountView account model.Home.Feed |> Option.map _.Followed |> Option.defaultValue Set.empty
            Settings.view Settings.AccountSettings session.Settings (accountOf account model) model.AccountsFile model.Store feed followed (Home.homeFeedOf account model.Home) (relayStatusOf model) frame
                (fun msg -> dispatch (SettingsMsg (account, msg)))

        | HomePage -> TextBlock.create [] :> Avalonia.FuncUI.Types.IView

    /// The app's settings, in their column of Home's: the same for every account
    let private appSettingsView (model: Model) dispatch (frame: Common.ColumnFrame) : Avalonia.FuncUI.Types.IView =
        Settings.view Settings.AppSettings model.AppSettings None model.AccountsFile model.Store model.Home.Feed Set.empty None (relayStatusOf model) frame (AppSettingsMsg >> dispatch)

    /// What an author's or a relay's page acting as an account shows of its lists, and whether
    /// they can change
    let private listsOf (model: Model) (account: AuthorId) : HomeView.AccountLists =
        match sessionOf account model with
        | Some session ->
            let signing = Feed.signingAs account model.Home.Feed
            { FollowBlocked = Follows.whyNotEditable signing session.Settings.Follows
              Relays = AccountRelays.relays session.Settings.AccountRelays
              RelaysBlocked = AccountRelays.whyNotEditable signing session.Settings.AccountRelays
              MuteBlocked = MuteEditor.whyNotEditable signing session.Settings.Mutes }
        | None ->
            { FollowBlocked = Some "This is not one of your accounts."; Relays = []; RelaysBlocked = Some "This is not one of your accounts."; MuteBlocked = Some "This is not one of your accounts." }

    /// The content area: Home's columns, every account's pages of the sidebar among them
    let private contentView (model: Model) dispatch =
        // Without an account there is no feed: the form to add one takes its place, beside
        // the columns Search opened
        let welcome = if model.Navigation.Accounts.IsEmpty then Some (welcomeView model.Navigation dispatch) else None
        HomeView.view model.Store model.Home (fun account -> accountProofOfWork account model) model.Mining model.AppSettings.Relays.Relays
            (fun author -> writeRelaysOf (Some author) model) (listsOf model) welcome (menuPageView model dispatch) (appSettingsView model dispatch) (HomeMsg >> dispatch)

    let view (model: Model) dispatch =
        DockPanel.create [
            DockPanel.background Colors.contentBackground
            DockPanel.children [
                // Left sidebar with navigation: each account, its new notifications while their
                // column is not open, and the unread messages of its chats, the page shown or not
                let unreadOf (account: AuthorId) =
                    match sessionOf account model with
                    | Some session ->
                        let mutes = Feed.accountView account model.Home.Feed |> Option.map _.Mutes |> Option.defaultValue Mutes.none
                        (if Home.showsPage account NotificationsPage model.Home then 0 else Notifications.unread mutes session.Notifications),
                        Messages.unread (follows model account) session.Messages
                    | None -> 0, 0
                // What its right click chooses its Home to show: its tag feeds, by title
                let feedsOf (account: AuthorId) : Navigation.AccountFeeds =
                    { Tagged =
                        sessionOf account model
                        |> Option.map (fun session -> TagFeeds.sets session.Settings.TagFeeds |> List.map (fun set -> set.Identifier, set.Title))
                        |> Option.defaultValue []
                      Shown = Home.homeFeedOf account model.Home }
                // Its icons alone while Home shows more columns than two, which take the room
                let compact = Home.wantsRoom model.Home
                Navigation.view model.Navigation model.Stats (model.AppSettings.Pictures.ProfilePictures <> DoNotDisplay) unreadOf feedsOf model.Traffic.Open
                    (fun account page -> Home.showsPage account page model.Home) (Home.columnOfAppSettings model.Home).IsSome compact (NavigationMsg >> dispatch)

                // Main content area, under the prompt that unlocks the locked accounts and over
                // the relay traffic panel. Their places are there, empty while they are closed.
                Grid.create [
                    Grid.rowDefinitions "Auto,*,Auto"
                    Grid.children [
                        Border.create [
                            Grid.row 1
                            Border.child (contentView model dispatch)
                        ]
                        Border.create [
                            Grid.row 2
                            if model.Traffic.Open then
                                // Whom a subscription the app made is for
                                let ownerOf (subscription: SubscriptionId) =
                                    match model.Ndk.Owners.TryGetValue subscription with
                                    | true, Some account -> Some $"For {SubscriptionViews.authorName model.Store account}"
                                    | true, None -> Some "For the app"
                                    | _ -> None
                                Border.child (TrafficPanel.view model.Store model.RelayStatuses ownerOf model.Traffic (TrafficMsg >> dispatch))
                        ]
                        // Last, so the controls before it keep their places (FuncUI matches by position)
                        Border.create [
                            Grid.row 0
                            Border.child (Unlock.view (model.Navigation.Accounts |> List.filter Account.isLocked) model.Unlock (UnlockMsg >> dispatch))
                        ]
                    ]
                ]
            ]
        ]
