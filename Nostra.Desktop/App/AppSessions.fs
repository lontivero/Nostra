namespace Nostra.Desktop

open System
open Nostra
open Nostra.Client.Request
open Nostra.Desktop.Domain
open Nostra.Desktop.Infrastructure
open Nostra.Desktop.Store

/// The accounts' sessions (`Session`), one for each account from startup or as it is added, and
/// what relays send of the accounts: their lists and relay lists
module AppSessions =
    open NostrService
    open global.Elmish
    open App
    open AppPublishing
    open AppFeeds
    open AppAuthors
    open AppNotifications
    open AppMessages

    /// A new session of an account: what it saw of its notifications and `read` of its messages
    let private newSession (account: AuthorId) (read: MessagesRead) (model: Model) : Session =
        { Account = account
          // Those that came after it last looked are new
          Notifications = Notifications.init (model.NotificationsSeen |> Map.tryFind (AuthorId.toHex account))
          Messages = Messages.init (Some account) (Some read)
          Bookmarks = Bookmarks.init ()
          Articles = NoteList.init FollowedArticles
          ArticlesLoad = None
          Search = Search.init ()
          Lookup = None
          WordsSearch = None
          Settings =
            { Settings.forAnotherAccount model.AppSettings with
                CurrentTab = Settings.AccountTab
                ProofOfWork = ProofOfWork.ofAccount account model.ProofOfWork
                NamesClient = ClientTagChoice.ofAccount account model.WithoutClientTag
                // Settings > Account: the account's page, which the relay snapshots keep up to date
                Profile = Some (Author.init account) }
          MessagesSubscription = None
          FollowListsAsked = Set.empty }

    /// Opens an account's session, once (an account that has one keeps it): Ndk keeps its
    /// relays connected and fetches its profile, contacts and relay list, and what tags it, its
    /// reactions and its private messages; what Ndk stored of it is sent now.
    let private openSession (account: AuthorId) (model: Model) =
        if (sessionOf account model).IsSome then model, Cmd.none else
        // Ndk connects the relays of the account's relay list, as it knows it now and as it changes
        NdkClient.addAccount account model.Ndk
        // And logs in as the account on the relays that want a login, when the app has its key
        // (before the subscriptions, which relays may refuse without it)
        NdkClient.setSigner account (secretOf account model) model.Ndk
        // Ndk keeps this subscription and sends it to every relay as it connects
        fetchAccountMetadata model.Ndk account
        // And these, of what tags the account, until the account is removed
        subscribeNotifications model.Ndk account
        // And its own reactions and deletions, which the note cards mark
        subscribeOwnReactions model.Ndk account
        // And its private messages (NIP-17), on its relays for them too, as Ndk knows them now:
        // made again when they change
        let messageRelays = messageRelaysOf account model.Ndk |> Option.defaultValue []
        let messagesSubscription = messagesSubscriptionId ()
        subscribeMessages model.Ndk account messageRelays messagesSubscription
        // What Ndk stored about the account is shown now: relays sending the same events
        // again are ignored by Ndk, so they only deliver newer versions.
        let storedAccountMsgs =
            match NdkClient.tryUser account model.Ndk with
            | Some user ->
                [ yield! user.Profile |> Option.map (fun profile -> StoredProfileLoaded (account, profile)) |> Option.toList
                  if not user.Relays.IsEmpty then
                      NostrRelayListReceived (account, user.Relays |> List.map (fun (uri, _) -> uri.OriginalString))
                  if not user.Contacts.IsEmpty then
                      NostrContactsReceived (account, user.Contacts) ]
            | None -> []
        // Its reactions, and its deletions of them: the reactions it deleted are left out, whatever
        // came first
        let storedReactions =
            NdkClient.query [ Filter.all |> Filter.authors [ account ] |> Filter.kinds [ Kind.Reaction; Kind.Delete ] ] model.Ndk
            |> List.choose (fun event ->
                match classifyEvent "" event with
                | ReactionEvent reaction -> Some (HomeMsg (Home.FeedMsg (Feed.ReactionReceived reaction)))
                | DeletionEvent (author, eventIds) -> Some (HomeMsg (Home.FeedMsg (Feed.ReactionsDeleted (author, eventIds))))
                | _ -> None)
        // Its media servers, follow list, relay list and profile: the newest Ndk holds
        let storedList kind = NdkClient.tryLatest kind account "" model.Ndk
        let storedLists =
            [ for kind in [ Kind.BlossomServerList; Kind.Contacts; Kind.RelayList; Kind.Metadata; Kind.SearchRelays; Kind.MuteList; Kind.Bookmarks ] do
                  yield! storedList kind |> Option.map NostrListReceived |> Option.toList
              yield! storedList Kind.DirectMessageRelays |> Option.map MessageRelaysReceived |> Option.toList ]
        // The messages sent before the app first opened the account's count as read
        let read, isNewRead =
            match model.MessagesRead |> Map.tryFind (AuthorId.toHex account) with
            | Some read -> read, false
            | None -> { Since = DateTime.UtcNow; Rooms = Map.empty }, true
        let model =
            withSession { newSession account read model with MessagesSubscription = Some (messagesSubscription, messageRelays) } model
        let model, savedRead = if isNewRead then saveMessagesRead account read model else model, Cmd.none
        model,
        Cmd.batch [
            savedRead
            UICmd.ofAsyncPerform (storedMessages account (secretOf account model)) model.Ndk (fun (messages, unopened) ->
                ChatMessagesOpened (account, messages, unopened, true))
            Cmd.ofMsg (SettingsMsg (account, Settings.ProfileMsg (Author.DetailsFound (account, authorDetails account (Some account) model))))
            yield! (storedAccountMsgs @ storedLists @ storedReactions) |> List.map Cmd.ofMsg
            // The relays answer at all-EOSE (AccountMetadataEnded), or not at all
            UICmd.ofAsyncPerform (fun () -> Async.Sleep 10000) () (fun () -> AccountListsSearchEnded account)
            UICmd.ofAsyncPerform (storedNotifications account) model.Ndk (fun found -> StoredNotificationsFound (account, found))
        ]

    let private handleNavigationExternal (extMsg: Navigation.ExternalMsg) (model: Model) =
        match extMsg with
        | Navigation.NoOp -> model, Cmd.none
        | Navigation.RelayTrafficToggled -> model, Cmd.ofMsg (TrafficMsg TrafficPanel.Toggle)
        | Navigation.LookUpAccount address ->
            model,
            UICmd.ofAsyncPerform lookupNip05 address (fun found -> NavigationMsg (Navigation.AccountAddressResolved (address, found)))
        // An account's page chosen in the sidebar: its column of Home's opens after the others,
        // or scrolls into view when it is open. What opening and closing it does is `followPages`'.
        | Navigation.PageChosen (account, page) ->
            let isOpen = Home.showsPage account page model.Home
            let pageCmd =
                match page with
                // Opened from the sidebar, Messages shows the list of chats; open, the chat shown
                | MessagesPage when not isOpen -> Cmd.ofMsg (MessagesMsg (account, Messages.CloseRoom))
                // Articles asks for the newest articles each time it is chosen, keeping the
                // older ones it loaded
                | ArticlesPage when isOpen -> Cmd.ofMsg (ArticlesWanted (account, None))
                | _ -> Cmd.none
            model, Cmd.batch [ pageCmd; Cmd.ofMsg (HomeMsg (Home.OpenPage (account, page, Home.AtEnd))) ]
        | Navigation.AppSettingsChosen -> model, Cmd.ofMsg (HomeMsg (Home.OpenAppSettings Home.AtEnd))
        // An account added: its session opens, and the welcome screen, if shown, turns into its
        // feed; else its feed opens
        | Navigation.AccountAdded account ->
            let model, cmd = openSession account model
            let model = { model with Home = Home.withNewAccount account model.Home }
            let name = accountOf account model |> Option.map _.Name |> Option.defaultValue (formatAuthorId account)
            model,
            Cmd.batch [
                cmd
                Cmd.ofMsg (HomeMsg (Home.OpenPage (account, HomePage, Home.AtEnd)))
                Cmd.ofMsg (SetStatusMessage $"Added the account {name}")
            ]

    /// This part's messages: `AppUpdate.update` sends it only those
    let update (msg: Msg) (model: Model) : Model * Cmd<Msg> =
        match msg with
        | NavigationMsg subMsg ->
            let newNav, extMsg = Navigation.update subMsg model.Navigation
            handleNavigationExternal extMsg { model with Navigation = newNav }
        | NostrRelayListReceived (author, relays) ->
            // Update DomainStore with relay list
            let newStore =
                if not relays.IsEmpty then
                    { model.Store with RelayLists = model.Store.RelayLists |> Map.add (AuthorId.toBytes author) relays }
                else
                    model.Store

            match accountOf author model with
            | Some _ ->
                // Update the account with relay list
                let newNav =
                    model.Navigation |> Navigation.updateAccount author (fun account -> { account with Relays = relays })
                { model with Store = newStore; Navigation = newNav },
                Cmd.ofMsg (SetStatusMessage $"Loaded {relays.Length} relays from account")
            | _ -> { model with Store = newStore }, Cmd.none
        | NostrListReceived event ->
            // To the session of the account it is of
            match sessionOf event.PubKey model with
            | Some session ->
                let account = session.Account
                match event.Kind with
                | Kind.BlossomServerList -> model, Cmd.ofMsg (toMediaServers account (MediaServers.ListReceived event))
                | Kind.Contacts -> model, Cmd.ofMsg (toFollows account (Follows.ListReceived event))
                | Kind.RelayList -> model, Cmd.ofMsg (toAccountRelays account (AccountRelays.ListReceived event))
                | Kind.Metadata -> model, Cmd.ofMsg (toProfileEditor account (ProfileEditor.ProfileReceived event))
                | Kind.SearchRelays -> model, Cmd.ofMsg (toSearchRelays account (RelayTagList.ListReceived event))
                // Read with the account's key: the private items of its mute list and bookmarks
                | Kind.MuteList ->
                    model, Cmd.ofMsg (toMutes account (MuteEditor.ListReceived (event, privateItemsOf (secretOf account model) event)))
                | Kind.Bookmarks ->
                    model, Cmd.ofMsg (BookmarksMsg (account, Bookmarks.ListReceived (event, privateItemsOf (secretOf account model) event)))
                | _ -> model, Cmd.none
            | _ -> model, Cmd.none
        // The relays answered for an account's lists, which can be changed from now on
        | AccountMetadataEnded subscription ->
            match NdkClient.subscriptionOwner subscription model.Ndk with
            | Some owner when (sessionOf owner model).IsSome -> model, accountListsSearched owner
            | _ -> model, Cmd.none
        | AccountListsSearchEnded account ->
            if (sessionOf account model).IsSome then
                model, accountListsSearched account
            else
                model, Cmd.none
        | StartSession ->
            // Before any relay connects. Ndk saves profile pictures unless told not to.
            NdkClient.setProfilePictureDownloads (model.AppSettings.Pictures.ProfilePictures = DisplayAndCache) model.Ndk
            // Every account is live: each has its session, which sends what Ndk stored of it.
            // Without an account there is no feed: the app waits for one to be added.
            let model, sessionCmds =
                model.Navigation.Accounts
                |> List.fold (fun (model, cmds) account ->
                    let model, cmd = openSession account.PublicKey model
                    model, cmd :: cmds) (model, [])
            // The feeds the columns show from the start: no column opened for them
            // (`followPages`). The follow lists the sessions send fill them again.
            let model, feedCmds =
                Home.feedsShown model.Home
                |> List.fold (fun (model, cmds) feedOf ->
                    let model, cmd = openFeed feedOf model
                    model, cmd :: cmds) (model, [])
            model, Cmd.batch (Cmd.ofMsg ConnectToAllRelays :: Cmd.ofMsg RemoveExpiredPictures :: List.rev sessionCmds @ List.rev feedCmds)
        | RemoveExpiredPictures ->
            // Off the UI thread. The app can stay open for days, so it looks again every hour.
            let remove () = async {
                do! Async.SwitchToThreadPool ()
                let removed = PictureCache.removeExpired PictureCache.defaultFolder DateTime.UtcNow
                if removed > 0 then printfn "[TRACE] Removed %d cached pictures kept long enough" removed
                do! Async.Sleep (TimeSpan.FromHours 1.0)
            }
            model, UICmd.ofAsyncPerform remove () (fun () -> RemoveExpiredPictures)
        | SetAccountSecretKey (account, secret) ->
            { model with
                Navigation = model.Navigation |> Navigation.updateAccount account (fun account -> { account with SecretKey = secret }) },
            Cmd.none
        | _ -> model, Cmd.none
