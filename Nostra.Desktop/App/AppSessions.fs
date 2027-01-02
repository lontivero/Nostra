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
        // Its tag feeds, every version Ndk holds (Settings > Feeds keeps the newest of each), and
        // its deletions of them, whichever came first
        let storedSets =
            NdkClient.query
                [ Filter.all |> Filter.authors [ account ] |> Filter.kinds [ Kind.InterestSet ]
                  Filter.all |> Filter.authors [ account ] |> Filter.kinds [ Kind.Delete ] |> Filter.tags [ Tag ("k", [ string (int Kind.InterestSet) ]) ] ]
                model.Ndk
            |> List.map NostrListReceived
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
            yield! (storedAccountMsgs @ storedLists @ storedSets @ storedReactions) |> List.map Cmd.ofMsg
            // The relays answer at all-EOSE (AccountMetadataEnded), or not at all
            UICmd.ofAsyncPerform (fun () -> Async.Sleep 10000) () (fun () -> AccountListsSearchEnded account)
            UICmd.ofAsyncPerform (storedNotifications account) model.Ndk (fun found -> StoredNotificationsFound (account, found))
        ]

    /// Undoes `openSession`, and forgets the account: Ndk no longer logs in as it and closes its
    /// subscriptions (and the relays nothing else needs); its search of words, which goes to its
    /// search relays alone, is closed here. The sidebar drops it with its secret key, which
    /// `saveAccounts` then leaves out of the accounts file, and what the other files kept of it
    /// goes: its proof of work and client tag, its notifications seen, its messages read. Its
    /// columns close before (`AppHome`'s `RemoveAccount`).
    let closeSession (account: AuthorId) (model: Model) =
        match accountOf account model with
        | None -> model, Cmd.none
        | Some removed ->
            NdkClient.setSigner account None model.Ndk
            sessionOf account model
            |> Option.bind _.WordsSearch
            |> Option.iter (fun subscription -> NdkClient.unsubscribe subscription model.Ndk)
            NdkClient.removeAccount account model.Ndk
            let key = AuthorId.toHex account
            let settingsKept = model.ProofOfWork.ContainsKey key || model.WithoutClientTag.Contains key
            let closed =
                { model with
                    Navigation = Navigation.removeAccount account model.Navigation
                    Sessions = model.Sessions.Remove key
                    ProofOfWork = ProofOfWork.withAccount account 0 model.ProofOfWork
                    WithoutClientTag = ClientTagChoice.withAccount account true model.WithoutClientTag
                    NotificationsSeen = model.NotificationsSeen.Remove key
                    MessagesRead = model.MessagesRead.Remove key }
            // Each file only when it held something of the account
            let saved (what: string) (save: unit -> Result<unit, string>) =
                match save () with
                | Ok () -> Cmd.none
                | Error error ->
                    let status = $"{what} could not be saved: {error}"
                    eprintfn "%s" status
                    Cmd.ofMsg (SetStatusMessage status)
            closed,
            Cmd.batch [
                if settingsKept then saveSettings closed.SettingsFile (savedSettingsOf closed)
                if model.NotificationsSeen.ContainsKey key then
                    saved "What the notifications seen are" (fun () -> NotificationsStore.save closed.NotificationsFile closed.NotificationsSeen)
                if model.MessagesRead.ContainsKey key then
                    saved "What was read of the messages" (fun () -> MessagesStore.save closed.MessagesFile closed.MessagesRead)
                Cmd.ofMsg (SetStatusMessage $"Removed the account {removed.Name}")
            ]

    /// The accounts whose secret keys are saved with a password not typed yet, with their keys
    let lockedKeys (model: Model) =
        model.Navigation.Accounts
        |> List.choose (fun account ->
            match account.SecretKey, account.Encrypted with
            | None, Some encrypted -> Some (account.PublicKey, encrypted)
            | _ -> None)

    /// Tries a password on locked accounts (`locked`), off the UI thread: App answers
    /// `AccountsUnlocked`, for the unlock prompt or for an account's Settings (`fromSettingsOf`)
    let unlockWith (fromSettingsOf: AuthorId option) (password: string) (locked: (AuthorId * EncryptedSecretKey) list) =
        UICmd.ofAsyncEither (KeyPasswords.unlock password) locked
            (fun opened -> AccountsUnlocked (fromSettingsOf, opened))
            (fun error -> AccountsUnlocked (fromSettingsOf, locked |> List.map (fun (account, _) -> account, Error error.Message)))

    /// What an account that may have gone is called
    let private nameOf (account: AuthorId) (model: Model) =
        accountOf account model |> Option.map _.Name |> Option.defaultValue (formatAuthorId account)

    let private handleNavigationExternal (extMsg: Navigation.ExternalMsg) (model: Model) =
        match extMsg with
        | Navigation.NoOp -> model, Cmd.none
        | Navigation.RelayTrafficToggled -> model, Cmd.ofMsg (TrafficMsg TrafficPanel.Toggle)
        | Navigation.UnlockWanted -> model, Cmd.ofMsg (UnlockMsg Unlock.Show)
        // An nsec to encrypt, or an ncryptsec to open, to add its account
        | Navigation.ResolveAccountKey submission ->
            model,
            UICmd.ofAsyncEither KeyPasswords.resolve submission
                (Navigation.AccountKeyResolved >> NavigationMsg)
                (fun error -> NavigationMsg (Navigation.AccountKeyResolved (Error error.Message)))
        | Navigation.LookUpAccount address ->
            model,
            UICmd.ofAsyncPerform lookupNip05 address (fun found -> NavigationMsg (Navigation.AccountAddressResolved (address, found)))
        // What an account's Home shows, chosen by a right click on it: its column shows it
        | Navigation.FeedChosen (account, identifier) -> model, Cmd.ofMsg (HomeMsg (Home.ChooseFeed (account, identifier)))
        // Its Settings, on the tab of its tag feeds
        | Navigation.TagFeedsWanted account ->
            model,
            Cmd.batch [
                Cmd.ofMsg (SettingsMsg (account, Settings.SwitchTab Settings.FeedsTab))
                Cmd.ofMsg (HomeMsg (Home.OpenPage (account, SettingsPage, Home.AtEnd)))
            ]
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
            model,
            Cmd.batch [
                cmd
                Cmd.ofMsg (HomeMsg (Home.OpenPage (account, HomePage, Home.AtEnd)))
                Cmd.ofMsg (SetStatusMessage $"Added the account {nameOf account model}")
            ]
        // A new account, of a key made here: its feed follows no one yet, and its Settings >
        // Account has its key to copy and its profile to write
        | Navigation.AccountCreated account ->
            let model, cmd = openSession account model
            let model = { model with Home = Home.withNewAccount account model.Home }
            model,
            Cmd.batch [
                cmd
                Cmd.ofMsg (HomeMsg (Home.OpenPage (account, HomePage, Home.AtEnd)))
                Cmd.ofMsg (HomeMsg (Home.OpenPage (account, SettingsPage, Home.AtEnd)))
                Cmd.ofMsg (SetStatusMessage $"Created the account {nameOf account model}: keep a copy of its secret key")
            ]

    /// This part's messages: `AppUpdate.update` sends it only those
    let update (msg: Msg) (model: Model) : Model * Cmd<Msg> =
        match msg with
        | NavigationMsg subMsg ->
            let newNav, extMsg = Navigation.update subMsg model.Navigation
            handleNavigationExternal extMsg { model with Navigation = newNav }
        | UnlockMsg subMsg ->
            let unlock, extMsg = Unlock.update subMsg model.Unlock
            let model = { model with Unlock = unlock }
            match extMsg with
            | Unlock.NoOp -> model, Cmd.none
            | Unlock.UnlockWith password -> model, unlockWith None password (lockedKeys model)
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
                // Its tag feeds, and its deletions of them
                | Kind.InterestSet -> model, Cmd.ofMsg (toTagFeeds account (TagFeeds.SetReceived event))
                | Kind.Delete -> model, Cmd.ofMsg (toTagFeeds account (TagFeeds.DeletionReceived event))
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
        // `followSecretKey` tells Ndk, and opens the account's messages and private lists, when
        // the key it signs with changes; `saveAccounts` writes the file
        | SetAccountKey (account, secret, encrypted) ->
            { model with
                Navigation =
                    model.Navigation
                    |> Navigation.updateAccount account (fun account -> { account with SecretKey = secret; Encrypted = encrypted }) },
            Cmd.none
        | AccountKeyResolved (account, Ok (secret, encrypted)) ->
            let keyOwner = SecretKey.getPubKey secret
            let refused reason = model, Cmd.ofMsg (SettingsMsg (account, Settings.SecretKeyRefused reason))
            match accountOf account model with
            | Some shown when AuthorId.equals keyOwner shown.PublicKey ->
                model,
                Cmd.batch [
                    Cmd.ofMsg (SetAccountKey (account, Some secret, encrypted))
                    Cmd.ofMsg (SettingsMsg (account, Settings.SecretKeyAccepted))
                    Cmd.ofMsg (SetStatusMessage (if encrypted.IsSome then "Secret key saved encrypted with its password" else "Secret key loaded: you can publish"))
                ]
            | Some shown -> refused $"This key belongs to {formatAuthorId keyOwner}, not to this account ({formatAuthorId shown.PublicKey})."
            | None -> refused "There is no account to use the key with yet."
        | AccountKeyResolved (account, Error reason) ->
            model, Cmd.ofMsg (SettingsMsg (account, Settings.SecretKeyRefused reason))
        | AccountsUnlocked (fromSettingsOf, results) ->
            let opened = results |> List.choose (fun (account, opened) -> opened |> Result.toOption |> Option.map (fun secret -> account, secret))
            // Each account opened gets its key; one given its key meanwhile keeps it
            let model =
                opened
                |> List.fold (fun (model: Model) (account, secret) ->
                    { model with
                        Navigation =
                            model.Navigation
                            |> Navigation.updateAccount account (fun account ->
                                if account.SecretKey.IsNone then { account with SecretKey = Some secret } else account) }) model
            match fromSettingsOf with
            | None ->
                let failed = results |> List.choose (fun (account, opened) -> match opened with Error reason -> Some (nameOf account model, reason) | Ok _ -> None)
                model, Cmd.ofMsg (UnlockMsg (Unlock.Tried (opened |> List.map (fun (account, _) -> nameOf account model), failed)))
            | Some account ->
                match results |> List.tryFind (fun (opened, _) -> AuthorId.equals opened account) with
                | Some (_, Error reason) -> model, Cmd.ofMsg (SettingsMsg (account, Settings.SecretKeyRefused reason))
                | Some (_, Ok _) | None -> model, Cmd.ofMsg (SettingsMsg (account, Settings.SecretKeyAccepted))
        | _ -> model, Cmd.none
