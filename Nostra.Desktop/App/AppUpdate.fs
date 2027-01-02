namespace Nostra.Desktop

open System
open Nostra
open Nostra.Client.Request
open Nostra.Desktop.Domain
open Nostra.Desktop.Infrastructure
open Nostra.Desktop.Store
open Styles

/// The app's `update`: each message to the part of the app it belongs to, then what follows every
/// update (the accounts saved, the relays' documents asked for, the feed told of the accounts,
/// the pages followed)
module AppUpdate =
    open NostrService
    open global.Elmish
    open App
    open AppFeeds
    open AppAuthors
    open AppNotifications
    open AppMessages
    open AppPages

    /// Each message to the part of the app it belongs to
    let private updateModel (msg: Msg) (model: Model) : Model * Cmd<Msg> =
        match msg with
        | EventSent _ | MinePublication _ | PublicationMined _ | PublishResult _ ->
            AppPublishing.update msg model
        | NostrContactsReceived _ | MetadataEoseReceived _ | FeedNotesAnswered _ ->
            AppFeeds.update msg model
        | QueueProfileFetches _ | FetchQueuedProfiles | NostrProfileReceived _
        | StoredProfileLoaded _ | ProfileImageFetched _ ->
            AppAuthors.update msg model
        | NotificationsMsg _ | NotificationReceived _ | StoredNotificationsFound _
        | QueueNotifiedNotes _ | FetchQueuedNotifiedNotes | FromNotifications _ ->
            AppNotifications.update msg model
        | MessagesMsg _ | GiftWrapReceived _ | ChatMessagesOpened _ | MessageRelaysReceived _
        | MessageRelaysListed _ | MessageRelaysSearched _ | FromMessages _ | WriteTo _ ->
            AppMessages.update msg model
        | NavigationMsg _ | NostrRelayListReceived _ | NostrListReceived _ | AccountMetadataEnded _
        | AccountListsSearchEnded _ | StartSession | RemoveExpiredPictures | SetAccountKey _
        | AccountKeyResolved _ | AccountsUnlocked _ | UnlockMsg _ ->
            AppSessions.update msg model
        | ArticlesMsg _ | FromArticles _ | ArticlesWanted _ | NotesWanted _ | ListedNoteReceived _
        | NotesLoadEnded _ | NotesClosed _ ->
            AppNoteLists.update msg model
        | HomeMsg _ | NostrEventReceived _ | QueueNoteFetches _ | FetchQueuedNotes | RemoveAccount _ ->
            AppHome.update msg model
        | NotesWatched _ | CountsAnswered _ | CountsEventReceived _ ->
            AppCounts.update msg model
        | ThreadShown _ | ThreadClosed _ | EventInfoShown _ | EventInfoClosed | RelayShown _
        | RelayDocumentFetched _ | AuthorRelayHintsFound _ | AuthorShown _ | AuthorDetailsFound _
        | AuthorSearchEnded _ | AuthorClosed _ ->
            AppPages.update msg model
        | SearchMsg _ | LookupEventReceived _ | LookupEnded _ | SearchNoteFound _
        | SearchPersonFound _ | WordsSearchEnded _ | FromSearch _ ->
            AppSearch.update msg model
        | BookmarksMsg _ | FromBookmarks _ ->
            AppBookmarks.update msg model
        | SettingsMsg _ | AppSettingsMsg _ ->
            AppSettings.update msg model
        | NdkStateChanged _ | RelayLogged _ | UpdateStats _ | TrafficMsg _ | ConnectToAllRelays ->
            AppRelays.update msg model
        | StoreMsg storeMsg ->
            let newStore = StoreUpdate.update storeMsg model.Store
            { model with Store = newStore }, Cmd.none
        | SetStatusMessage message ->
            { model with StatusMessage = message }, Cmd.none

    /// Writes the accounts file when an update changed what is saved of the accounts: one was
    /// added, given or stripped of its secret key, or the compose box wrote as another
    let private saveAccounts (previous: Model) (model: Model, cmd: Cmd<Msg>) =
        let savedOf (model: Model) = Navigation.savedAccounts model.Home.Compose.Account model.Navigation
        // Most updates leave Navigation and the compose box's account as they were
        if (LanguagePrimitives.PhysicalEquality previous.Navigation model.Navigation && previous.Home.Compose.Account = model.Home.Compose.Account)
           || not (AccountStore.differ (savedOf previous) (savedOf model)) then
            model, cmd
        else
            match AccountStore.save model.AccountsFile (savedOf model) with
            | Ok () -> model, cmd
            | Error error ->
                let status = $"The accounts could not be saved: {error}"
                eprintfn "%s" status
                model, Cmd.batch [ cmd; Cmd.ofMsg (SetStatusMessage status) ]

    /// Asks the relays shown, in the settings and in Home's columns, for their information
    /// documents (NIP-11), for their icons and names: each once, until it answers or fails
    let private askRelayDocuments (model: Model, cmd: Cmd<Msg>) =
        let wanted =
            (model.AppSettings.Relays.Relays |> List.map _.Url)
            @ [ for session in model.Sessions.Values do
                    yield! AccountRelays.relays session.Settings.AccountRelays |> List.map _.Url
                    yield! RelayTagList.relays session.Settings.MessageRelays
                    yield! RelayTagList.relays session.Settings.SearchRelays ]
            @ Home.relaysShown model.Home
            |> List.filter (fun relay -> (DomainStore.relayDocument relay model.Store).IsNone)
            |> List.distinctBy RelayInformation.normalizeUrl
        if wanted.IsEmpty then
            model, cmd
        else
            { model with Store = wanted |> List.fold (fun store relay -> DomainStore.setRelayDocument relay DocumentLoading store) model.Store },
            Cmd.batch (cmd :: (wanted |> List.map fetchRelayDocumentOf))

    // What each version of the lists hides, holds and follows, computed once: `update` runs for
    // every message
    let private mutesOfList = System.Runtime.CompilerServices.ConditionalWeakTable<PrivateList.Model, Mutes>()
    let private bookmarkedOfList = System.Runtime.CompilerServices.ConditionalWeakTable<PrivateList.Model, Set<BookmarkList.Item>>()
    let private followedOfList = System.Runtime.CompilerServices.ConditionalWeakTable<AuthorId list, Set<byte[]>>()

    /// Wraps `updateModel`: the cards know every account they can act as (`Feed.AccountView`), in
    /// the sidebar's order: whether it can sign here, what its mute list hides
    /// (NIP-51), the notes and articles it bookmarked, why its lists cannot change, if they
    /// cannot, and whom it follows. The profiles of the authors an account mutes are asked for
    /// once for each version of its list: its Settings > Muted draws their pictures and names.
    let private withAccounts (model: Model, cmd: Cmd<Msg>) =
        let views, profileCmds =
            model.Navigation.Accounts
            |> List.indexed
            |> List.choose (fun (index, account) ->
                sessionOf account.PublicKey model
                |> Option.map (fun session ->
                    let signing = Account.signing account
                    let mutesList = session.Settings.Mutes.List
                    let seenBefore, _ = mutesOfList.TryGetValue mutesList
                    let profilesCmd =
                        if seenBefore then Cmd.none
                        else
                            match MuteEditor.authorsWanted session.Settings.Mutes with
                            | [] -> Cmd.none
                            | authors -> Cmd.ofMsg (HomeMsg (Home.FeedMsg (Feed.ProfilesWanted authors)))
                    let view : Feed.AccountView =
                        { Key = account.PublicKey
                          Name = account.Name
                          Picture = account.Picture
                          Signing = signing
                          Mutes = mutesOfList.GetValue(mutesList, fun _ -> MuteEditor.mutes session.Settings.Mutes)
                          Bookmarked = bookmarkedOfList.GetValue(session.Bookmarks.List, fun _ -> Bookmarks.bookmarked session.Bookmarks)
                          MuteBlocked = MuteEditor.whyNotEditable signing session.Settings.Mutes
                          BookmarksBlocked = Bookmarks.whyNotEditable signing session.Bookmarks
                          Followed = followedOfList.GetValue(account.Following, fun follows -> follows |> List.map AuthorId.toBytes |> Set.ofList)
                          // By its place in the sidebar, as its row there has it
                          Color = Colors.accountColorAt index (AuthorId.toBytes account.PublicKey) }
                    view, profilesCmd))
            |> List.unzip
        let cmd = Cmd.batch (cmd :: profileCmds)
        let feed = Feed.withAccounts views model.Home.Feed
        if obj.ReferenceEquals(feed, model.Home.Feed) then model, cmd
        else { model with Home = { model.Home with Feed = feed } }, cmd

    /// Wraps `updateModel`: Ndk logs in as each account (NIP-42) with its secret key, on the
    /// relays that want a login, and is told when an account is given its key, or stripped of
    /// it (`openSession` tells it as the session opens). The account's private messages are
    /// opened again with the key given, or closed without it, and its lists' private items read.
    let private followSecretKey (previous: Model) (model: Model, cmd: Cmd<Msg>) =
        if LanguagePrimitives.PhysicalEquality previous.Navigation model.Navigation then
            model, cmd
        else
            let keyOf (account: Account) = account.SecretKey |> Option.map SecretKey.toBytes
            let changed =
                model.Navigation.Accounts
                |> List.filter (fun after ->
                    match Navigation.account after.PublicKey previous.Navigation with
                    | Some before -> keyOf before <> keyOf after
                    | None -> false)
                |> List.filter (fun account -> (sessionOf account.PublicKey model).IsSome)
            changed
            |> List.fold (fun (model: Model, cmd) after ->
                NdkClient.setSigner after.PublicKey after.SecretKey model.Ndk
                let account = after.PublicKey
                let session = (sessionOf account model).Value
                let messages = { Messages.init (Some account) session.Messages.Read with IsShown = session.Messages.IsShown }
                // Its lists' private items (NIP-51) are read with the key given
                let storedLists =
                    [ Kind.MuteList; Kind.Bookmarks ]
                    |> List.choose (fun kind -> NdkClient.tryLatest kind account "" model.Ndk)
                    |> List.map (NostrListReceived >> Cmd.ofMsg)
                withSession { session with Messages = messages } model,
                Cmd.batch [
                    cmd
                    yield! storedLists
                    UICmd.ofAsyncPerform (storedMessages account after.SecretKey) model.Ndk (fun (messages, unopened) ->
                        ChatMessagesOpened (account, messages, unopened, true)) ]) (model, cmd)

    /// Wraps `updateModel`: what a feed or an account's page of the sidebar does as its column of
    /// Home's opens or closes. A feed is filled and subscribed as the first column that shows
    /// it opens, and its subscriptions close with the last. An account's notifications are seen:
    /// as their column opens, and what came while it was open as it closes. Its Messages reads
    /// the room shown while its column is open. Its Bookmarks asks for its notes as it opens, its
    /// Articles for the newest articles, and its Settings > Account reads its details then, not a
    /// second later.
    let private followPages (previous: Model) (model: Model, cmd: Cmd<Msg>) =
        if LanguagePrimitives.PhysicalEquality previous.Home.Columns model.Home.Columns then
            model, cmd
        else
            let feedsBefore = Home.feedsShown previous.Home |> List.map AuthorId.toHex |> Set.ofList
            let feedsAfter = Home.feedsShown model.Home
            let feedsOpened = feedsAfter |> List.filter (fun feedOf -> not (feedsBefore.Contains (AuthorId.toHex feedOf)))
            let feedsClosed =
                let after = feedsAfter |> List.map AuthorId.toHex |> Set.ofList
                Home.feedsShown previous.Home |> List.filter (fun feedOf -> not (after.Contains (AuthorId.toHex feedOf)))
            let model = feedsClosed |> List.fold (fun model feedOf -> stopFeed feedOf model) model
            let model, feedCmds =
                feedsOpened
                |> List.fold (fun (model, cmds) feedOf ->
                    let model, cmd = openFeed feedOf model
                    model, cmd :: cmds) (model, [])
            let before, after = Home.pagesShown previous.Home, Home.pagesShown model.Home
            let opened, closed = Set.difference after before, Set.difference before after
            // Each account's pages that opened or closed
            let pagesOf (pages: Set<string * AppPage>) (account: AuthorId) =
                let hex = AuthorId.toHex account
                pages |> Set.filter (fun (shown, _) -> shown = hex) |> Set.map snd
            model.Navigation.Accounts
            |> List.map _.PublicKey
            |> List.filter (fun account -> (sessionOf account model).IsSome)
            |> List.fold (fun (model, cmds) account ->
                let opened, closed = pagesOf opened account, pagesOf closed account
                if opened.IsEmpty && closed.IsEmpty then model, cmds
                else
                    let model, seenCmd =
                        if opened.Contains NotificationsPage then
                            updateNotifications account (Notifications.Opened DateTime.UtcNow) model
                        elif closed.Contains NotificationsPage then
                            updateNotifications account (Notifications.Left DateTime.UtcNow) model
                        else model, Cmd.none
                    let pageCmds = [
                        if opened.Contains MessagesPage then Cmd.ofMsg (MessagesMsg (account, Messages.PageShown))
                        if closed.Contains MessagesPage then Cmd.ofMsg (MessagesMsg (account, Messages.PageLeft))
                        if opened.Contains BookmarksPage then Cmd.ofMsg (BookmarksMsg (account, Bookmarks.Opened))
                        if closed.Contains BookmarksPage then Cmd.ofMsg (BookmarksMsg (account, Bookmarks.Left))
                        if opened.Contains ArticlesPage then Cmd.ofMsg (ArticlesWanted (account, None))
                        if opened.Contains SettingsPage then accountPageDetails model ]
                    model, seenCmd :: pageCmds @ cmds) (model, cmd :: feedCmds)
            |> fun (model, cmds) -> model, Cmd.batch cmds

    let update (msg: Msg) (model: Model) : Model * Cmd<Msg> =
        updateModel msg model |> followPages model |> saveAccounts model |> followSecretKey model |> askRelayDocuments |> withAccounts
