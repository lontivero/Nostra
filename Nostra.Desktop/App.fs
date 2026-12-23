namespace Nostra.Desktop

open System
open Avalonia.Controls
open Avalonia.FuncUI.DSL
open Avalonia.Threading
open Nostra
open Nostra.Desktop.Domain
open Nostra.Desktop.Infrastructure
open Nostra.Desktop.Store
open Styles

module App =
    open NostrService
    open global.Elmish

    /// An event the user published: the relays it went to (by relay key) and their answers
    type Delivery = {
        What: string
        Relays: Set<string>
        Accepted: Set<string>
        Refused: Set<string>
        LastRefusal: string option
    }

    // Composed model from all feature modules.
    // FuncUI skips a render when the model equals the previous one; by reference, that check is
    // instant, where comparing by value would compare every cached profile picture byte by byte.
    [<ReferenceEquality>]
    type Model = {
        Store: DomainStore                      // Centralized domain state
        Ndk: NdkClient.NdkClient                // Relays, subscriptions, publishing and stored events
        Navigation: Navigation.Model
        Home: Home.Model
        Notifications: Notifications.Model
        Bookmarks: Bookmarks.Model
        Search: Search.Model
        Settings: Settings.Model
        Stats: ConnectionStats
        StatusMessage: string
        // Metadata subscriptions whose EOSE starts the events subscription: the account and its contacts
        PendingMetadataSubscriptions: Map<string, AuthorId * AuthorId list>
        // Published events still waiting for answers, by event id (hex)
        Deliveries: Map<string, Delivery>
        // Notes to fetch together in one subscription, once the requests made close in time are in
        NotesToFetch: EventId list
        // Profiles to fetch together in one subscription, the same way as NotesToFetch
        ProfilesToFetch: AuthorId list
    }

    // Wrap child messages
    type Msg =
        | NavigationMsg of Navigation.Msg
        | HomeMsg of Home.Msg
        | NotificationsMsg of Notifications.Msg
        | BookmarksMsg of Bookmarks.Msg
        | SearchMsg of Search.Msg
        | SettingsMsg of Settings.Msg
        | StoreMsg of StoreMsg                  // Domain store updates
        | SetStatusMessage of string
        // Events from NostrService
        | NostrEventReceived of owner: AuthorId option * FeedEvent
        | QueueNoteFetches of EventId list
        | FetchQueuedNotes
        | QueueProfileFetches of AuthorId list
        | FetchQueuedProfiles
        | NostrProfileReceived of AuthorId * Nostra.Profile
        | StoredProfileLoaded of AuthorId * Nostra.Profile   // From Ndk's event store
        | ProfileImageFetched of AuthorId * byte[]
        | NostrContactsReceived of AuthorId * AuthorId list
        | NostrRelayListReceived of AuthorId * string list
        | NdkStateChanged of NdkClient.Snapshot
        | UpdateStats of (ConnectionStats -> ConnectionStats)
        // Metadata-first subscription flow
        | MetadataEoseReceived of subscriptionId: string
        // Account events
        | InitializeAccount
        | ConnectToAllRelays
        | SetAccountSecretKey of SecretKey option
        // Publishing
        | EventSent of EventId * Delivery
        | PublishResult of relayUrl: string * EventId * accepted: bool * reason: string

    let mutable dispatchRef: (Msg -> unit) option = None
    let mutable failedImageUrls: Set<string> = Set.empty
    let mutable pendingImageFetches: Set<string> = Set.empty

    let init () =
        printfn "[TRACE] App.init() starting"
        { Store = DomainStore.empty
          Ndk = NdkClient.create ()
          Navigation = Navigation.init ()
          Home = Home.init ()
          Notifications = Notifications.init ()
          Bookmarks = Bookmarks.init ()
          Search = Search.init ()
          Settings = Settings.init ()
          Stats = { EventsReceived = 0; EventsStored = 0; RelaysConnected = 0; ActiveSubscriptions = 0 }
          StatusMessage = "Welcome to Nostra"
          PendingMetadataSubscriptions = Map.empty
          Deliveries = Map.empty
          NotesToFetch = []
          ProfilesToFetch = [] },
        Cmd.none

    /// Get the latest event timestamp from the feed, or default to 2 days ago
    let private getLatestEventTimestamp (model: Model) =
        // Notes held back while the feed is scrolled down count too
        match [ model.Home.Feed.HeldEvents; model.Home.Feed.Events ] |> List.choose List.tryHead with
        | [] -> DateTime.UtcNow.AddDays(-2.0)
        | newest -> newest |> List.map _.CreatedAt |> List.max

    /// The public key of the account the app shows: the subscriptions the app makes are for it
    let private currentAccount (model: Model) =
        model.Navigation.CurrentAccount

    /// The profile Ndk holds for an author. Ndk does not pass on the events it stored when
    /// relays send them again, so known profiles are read from Ndk instead of waited for.
    let private storedProfile (author: AuthorId) (model: Model) =
        NdkClient.tryUser author model.Ndk |> Option.bind _.Profile

    let private toUserProfile (profile: Domain.Profile) (pictureData: byte[] option) : UserProfile = {
        AuthorId = profile.AuthorId
        Name = profile.Name
        DisplayName = profile.DisplayName
        About = profile.About
        Picture = profile.Picture
        PictureData = pictureData
        Nip05 = profile.Nip05
    }

    /// Shows an account (Navigation already has it as the current account): Ndk keeps its relays
    /// connected and fetches its profile, contacts and relay list, which start its feed.
    let private showAccount (account: AuthorId) (model: Model) =
        // Ndk connects the relays of the account's relay list, as it knows it now and as it changes
        NdkClient.addAccount account model.Ndk
        // Ndk keeps this subscription and sends it to every relay as it connects
        fetchAccountMetadata model.Ndk account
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
        { model with Store = { model.Store with CurrentUser = Some account } },
        Cmd.batch (storedAccountMsgs |> List.map Cmd.ofMsg)

    /// Stops showing an account: Ndk closes its subscriptions (and the relays only it needed), and
    /// what the app shows for it is dropped. What is the same for every account (profiles, notes,
    /// link previews, relays, deliveries) is kept.
    let private leaveAccount (account: AuthorId) (model: Model) =
        NdkClient.removeAccount account model.Ndk
        { model with
            Home = Home.forAnotherAccount model.Home
            Notifications = Notifications.init ()
            Bookmarks = Bookmarks.init ()
            // A result found says whether the account followed it
            Search = { model.Search with Result = NotSearched }
            Settings = Settings.forAnotherAccount model.Settings
            PendingMetadataSubscriptions = Map.empty
            // Notes quoted in the feed being left would show up in the new feed as its own notes
            NotesToFetch = [] }

    let private handleNavigationExternal (extMsg: Navigation.ExternalMsg) (model: Model) =
        match extMsg with
        | Navigation.NoOp -> model, Cmd.none
        | Navigation.PageChanged _ -> model, Cmd.none
        | Navigation.AccountSwitched (previous, current) ->
            let left =
                match previous with
                | Some previous -> leaveAccount previous model
                | None -> model
            let shown, cmd = showAccount current left
            let name =
                Navigation.currentAccount shown.Navigation
                |> Option.map _.Name
                |> Option.defaultValue (formatAuthorId current)
            shown, Cmd.batch [ cmd; Cmd.ofMsg (SetStatusMessage $"Switched to account: {name}") ]

    let private deliveryStatus (delivery: Delivery) =
        let answered = delivery.Accepted.Count + delivery.Refused.Count
        if answered = 0 then
            $"{delivery.What} sent to {delivery.Relays.Count} relays"
        else
            let refused =
                match delivery.LastRefusal with
                | Some refusal -> $", refused by {delivery.Refused.Count} ({refusal})"
                | None -> ""
            $"{delivery.What}: accepted by {delivery.Accepted.Count} of {delivery.Relays.Count} relays{refused}"

    /// Signs a publication and sends it to the connected main relays, to the relays the outbox
    /// model picks (NIP-65), and to `extraRelays`. When it cannot be sent, `onFailure` runs.
    let private publish (model: Model) (what: string) (publication: Publication) (extraRelays: string list) (onFailure: Cmd<Msg>) =
        match Navigation.currentAccount model.Navigation with
        | Some { SecretKey = Some secret } ->
            let event = signPublication secret publication
            let mainRelays =
                model.Settings.Relays.Relays
                |> List.filter (fun relay -> relay.Status = RelayConnected)
                |> List.map _.Url
            let relays = mainRelays @ NdkClient.outboxRelays event model.Ndk @ extraRelays
            match NdkClient.publishTo relays event model.Ndk with
            | [] ->
                Cmd.batch [ onFailure; Cmd.ofMsg (SetStatusMessage $"Cannot publish the {what.ToLower()}: no relay to send it to") ]
            | sentTo ->
                let delivery = { What = what; Relays = Set.ofList sentTo; Accepted = Set.empty; Refused = Set.empty; LastRefusal = None }
                Cmd.batch [
                    Cmd.ofMsg (EventSent (event.Id, delivery))
                    // Notes are shown at once (replies only go to the feed's cache); reposts are not
                    if event.Kind = Kind.Text then
                        Cmd.ofMsg (HomeMsg (Home.FeedMsg (Feed.EventReceived (toFeedEvent [] event))))
                ]
        | _ ->
            Cmd.batch [ onFailure; Cmd.ofMsg (SetStatusMessage "Cannot publish: add the account's secret key in Settings > Account") ]

    let rec private handleHomeExternal (model: Model) (extMsg: Home.ExternalMsg) =
        match extMsg with
        | Home.NoOp -> Cmd.none
        | Home.Batch extMsgs -> extMsgs |> List.map (handleHomeExternal model) |> Cmd.batch
        | Home.SubscribeToAuthor author ->
            if not (model.Home.FollowedAuthors.Contains (authorIdToBytes author)) then
                subscribeToAuthor model.Ndk (currentAccount model) author (getLatestEventTimestamp model)
            // Update the followed users list (using AddToFollowed to avoid infinite loop)
            // and Feed's profile cache
            Cmd.batch [
                Cmd.ofMsg (HomeMsg (Home.AddToFollowed author))
                Cmd.ofMsg (HomeMsg (Home.FeedMsg (Feed.AuthorFollowed author)))
                Cmd.ofMsg (SetStatusMessage $"Subscribed to {formatAuthorId author}")
            ]
        | Home.RequestProfile author ->
            match storedProfile author model with
            | Some profile ->
                Cmd.ofMsg (StoredProfileLoaded (author, profile))
            | None ->
                Cmd.ofMsg (QueueProfileFetches [author])
        | Home.RequestEvents eventIds ->
            // Notes Ndk holds are shown directly; only the others are fetched
            let wanted = eventIds |> List.map EventId.toBytes |> Set.ofList
            let storedNotes =
                NdkClient.events model.Ndk
                |> List.filter (fun event -> isNote event && wanted.Contains (EventId.toBytes event.Id))
            let storedIds = storedNotes |> List.map (fun event -> EventId.toBytes event.Id) |> Set.ofList
            let missing = eventIds |> List.filter (fun eventId -> not (storedIds.Contains (EventId.toBytes eventId)))
            Cmd.batch [
                if not missing.IsEmpty then
                    Cmd.ofMsg (QueueNoteFetches missing)
                for event in storedNotes do
                    Cmd.ofMsg (HomeMsg (Home.FeedMsg (Feed.EventReceived (toFeedEvent [] event))))
            ]
        | Home.PublishNote content ->
            let restoreDraft = Cmd.ofMsg (HomeMsg (Home.RestoreDraft (content, None)))
            publish model "Note" (NewNote content) [] restoreDraft
        | Home.PublishReply (parent, content) ->
            let restoreDraft = Cmd.ofMsg (HomeMsg (Home.RestoreDraft (content, Some parent)))
            match NdkClient.tryEvent parent.Id model.Ndk with
            | Some parentEvent ->
                // The reply also goes where the parent was seen, so it is found next to it
                let relayHint = parent.Relays |> List.tryHead |> Option.defaultValue ""
                publish model "Reply" (Reply (parentEvent, relayHint, content)) parent.Relays restoreDraft
            | None ->
                Cmd.batch [ restoreDraft; Cmd.ofMsg (SetStatusMessage "Cannot reply: the note is not available anymore") ]
        | Home.Repost note ->
            match NdkClient.tryEvent note.Id model.Ndk with
            | Some noteEvent ->
                let relayHint = note.Relays |> List.tryHead |> Option.defaultValue ""
                publish model "Repost" (NostrService.Repost (noteEvent, relayHint)) [] Cmd.none
            | None ->
                Cmd.ofMsg (SetStatusMessage "Cannot repost: the note is not available anymore")
        | Home.PrepareReply parent ->
            // The reply reaches the people it tags through their read relays: the relay lists
            // Ndk does not hold yet are fetched while it is written
            match NdkClient.tryEvent parent.Id model.Ndk with
            | Some parentEvent ->
                parentEvent.PubKey :: Tag.findAuthors parentEvent.Tags
                |> List.distinctBy AuthorId.toBytes
                |> List.filter (fun author ->
                    NdkClient.tryUser author model.Ndk |> Option.forall (fun user -> user.Relays.IsEmpty))
                |> fetchRelayLists model.Ndk (currentAccount model)
            | None -> ()
            Cmd.none
        | Home.RequestUrlPreview url ->
            match dispatchRef with
            | Some dispatch ->
                async {
                    let! result = fetchUrlPreview url
                    let preview =
                        match result with
                        | WebPreview data ->
                            Feed.PreviewLoaded {
                                Image = data.Image
                                Title = data.Title
                                Description = data.Description
                                SiteName = data.SiteName
                            }
                        | TweetPreview data ->
                            Feed.TweetPreviewLoaded {
                                AuthorName = data.AuthorName
                                AuthorHandle = data.AuthorHandle
                                Content = data.Content
                                ProfileImage = data.ProfileImage
                            }
                        | NoPreview ->
                            Feed.PreviewNotAvailable
                    dispatch (HomeMsg (Home.FeedMsg (Feed.UrlPreviewReceivedFull (url, preview))))
                } |> Async.Start
            | None -> ()
            Cmd.none

    let private isConnectedToAnyRelay (model: Model) =
        model.Settings.Relays.Relays
        |> List.exists (fun r -> r.Status = RelayConnected)

    let private handleSearchExternal (extMsg: Search.ExternalMsg) (model: Model) =
        match extMsg with
        | Search.NoOp -> Cmd.none
        | Search.SearchRequested author ->
            let isConnected = isConnectedToAnyRelay model
            // Relays are asked even when Ndk holds the profile, in case they have a newer one
            if isConnected then
                searchUser model.Ndk (currentAccount model) author
            match storedProfile author model, isConnected with
            | Some profile, _ ->
                Cmd.ofMsg (StoredProfileLoaded (author, profile))
            | None, true ->
                Cmd.ofMsg (SetStatusMessage "Searching...")
            | None, false ->
                Cmd.batch [
                    Cmd.ofMsg (SearchMsg (Search.SearchFailed "Not connected to any relay"))
                    Cmd.ofMsg (SetStatusMessage "Not connected to any relay")
                ]
        | Search.SearchNip05 identifier ->
            // Perform async NIP-05 lookup
            match dispatchRef with
            | Some dispatch ->
                let isConnected = isConnectedToAnyRelay model
                async {
                    let! result = lookupNip05 identifier
                    match result with
                    | Ok author ->
                        // NIP-05 resolved, now search for the profile
                        if isConnected then
                            searchUser model.Ndk (currentAccount model) author
                        match storedProfile author model, isConnected with
                        | Some profile, _ -> dispatch (StoredProfileLoaded (author, profile))
                        | None, true -> ()
                        | None, false -> dispatch (SearchMsg (Search.SearchFailed "Not connected to any relay"))
                    | Error e ->
                        dispatch (SearchMsg (Search.SearchFailed e))
                } |> Async.Start
            | None -> ()
            Cmd.ofMsg (SetStatusMessage $"Looking up {identifier}...")
        | Search.FollowRequested author ->
            Cmd.batch [
                Cmd.ofMsg (HomeMsg (Home.Follow author))
                Cmd.ofMsg (SetStatusMessage $"Following {formatAuthorId author}")
            ]
        | Search.UnfollowRequested author ->
            Cmd.batch [
                Cmd.ofMsg (HomeMsg (Home.Unfollow author))
                Cmd.ofMsg (SetStatusMessage $"Unfollowed {formatAuthorId author}")
            ]

    let private handleSettingsExternal (model: Model) (extMsg: Settings.ExternalMsg) =
        match extMsg with
        | Settings.NoOp -> Cmd.none
        | Settings.ConnectToRelay url ->
            // Ndk sends its open subscriptions (account metadata, feeds) to the relay once it connects.
            match NdkClient.connect url model.Ndk with
            | Ok () ->
                Cmd.ofMsg (SetStatusMessage $"Connecting to {url}...")
            | Error error ->
                Cmd.batch [
                    Cmd.ofMsg (SettingsMsg (Settings.RelaysMsg (Relays.RelayStatusChanged (url, RelayError error))))
                    Cmd.ofMsg (SetStatusMessage error)
                ]
        | Settings.DisconnectFromRelay url ->
            NdkClient.disconnect url model.Ndk
            Cmd.ofMsg (SetStatusMessage $"Disconnecting from {url}...")
        | Settings.FetchRelayInfo url ->
            match dispatchRef with
            | Some dispatch ->
                async {
                    let! result = fetchRelayInfo url
                    dispatch (SettingsMsg (Settings.RelaysMsg (Relays.RelayInfoLoaded (url, result))))
                } |> Async.Start
            | None -> ()
            Cmd.none
        | Settings.SecretKeyEntered secret ->
            let keyOwner = SecretKey.getPubKey secret
            match Navigation.currentAccount model.Navigation with
            | Some account when AuthorId.equals keyOwner account.PublicKey ->
                Cmd.batch [
                    Cmd.ofMsg (SetAccountSecretKey (Some secret))
                    Cmd.ofMsg (SettingsMsg Settings.SecretKeyAccepted)
                    Cmd.ofMsg (SetStatusMessage "Secret key loaded: you can publish")
                ]
            | Some account ->
                let refusal = $"This key belongs to {formatAuthorId keyOwner}, not to the current account ({formatAuthorId account.PublicKey})."
                Cmd.ofMsg (SettingsMsg (Settings.SecretKeyRefused refusal))
            | None ->
                Cmd.ofMsg (SettingsMsg (Settings.SecretKeyRefused "There is no account to use the key with yet."))
        | Settings.SecretKeyForgotten ->
            Cmd.batch [
                Cmd.ofMsg (SetAccountSecretKey None)
                Cmd.ofMsg (SetStatusMessage "Secret key forgotten")
            ]

    /// Where a profile came from
    type private ProfileSource =
        /// A relay sent it: Ndk is downloading its picture
        | FromRelay
        /// Ndk's event store held it: its picture is on disk, unless an earlier download failed
        | FromStore

    let private receiveProfile (source: ProfileSource) (author: AuthorId) (profile: Nostra.Profile) (model: Model) =
        let authorBytes = authorIdToBytes author
        let authorHex = AuthorId.toHex author
        printfn "[TRACE] Profile %A: %s (name=%s, picture=%s)"
            source (authorHex.[..7]) profile.Name (if String.IsNullOrEmpty profile.Picture then "none" else "yes")

        let isFollowed = DomainStore.isFollowedByCurrentUser author model.Store

        // A picture already shown, or one Ndk downloaded earlier. The file of a profile from a
        // relay is not read here: Ndk may be writing it right now, so it is awaited below.
        let knownImage =
            DomainStore.getCachedProfile author model.Store
            |> Option.bind _.PictureData
            |> Option.orElseWith (fun () ->
                match source with
                | FromStore -> NdkClient.tryLoadImage author model.Ndk
                | FromRelay -> None)

        let domainProfile = Domain.Profile.fromNostrProfile author profile
        let newStore =
            let store = DomainStore.setProfile domainProfile model.Store
            match knownImage with
            | Some bytes -> DomainStore.setProfilePictureData author bytes store
            | None -> store

        let userProfile = toUserProfile domainProfile knownImage

        // The switcher names accounts after their profiles
        let newNavigation =
            model.Navigation
            |> Navigation.updateAccount author (Account.withProfile (Domain.Profile.displayName domainProfile) domainProfile.Picture)

        // Update Home's Feed profile cache
        let newHome, _ = Home.update (Home.FeedMsg (Feed.ProfileUpdated (authorBytes, userProfile))) model.Home

        // Update Home's followed users if following
        let newHome2, _ = Home.update (Home.ProfileUpdated (authorBytes, userProfile)) newHome

        // Update Search if this is the searched profile
        let searchCmd =
            match model.Search.Result with
            | Searching -> Cmd.ofMsg (SearchMsg (Search.ProfileReceived (userProfile, isFollowed)))
            | Found (existing, _) when authorIdToBytes existing.AuthorId = authorBytes ->
                Cmd.ofMsg (SearchMsg (Search.ProfileReceived (userProfile, isFollowed)))
            | _ -> Cmd.none

        // Load the picture when it is not known yet
        match knownImage, profile.Picture, dispatchRef with
        | None, pictureUrl, Some dispatch
            when not (String.IsNullOrEmpty pictureUrl)
                 && not (failedImageUrls.Contains pictureUrl)
                 && not (pendingImageFetches.Contains pictureUrl) ->
            pendingImageFetches <- pendingImageFetches.Add pictureUrl
            let loadImage =
                match source with
                // Ndk downloads the picture of every profile event it receives
                | FromRelay -> NdkClient.awaitImage author model.Ndk
                // Ndk never downloads the pictures of stored profiles
                | FromStore -> NdkClient.fetchImage pictureUrl author model.Ndk
            async {
                let! imageData = loadImage
                pendingImageFetches <- pendingImageFetches.Remove pictureUrl
                match imageData with
                | Some bytes ->
                    dispatch (ProfileImageFetched (author, bytes))
                | None ->
                    printfn "[TRACE] Image fetch FAILED for %s" (authorHex.[..7])
                    failedImageUrls <- failedImageUrls.Add pictureUrl
            } |> Async.Start
        | _ -> ()

        { model with Store = newStore; Home = newHome2; Navigation = newNavigation }, searchCmd

    let update (msg: Msg) (model: Model) : Model * Cmd<Msg> =
        match msg with
        | NavigationMsg subMsg ->
            let newNav, extMsg = Navigation.update subMsg model.Navigation
            handleNavigationExternal extMsg { model with Navigation = newNav }

        | HomeMsg subMsg ->
            let newHome, extMsg = Home.update subMsg model.Home
            let cmd = handleHomeExternal model extMsg
            { model with Home = newHome }, cmd

        | NotificationsMsg subMsg ->
            let newNotifications, _ = Notifications.update subMsg model.Notifications
            { model with Notifications = newNotifications }, Cmd.none

        | BookmarksMsg subMsg ->
            let newBookmarks, _ = Bookmarks.update subMsg model.Bookmarks
            { model with Bookmarks = newBookmarks }, Cmd.none

        | SearchMsg subMsg ->
            let newSearch, extMsg = Search.update subMsg model.Search
            let cmd = handleSearchExternal extMsg model
            { model with Search = newSearch }, cmd

        | SettingsMsg subMsg ->
            let newSettings, extMsg = Settings.update subMsg model.Settings
            let cmd = handleSettingsExternal model extMsg
            { model with Settings = newSettings }, cmd

        | StoreMsg storeMsg ->
            let newStore = StoreUpdate.update storeMsg model.Store
            { model with Store = newStore }, Cmd.none

        | SetStatusMessage message ->
            { model with StatusMessage = message }, Cmd.none

        | NostrEventReceived (owner, event) ->
            let statsCmd = Cmd.ofMsg (UpdateStats (fun s -> { s with EventsReceived = s.EventsReceived + 1 }))
            match owner with
            | Some account when not (Navigation.isCurrentAccount account model.Navigation) ->
                // A note for an account no longer shown: relays answer its closed subscriptions
                // for a while. Ndk has stored it, so the account finds it there when shown again.
                model, statsCmd
            | _ ->
                // Forward to Home's Feed (Ndk has already stored the event)
                let newHome, extMsg = Home.update (Home.FeedMsg (Feed.EventReceived event)) model.Home
                let cmd = handleHomeExternal model extMsg
                { model with Home = newHome }, Cmd.batch [cmd; statsCmd]

        | QueueNoteFetches eventIds ->
            // Relays limit how many subscriptions a client keeps open, and the notes shown at
            // startup ask for theirs all at once: requests that come close together share one
            let fetchSoon =
                if model.NotesToFetch.IsEmpty then
                    Cmd.OfAsync.perform (fun () -> Async.Sleep 300) () (fun () -> FetchQueuedNotes)
                else
                    Cmd.none
            { model with NotesToFetch = model.NotesToFetch @ eventIds }, fetchSoon

        | FetchQueuedNotes ->
            model.NotesToFetch |> List.distinctBy EventId.toBytes |> fetchEvents model.Ndk (currentAccount model)
            { model with NotesToFetch = [] }, Cmd.none

        | QueueProfileFetches authors ->
            // Notes ask for the profiles of their authors and of the people they mention, and
            // the notes shown at startup all ask at once: requests close in time share one
            let fetchSoon =
                if model.ProfilesToFetch.IsEmpty then
                    Cmd.OfAsync.perform (fun () -> Async.Sleep 300) () (fun () -> FetchQueuedProfiles)
                else
                    Cmd.none
            { model with ProfilesToFetch = model.ProfilesToFetch @ authors }, fetchSoon

        | FetchQueuedProfiles ->
            model.ProfilesToFetch |> List.distinctBy authorIdToBytes |> fetchProfiles model.Ndk (currentAccount model)
            { model with ProfilesToFetch = [] }, Cmd.none

        | NostrProfileReceived (author, profile) ->
            receiveProfile FromRelay author profile model

        | StoredProfileLoaded (author, profile) ->
            receiveProfile FromStore author profile model

        | ProfileImageFetched (author, imageData) ->
            let authorBytes = authorIdToBytes author

            // Update DomainStore with picture data
            let newStore = DomainStore.setProfilePictureData author imageData model.Store

            // The profile is in the DomainStore: it was put there before its picture was loaded
            match DomainStore.getProfile author newStore with
            | Some profile ->
                let userProfile = toUserProfile profile (Some imageData)

                // Update Home's Feed profile cache
                let newHome, _ = Home.update (Home.FeedMsg (Feed.ProfileUpdated (authorBytes, userProfile))) model.Home

                // Update Home's followed users if following
                let newHome2, _ = Home.update (Home.ProfileUpdated (authorBytes, userProfile)) newHome

                { model with Store = newStore; Home = newHome2 }, Cmd.none
            | None ->
                { model with Store = newStore }, Cmd.none

        | NdkStateChanged snapshot ->
            // Ndk holds a relay only while something needs it open, so a relay it does not hold
            // is disconnected, unless the UI is connecting it and Ndk has not taken it yet
            let changes =
                model.Settings.Relays.Relays
                |> List.choose (fun relay ->
                    let status =
                        match NdkClient.relayStatus relay.Url snapshot, relay.Status with
                        | Some status, _ -> Some status
                        | None, RelayConnecting -> None
                        | None, _ -> Some RelayDisconnected
                    match status with
                    | Some status when status <> relay.Status -> Some (relay.Url, status)
                    | _ -> None)
            let newSettings =
                changes
                |> List.fold (fun settings change ->
                    Settings.update (Settings.RelaysMsg (Relays.RelayStatusChanged change)) settings |> fst)
                    model.Settings
            let connectedCount =
                newSettings.Relays.Relays
                |> List.filter (fun r -> r.Status = RelayConnected)
                |> List.length
            let statusCmds =
                changes
                |> List.choose (fun (url, status) ->
                    match status with
                    | RelayConnected -> Some $"Connected to {url}"
                    | RelayError error -> Some $"Connection to {url} failed: {error}"
                    | _ -> None)
                |> List.map (SetStatusMessage >> Cmd.ofMsg)
            { model with
                Settings = newSettings
                Stats =
                    { model.Stats with
                        EventsStored = snapshot.StoredEvents
                        RelaysConnected = connectedCount
                        ActiveSubscriptions = snapshot.Subscriptions } },
            Cmd.batch statusCmds

        | UpdateStats updateFn ->
            { model with Stats = updateFn model.Stats }, Cmd.none

        | NostrContactsReceived (author, contacts) ->
            // Check if this is for the current account
            match model.Navigation.CurrentAccount with
            | Some account when AuthorId.equals author account ->
                // Update DomainStore with contacts
                let newStore = DomainStore.setContacts author contacts model.Store

                // Update the account with contacts and add them to followed users
                let newNav =
                    model.Navigation |> Navigation.updateAccount author (fun account -> { account with Following = contacts })

                // Follow each contact in the UI
                let followCmds =
                    contacts
                    |> List.map (fun contact -> Cmd.ofMsg (HomeMsg (Home.AddToFollowed contact)))

                // === Metadata-first approach ===
                // 1. What Ndk already holds about the contacts, from its event store or from relays
                let users = NdkClient.users model.Ndk
                let storedUser (contact: AuthorId) = users |> Map.tryFind (AuthorId.toBytes contact)
                let storedProfiles =
                    contacts
                    |> List.choose (fun contact ->
                        storedUser contact
                        |> Option.bind _.Profile
                        |> Option.map (fun profile -> contact, profile))

                // 2. Authors whose profile or relay list Ndk does not hold yet
                let authorsNeedingMetadata =
                    contacts
                    |> List.filter (fun contact ->
                        match storedUser contact with
                        | Some user -> user.Profile.IsNone || user.Relays.IsEmpty
                        | None -> true)
                    |> List.distinctBy AuthorId.toBytes

                // 3. Show the stored profiles
                let storedProfileCmds =
                    storedProfiles
                    |> List.map (StoredProfileLoaded >> Cmd.ofMsg)

                // 4. Show the stored notes of the contacts (Ndk keeps them newest first). The
                //    feed does not show replies, so they do not count against the limit.
                let contactKeys = contacts |> List.map AuthorId.toBytes |> Set.ofList
                let storedNotes =
                    NdkClient.events model.Ndk
                    |> List.filter (fun event ->
                        isNote event && not (isReply event) && contactKeys.Contains (AuthorId.toBytes event.PubKey))
                    |> List.truncate 200  // Limit to avoid overwhelming the UI

                let storedNoteCmds =
                    storedNotes
                    |> List.map (fun event -> Cmd.ofMsg (HomeMsg (Home.FeedMsg (Feed.EventReceived (toFeedEvent [] event)))))

                // 5. Subscribe for missing metadata only, track subscription for EOSE
                let pendingSubscriptions =
                    match subscribeMetadataOnly model.Ndk (Some author) authorsNeedingMetadata with
                    | Some subId -> model.PendingMetadataSubscriptions |> Map.add subId (author, contacts)
                    | None -> model.PendingMetadataSubscriptions

                // If no metadata needed, subscribe to events immediately
                let storedNotesCount = storedNotes.Length
                let eventsCmd =
                    if authorsNeedingMetadata.IsEmpty then
                        let since = getLatestEventTimestamp model
                        subscribeEventsOnly model.Ndk (Some author) contacts since
                        Cmd.ofMsg (SetStatusMessage $"Loaded {contacts.Length} contacts, {storedNotesCount} stored notes. Subscribing to new events...")
                    else
                        Cmd.ofMsg (SetStatusMessage $"Loaded {contacts.Length} contacts, {storedNotesCount} stored notes. Fetching metadata for {authorsNeedingMetadata.Length} authors...")

                { model with
                    Store = newStore
                    Navigation = newNav
                    PendingMetadataSubscriptions = pendingSubscriptions },
                Cmd.batch (followCmds @ storedProfileCmds @ storedNoteCmds @ [eventsCmd])
            | _ -> model, Cmd.none

        | NostrRelayListReceived (author, relays) ->
            // Update DomainStore with relay list
            let newStore =
                if not relays.IsEmpty then
                    { model.Store with RelayLists = model.Store.RelayLists |> Map.add (AuthorId.toBytes author) relays }
                else
                    model.Store

            // Check if this is for the current account
            match model.Navigation.CurrentAccount with
            | Some account when AuthorId.equals author account ->
                // Update the account with relay list
                let newNav =
                    model.Navigation |> Navigation.updateAccount author (fun account -> { account with Relays = relays })
                { model with Store = newStore; Navigation = newNav },
                Cmd.ofMsg (SetStatusMessage $"Loaded {relays.Length} relays from account")
            | _ -> { model with Store = newStore }, Cmd.none

        | MetadataEoseReceived subscriptionId ->
            // Metadata subscription completed - now subscribe to events for those authors
            match model.PendingMetadataSubscriptions |> Map.tryFind subscriptionId with
            | Some (account, contacts) ->
                let since = getLatestEventTimestamp model
                subscribeEventsOnly model.Ndk (Some account) contacts since

                { model with
                    PendingMetadataSubscriptions = model.PendingMetadataSubscriptions |> Map.remove subscriptionId },
                Cmd.ofMsg (SetStatusMessage $"Metadata loaded, subscribing to events from {contacts.Length} authors...")
            | None ->
                // Unknown subscription, ignore
                model, Cmd.none

        | InitializeAccount ->
            // Hardcoded account for now
            let accountPubKey =
                match Shareable.decodeNpub "npub1nccwjspr3nv7h67xx2qhdh2dzzvpyy55gte2dsu8yl7xd7n74y9qydz7mj" with
                | Some pk -> pk
                | None -> failwith "Invalid npub"
            let newNav, _ =
                model.Navigation
                |> Navigation.addAccount (Account.create accountPubKey None)
                |> Navigation.showAccount accountPubKey
            let shown, showCmd = showAccount accountPubKey { model with Navigation = newNav }
            shown, Cmd.batch [ Cmd.ofMsg ConnectToAllRelays; showCmd ]

        | ConnectToAllRelays ->
            // Connect to all enabled relays
            let connectCmds =
                model.Settings.Relays.Relays
                |> List.filter (fun r -> r.Enabled && r.Status = RelayDisconnected)
                |> List.map (fun r -> Cmd.ofMsg (SettingsMsg (Settings.RelaysMsg (Relays.Connect r.Url))))
            model, Cmd.batch connectCmds

        | SetAccountSecretKey secret ->
            match model.Navigation.CurrentAccount with
            | Some account ->
                { model with
                    Navigation = model.Navigation |> Navigation.updateAccount account (fun account -> { account with SecretKey = secret }) },
                Cmd.none
            | None -> model, Cmd.none

        | EventSent (eventId, delivery) ->
            { model with Deliveries = model.Deliveries |> Map.add (EventId.toHex eventId) delivery },
            Cmd.ofMsg (SetStatusMessage (deliveryStatus delivery))

        | PublishResult (relayUrl, eventId, accepted, reason) ->
            let key = EventId.toHex eventId
            let relay = NdkClient.relayKey relayUrl |> Option.defaultValue relayUrl
            match model.Deliveries |> Map.tryFind key with
            | Some delivery when delivery.Relays.Contains relay ->
                let answered =
                    if accepted then
                        { delivery with
                            Accepted = delivery.Accepted.Add relay
                            Refused = delivery.Refused.Remove relay }
                    elif delivery.Accepted.Contains relay then
                        delivery
                    else
                        { delivery with
                            Refused = delivery.Refused.Add relay
                            LastRefusal = Some $"{relayUrl}: {reason}" }
                // Forgotten once every relay has answered
                let deliveries =
                    if answered.Accepted.Count + answered.Refused.Count >= answered.Relays.Count then
                        model.Deliveries |> Map.remove key
                    else
                        model.Deliveries |> Map.add key answered
                { model with Deliveries = deliveries }, Cmd.ofMsg (SetStatusMessage (deliveryStatus answered))
            | _ when not accepted ->
                model, Cmd.ofMsg (SetStatusMessage $"[{relayUrl}] Error: {reason}")
            | _ ->
                model, Cmd.none

    let private contentView (model: Model) dispatch =
        match model.Navigation.CurrentPage with
        | HomePage ->
            let canPublish = Navigation.currentAccount model.Navigation |> Option.exists _.SecretKey.IsSome
            Home.view model.Store model.Home canPublish (HomeMsg >> dispatch)

        | NotificationsPage ->
            Notifications.view model.Notifications (NotificationsMsg >> dispatch)

        | BookmarksPage ->
            Bookmarks.view model.Bookmarks (BookmarksMsg >> dispatch)

        | SearchPage ->
            let isConnected =
                model.Settings.Relays.Relays
                |> List.exists (fun r -> r.Status = RelayConnected)
            Search.view model.Search isConnected (SearchMsg >> dispatch)

        | SettingsPage ->
            Settings.view model.Settings (Navigation.currentAccount model.Navigation) (SettingsMsg >> dispatch)

    let view (model: Model) dispatch =
        DockPanel.create [
            DockPanel.background Colors.contentBackground
            DockPanel.children [
                // Left sidebar with navigation
                Navigation.view model.Navigation model.Stats (NavigationMsg >> dispatch)

                // Main content area
                Border.create [
                    Border.child (contentView model dispatch)
                ]
            ]
        ]

    /// Routes Ndk's callbacks into the app and starts watching Ndk's relay state.
    /// Returns the watcher, to be disposed with the subscription.
    let initializeNostrClient (ndk: NdkClient.NdkClient) (dispatch: Msg -> unit) =
        dispatchRef <- Some dispatch
        let onEvent relayUrl owner event =
            match classifyEvent relayUrl event with
            | NoteEvent note -> dispatch (NostrEventReceived (owner, note))
            | ProfileEvent (author, profile) -> dispatch (NostrProfileReceived (author, profile))
            | ContactsEvent (author, contacts) -> dispatch (NostrContactsReceived (author, contacts))
            | RelayListEvent (author, relays) -> dispatch (NostrRelayListReceived (author, relays))
            | OtherEvent -> ()
        let onEose subscriptionId =
            if isMetadataSubscription subscriptionId then
                dispatch (MetadataEoseReceived subscriptionId)
        ndk
        |> NdkClient.attach {
            OnEvent = onEvent
            OnEose = fun _ subscriptionId -> onEose subscriptionId
            // Every relay answered with EOSE or CLOSED. Relays that answer CLOSED never send
            // EOSE, so the metadata step can also complete here.
            OnAllEose = fun subscriptionId ->
                if isOneShot subscriptionId then
                    NdkClient.unsubscribe subscriptionId ndk
                onEose subscriptionId
            OnNotice = fun relayUrl notice -> dispatch (SetStatusMessage $"[{relayUrl}] Notice: {notice}")
            OnPublishResult = fun relayUrl eventId accepted reason ->
                dispatch (PublishResult (relayUrl, eventId, accepted, reason))
        }
        NdkClient.watch (TimeSpan.FromSeconds 1.0) (NdkStateChanged >> dispatch) ndk

type MainWindow() as this =
    inherit Avalonia.FuncUI.Hosts.HostWindow()

    do
        base.Title <- "Nostra - Nostr Client"
        base.Width <- 1200.0
        base.Height <- 800.0

        let init () = App.init()

        let nostrSubscription (model: App.Model) =
            let sub dispatch =
                let wrappedDispatch msg =
                    Dispatcher.UIThread.Post(fun () -> dispatch msg)
                let watcher = App.initializeNostrClient model.Ndk wrappedDispatch
                wrappedDispatch App.InitializeAccount
                watcher
            [ ["nostr"], sub ]

        Elmish.Program.mkProgram init App.update App.view
        |> Elmish.Program.withSubscription nostrSubscription
        |> Avalonia.FuncUI.Elmish.Program.withHost this
        |> Elmish.Program.run
