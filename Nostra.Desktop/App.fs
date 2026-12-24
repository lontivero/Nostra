namespace Nostra.Desktop

open System
open Avalonia.Controls
open Avalonia.FuncUI.DSL
open Avalonia.Layout
open Avalonia.Media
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

    /// What Search looks for on the relays, when it is not stored here
    type Lookup = {
        Subscription: SubscriptionId
        Target: Search.Target
        /// The relays asked besides the ones the app reads: the ones the code named, and the
        /// author's write relays
        Relays: string list
    }

    /// What a list of notes asked the relays for
    type NotesLoad = {
        Source: NoteSource
        Subscription: SubscriptionId
        Until: DateTime option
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
        // Where the accounts are saved
        AccountsFile: string
        // The subscription of the thread shown, for the replies, reposts, reactions and zaps of its note
        ThreadSubscription: SubscriptionId option
        // The subscription of the note whose info is shown, for the relays that have it
        EventInfoSubscription: SubscriptionId option
        // The subscription of the author whose page is shown, for their profile, follows and relay list
        AuthorSubscription: (AuthorId * SubscriptionId) option
        // What Search looks for on the relays
        Lookup: Lookup option
        // The notes a list of notes asked for
        NotesLoad: NotesLoad option
        // Relays a code pasted in Search named, by the hex of the note's id or the author's
        // public key: the thread or author page that shows it asks them too, as Ndk connects
        // them for it
        RelayHints: Map<string, string list>
        // Each relay's status in the last relay snapshot: a failure is logged when it starts
        RelayStatuses: Map<string, Nostra.Ndk.RelayPool.RelayStatus>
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
        // A relay told the app something, or something went wrong with it: for its page
        | RelayLogged of relay: string * RelayLogEntry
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
        // Ndk is attached: relays connect, and the saved account shown last is shown
        | StartSession
        // A note is shown as a thread, or the thread is closed
        | ThreadShown of FeedEvent
        | ThreadClosed
        // A note's info is shown, or it is closed
        | EventInfoShown of FeedEvent
        | EventInfoClosed
        // An author's page is shown, or it is closed
        | AuthorShown of AuthorId
        | AuthorClosed
        // A relay's page is shown: its information document (NIP-11) is wanted, and its owner's profile
        | RelayShown of string
        // A relay answered with its information document, or did not
        | RelayDocumentFetched of relay: string * Result<RelayInformation.Document * string, string>
        // The relays a mention of an author named: their page looks there too
        | AuthorRelayHintsFound of AuthorId * relays: string list
        // What the author's page shows that Ndk holds, read anew
        | AuthorDetailsFound of AuthorId * Author.Details
        // Every relay answered the author page's subscription, or some took too long
        | AuthorSearchEnded of SubscriptionId
        // An event the lookup of Search brought, from the relay that sent it
        | LookupEventReceived of SubscriptionId * relayUrl: string * Event
        // Every relay asked answered the lookup, or some took too long
        | LookupEnded of SubscriptionId
        // The page of an author's notes wants their newest notes, or those posted until a time
        | NotesWanted of NoteSource * until: DateTime option
        // No page shows a list of notes anymore
        | NotesClosed
        // A note a list of notes asked for
        | ListedNoteReceived of SubscriptionId * FeedEvent
        // Every relay answered the list of notes, or some took too long
        | NotesLoadEnded of SubscriptionId
        | ConnectToAllRelays
        | SetAccountSecretKey of SecretKey option
        // Publishing
        | EventSent of EventId * Delivery
        | PublishResult of relayUrl: string * EventId * accepted: bool * reason: string

    let mutable dispatchRef: (Msg -> unit) option = None
    let mutable failedImageUrls: Set<string> = Set.empty
    let mutable pendingImageFetches: Set<string> = Set.empty

    /// The app on `ndk`, with the accounts saved in `accountsFile`. A file that cannot be read is moved
    /// aside, so saving the accounts added next does not overwrite it.
    let initWith (ndk: NdkClient.NdkClient) (accountsFile: string) =
        printfn "[TRACE] App.init() starting"
        let saved, status =
            match AccountStore.load accountsFile with
            | Ok saved -> saved, "Welcome to Nostra"
            | Error error ->
                let status =
                    try $"The accounts file could not be read ({error}). It was moved to {AccountStore.setAside accountsFile}."
                    with moveError -> $"The accounts file could not be read ({error}), nor moved aside ({moveError.Message})."
                // The status bar is not shown yet
                eprintfn "%s" status
                AccountStore.empty, status
        { Store = DomainStore.empty
          Ndk = ndk
          Navigation = Navigation.init () |> Navigation.withSavedAccounts saved
          Home = Home.init ()
          Notifications = Notifications.init ()
          Bookmarks = Bookmarks.init ()
          Search = Search.init ()
          Settings = Settings.init ()
          Stats = { EventsReceived = 0; EventsStored = 0; RelaysConnected = 0; ActiveSubscriptions = 0 }
          StatusMessage = status
          PendingMetadataSubscriptions = Map.empty
          Deliveries = Map.empty
          NotesToFetch = []
          ProfilesToFetch = []
          AccountsFile = accountsFile
          ThreadSubscription = None
          EventInfoSubscription = None
          AuthorSubscription = None
          Lookup = None
          NotesLoad = None
          RelayHints = Map.empty
          RelayStatuses = Map.empty },
        Cmd.none

    let init () = initWith (NdkClient.create ()) AccountStore.defaultPath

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

    /// What an author's page shows that Ndk holds: the banner of their latest profile, their
    /// relay list and their follow list, read against the current account and whom it follows
    let private authorDetails (author: AuthorId) (model: Model) : Author.Details =
        let user = NdkClient.tryUser author model.Ndk
        let follows = user |> Option.map _.Contacts |> Option.defaultValue [] |> List.distinctBy authorIdToBytes
        let me = currentAccount model
        let isYou = me |> Option.exists (AuthorId.equals author)
        { Banner =
            user
            |> Option.bind _.Profile
            |> Option.bind Nostra.Profile.banner
            |> Option.filter (String.IsNullOrWhiteSpace >> not)
          Relays = user |> Option.map (fun user -> user.Relays |> List.map (fun (uri, usage) -> uri.OriginalString, usage)) |> Option.defaultValue []
          FollowCount = follows.Length
          FollowsYou =
            match me with
            | Some me when not isYou && not follows.IsEmpty -> Some (follows |> List.exists (AuthorId.equals me))
            | _ -> None
          CommonFollows = follows |> List.filter (fun follow -> model.Home.FollowedAuthors.Contains (authorIdToBytes follow))
          IsYou = isYou }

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
        model.ThreadSubscription |> Option.iter (fun subscription -> NdkClient.unsubscribe subscription model.Ndk)
        model.EventInfoSubscription |> Option.iter (fun subscription -> NdkClient.unsubscribe subscription model.Ndk)
        model.AuthorSubscription |> Option.iter (fun (_, subscription) -> NdkClient.unsubscribe subscription model.Ndk)
        model.Lookup |> Option.iter (fun lookup -> NdkClient.unsubscribe lookup.Subscription model.Ndk)
        model.NotesLoad |> Option.iter (fun load -> NdkClient.unsubscribe load.Subscription model.Ndk)
        { model with
            Home = Home.forAnotherAccount model.Home
            Notifications = Notifications.init ()
            Bookmarks = Bookmarks.init ()
            // A lookup belonged to the account: Ndk closed it with the account
            Search = { model.Search with Status = (match model.Search.Status with Search.Looking _ -> Search.Idle | status -> status) }
            Settings = Settings.forAnotherAccount model.Settings
            PendingMetadataSubscriptions = Map.empty
            ThreadSubscription = None
            EventInfoSubscription = None
            AuthorSubscription = None
            Lookup = None
            NotesLoad = None
            // Notes quoted in the feed being left would show up in the new feed as its own notes
            NotesToFetch = [] }

    /// The feed's message for what a thread shows: a note (kept, not shown in the feed), or a
    /// repost, reaction or zap of a note
    let private threadFeedMsg (update: NostrUpdate) =
        match update with
        | NoteEvent note -> Some (Feed.ThreadNotesReceived [ note ])
        | RepostEvent (_, repost) -> Some (Feed.RepostReceived repost)
        | ReactionEvent reaction -> Some (Feed.ReactionReceived reaction)
        | ZapEvent zap -> Some (Feed.ZapReceived zap)
        | _ -> None

    let private handleNavigationExternal (extMsg: Navigation.ExternalMsg) (model: Model) =
        match extMsg with
        | Navigation.NoOp -> model, Cmd.none
        | Navigation.PageChanged _ -> model, Cmd.none
        | Navigation.AccountSwitched (previous, current) ->
            let left =
                match previous with
                | Some previous -> leaveAccount previous model
                | None -> model
            match current with
            | Some current ->
                let shown, cmd = showAccount current left
                let name =
                    Navigation.currentAccount shown.Navigation
                    |> Option.map _.Name
                    |> Option.defaultValue (formatAuthorId current)
                let status =
                    if shown.Navigation.Visit.IsSome then $"Viewing the feed of {name}" else $"Switched to account: {name}"
                shown, Cmd.batch [ cmd; Cmd.ofMsg (SetStatusMessage status) ]
            // A visit started without an account ended: there is no feed to show
            | None ->
                { left with Store = { left.Store with CurrentUser = None } }, Cmd.none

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
            Cmd.batch [
                Cmd.ofMsg (HomeMsg (Home.AddToFollowed author))
                Cmd.ofMsg (SetStatusMessage $"Subscribed to {formatAuthorId author}")
            ]
        | Home.AuthorRelayHints (author, relays) -> Cmd.ofMsg (AuthorRelayHintsFound (author, relays))
        | Home.WatchAuthor author -> Cmd.ofMsg (AuthorShown author)
        | Home.WatchRelay relay -> Cmd.ofMsg (RelayShown relay)
        | Home.UnwatchAuthor -> Cmd.ofMsg AuthorClosed
        | Home.ViewFeedOf author -> Cmd.ofMsg (NavigationMsg (Navigation.VisitAccount author))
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
                |> List.filter (fun event -> isQuotable event && wanted.Contains (EventId.toBytes event.Id))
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
        | Home.WatchThread note -> Cmd.ofMsg (ThreadShown note)
        | Home.UnwatchThread -> Cmd.ofMsg ThreadClosed
        | Home.WatchEventInfo note -> Cmd.ofMsg (EventInfoShown note)
        | Home.UnwatchEventInfo -> Cmd.ofMsg EventInfoClosed
        | Home.LoadNotes (author, until) -> Cmd.ofMsg (NotesWanted (author, until))
        | Home.UnwatchNotes -> Cmd.ofMsg NotesClosed
        | Home.LoadPicture url ->
            let load url = async {
                let! downloaded = downloadPicture url
                // Large pictures take a while to decode: not on the UI thread
                do! Async.SwitchToThreadPool ()
                return downloaded |> Result.bind ImageViewer.decode
            }
            UICmd.ofAsyncPerform load url (fun picture -> HomeMsg (Home.ImageMsg (ImageViewer.PictureLoaded (url, picture))))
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
                                Date = data.Date
                                Media = data.Media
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

    /// The relays an author writes to, as far as Ndk knows their relay list: where their notes are
    let private writeRelaysOf (author: AuthorId option) (model: Model) =
        author
        |> Option.bind (fun author -> NdkClient.tryUser author model.Ndk)
        |> Option.map (fun user -> user.Relays |> List.choose (function uri, (ReadWrite | WriteOnly) -> Some uri.OriginalString | _ -> None))
        |> Option.defaultValue []

    /// Remembers the relays a pasted code named for a note or an author, for the page that shows it
    let private withHints (key: string) (relays: string list) (model: Model) =
        if relays.IsEmpty then model
        else { model with RelayHints = model.RelayHints |> Map.add key (List.distinct relays) }

    let private hintsFor (key: string) (model: Model) =
        model.RelayHints |> Map.tryFind key |> Option.defaultValue []

    /// Asks a relay for its information document (NIP-11)
    let private fetchRelayDocumentOf (relay: string) =
        UICmd.ofAsyncPerform fetchRelayDocument relay (fun result -> RelayDocumentFetched (relay, result))

    /// The profile of a relay's owner, for its page, when it is not known yet
    let private askRelayOwner (relay: string) (model: Model) =
        DomainStore.relayDocument relay model.Store
        |> Option.bind RelayDocument.document
        |> Option.bind _.Pubkey
        |> Option.bind (parseAuthorId >> Result.toOption)
        |> Option.filter (fun owner -> (DomainStore.getCachedProfile owner model.Store).IsNone)
        |> Option.map (fun owner -> handleHomeExternal model (Home.RequestProfile owner))
        |> Option.defaultValue Cmd.none

    /// What Search found, opened in Home: a note as its thread, over what Home showed
    let private openFoundNote (what: string) (note: FeedEvent) =
        Cmd.batch [
            Cmd.ofMsg (HomeMsg (Home.FeedMsg (Feed.ThreadNotesReceived [ note ])))
            Cmd.ofMsg (HomeMsg (Home.FeedMsg (Feed.ViewThread note)))
            Cmd.ofMsg (NavigationMsg (Navigation.NavigateTo HomePage))
            Cmd.ofMsg (SearchMsg (Search.Shown what))
        ]

    /// A profile Search found, opened in Home as its author's page
    let private openFoundProfile (author: AuthorId) (relays: string list) (model: Model) =
        let name =
            DomainStore.getCachedProfile author model.Store
            |> Option.bind (fun cached -> Domain.Profile.displayName cached.Profile)
            |> Option.map (fun name -> $"{name}'s page")
            |> Option.defaultValue "their page"
        withHints (AuthorId.toHex author) relays model,
        Cmd.batch [
            Cmd.ofMsg (HomeMsg (Home.FeedMsg (Feed.ViewAuthor author)))
            Cmd.ofMsg (NavigationMsg (Navigation.NavigateTo HomePage))
            Cmd.ofMsg (SearchMsg (Search.Shown name))
        ]

    /// Asks the relays for what Search names, once: the ones the app reads, the ones the code
    /// named and the author's write relays. A lookup still running is replaced.
    let private lookUp (target: Search.Target) filter (relays: string list) (author: AuthorId option) (model: Model) =
        model.Lookup |> Option.iter (fun lookup -> NdkClient.unsubscribe lookup.Subscription model.Ndk)
        let relays = relays @ writeRelaysOf author model |> List.distinct
        let subscription = subscribeLookup model.Ndk (currentAccount model) relays filter
        { model with Lookup = Some { Subscription = subscription; Target = target; Relays = relays } },
        // Relays that never answer would leave Search looking
        UICmd.ofAsyncPerform (fun () -> Async.Sleep 15000) () (fun () -> LookupEnded subscription)

    /// Whether an event is what the lookup is for
    let private isLookedFor (target: Search.Target) (event: Event) =
        match target with
        | Search.Note (eventId, _, _) -> EventId.toBytes event.Id = EventId.toBytes eventId
        | Search.Address (kind, author, identifier, _) -> isAt kind author identifier event
        | Search.Profile _ | Search.Nip05 _ -> false

    /// The newest notes of a list that Ndk holds, posted until a time if there is one. Ndk does
    /// not pass on again what it already received, for the feed or a thread, so the list reads
    /// it from here.
    let private storedNotesOf (source: NoteSource) (until: DateTime option) (model: Model) =
        let belongs (event: Event) =
            match source with
            | ByAuthor author -> AuthorId.equals event.PubKey author
            | WithHashtag hashtag -> hasHashtag hashtag event
            // Ndk records every relay that sent an event, even when it passed the event on once only
            | OnRelay relay ->
                let relay = RelayInformation.normalizeUrl relay
                NdkClient.seenOn event.Id model.Ndk |> List.exists (fun seen -> RelayInformation.normalizeUrl seen = relay)
        NdkClient.events model.Ndk
        |> List.filter (fun event ->
            event.Kind = Kind.Text && belongs event && until |> Option.forall (fun until -> event.CreatedAt <= until))
        |> List.truncate NoteList.pageSize
        |> List.map (fun event -> toFeedEvent (NdkClient.seenOn event.Id model.Ndk) event)

    /// Notes for a list of notes. The feed caches them, as it does a thread's, so its cards can
    /// show them.
    let private notesFound (source: NoteSource) (notes: FeedEvent list) =
        if notes.IsEmpty then Cmd.none
        else
            Cmd.batch [
                Cmd.ofMsg (HomeMsg (Home.FeedMsg (Feed.ThreadNotesReceived notes)))
                Cmd.ofMsg (HomeMsg (Home.NotesMsg (NoteList.NotesFound (source, notes))))
            ]

    let private handleSearchExternal (extMsg: Search.ExternalMsg) (model: Model) =
        match extMsg with
        | Search.NoOp -> model, Cmd.none
        | Search.Find (Search.Profile (author, relays)) ->
            openFoundProfile author relays model
        | Search.Find (Search.Nip05 identifier) ->
            model,
            UICmd.ofAsyncPerform lookupNip05 identifier (function
                | Ok author -> SearchMsg (Search.Nip05Resolved (identifier, author))
                | Error error -> SearchMsg (Search.SearchFailed error))
        | Search.Find (Search.Address (Kind.Metadata, author, _, relays)) ->
            // A profile's address: its page shows it
            openFoundProfile author relays model
        | Search.Find (Search.Note (eventId, relays, author) as target) ->
            // Ndk does not pass on the events it stored when relays send them again
            match NdkClient.tryEvent eventId model.Ndk with
            | Some event -> withHints (EventId.toHex eventId) relays model, openFoundNote "the note" (toFeedEvent (NdkClient.seenOn event.Id model.Ndk) event)
            | None -> lookUp target (noteFilter eventId) relays author model
        | Search.Find (Search.Address (kind, author, identifier, relays) as target) ->
            // The latest version Ndk holds, as events are newest first
            match NdkClient.events model.Ndk |> List.tryFind (isAt kind author identifier) with
            | Some event -> withHints (EventId.toHex event.Id) relays model, openFoundNote "the event" (toFeedEvent (NdkClient.seenOn event.Id model.Ndk) event)
            | None -> lookUp target (addressFilter kind author identifier) relays (Some author) model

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
        | Settings.OpenRelay url ->
            // Its page is one of Home's, over what Home showed, as for what Search finds
            Cmd.batch [
                Cmd.ofMsg (HomeMsg (Home.FeedMsg (Feed.ViewRelay url)))
                Cmd.ofMsg (NavigationMsg (Navigation.NavigateTo HomePage))
            ]
        | Settings.SecretKeyEntered secret ->
            let keyOwner = SecretKey.getPubKey secret
            match Navigation.currentAccount model.Navigation with
            // Its key would be lost when the visit ends: the account is added for that
            | Some _ when model.Navigation.Visit.IsSome ->
                let refusal = "This account is only visited, not added. To publish with it, add it with its nsec in the account switcher."
                Cmd.ofMsg (SettingsMsg (Settings.SecretKeyRefused refusal))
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

        { model with Store = newStore; Home = newHome2; Navigation = newNavigation }, Cmd.none

    let private updateModel (msg: Msg) (model: Model) : Model * Cmd<Msg> =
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
            handleSearchExternal extMsg { model with Search = newSearch }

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
                    UICmd.ofAsyncPerform (fun () -> Async.Sleep 300) () (fun () -> FetchQueuedNotes)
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
                    UICmd.ofAsyncPerform (fun () -> Async.Sleep 300) () (fun () -> FetchQueuedProfiles)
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
            // Every relay Ndk has open: the chosen ones, and those of the account's relay list,
            // of a visited account, or that a code named
            let connectedCount =
                snapshot.Relays |> Map.filter (fun _ status -> status = Nostra.Ndk.RelayPool.Connected) |> Map.count
            let statusCmds =
                changes
                |> List.choose (fun (url, status) ->
                    match status with
                    | RelayConnected -> Some $"Connected to {url}"
                    | RelayError error -> Some $"Connection to {url} failed: {error}"
                    | _ -> None)
                |> List.map (SetStatusMessage >> Cmd.ofMsg)
            // The relays the thread's note came from grow as more relays send it
            let threadRelaysCmd =
                match Home.thread model.Home with
                | Some thread ->
                    match NdkClient.seenOn thread.Note.Id model.Ndk with
                    | relays when relays <> thread.SeenOn ->
                        Cmd.ofMsg (HomeMsg (Home.ThreadMsg (Thread.RelaysSeen (thread.Note.Id, relays))))
                    | _ -> Cmd.none
                | None -> Cmd.none
            // And so do those of the note whose info is shown
            let eventInfoRelaysCmd =
                match model.Home.Feed.EventInfo with
                | Some note ->
                    match NdkClient.seenOn note.Id model.Ndk with
                    | relays when relays |> List.exists (fun relay -> not (List.contains relay note.Relays)) ->
                        Cmd.ofMsg (HomeMsg (Home.FeedMsg (Feed.EventInfoRelaysSeen (note.Id, relays))))
                    | _ -> Cmd.none
                | None -> Cmd.none
            // And the author's page shows what the relays have sent of the author since
            let authorCmd =
                match Home.author model.Home with
                | Some page ->
                    let details = authorDetails page.Author model
                    if page.Details |> Option.exists (Author.Details.same details) then Cmd.none
                    else Cmd.ofMsg (AuthorDetailsFound (page.Author, details))
                | None -> Cmd.none
            // A relay's failure goes to its log when it starts. A relay that fails again the same
            // way before a snapshot sees it connecting is logged once.
            let now = DateTime.UtcNow
            let store =
                snapshot.Relays
                |> Map.fold (fun store relay status ->
                    match status with
                    | Nostra.Ndk.RelayPool.Failed error when model.RelayStatuses.TryFind relay <> Some status ->
                        DomainStore.logRelay relay { At = now; Kind = LogConnectionFailed; Message = error } store
                    | _ -> store)
                    model.Store
            { model with
                Store = store
                RelayStatuses = snapshot.Relays
                Settings = newSettings
                Stats =
                    { model.Stats with
                        EventsStored = snapshot.StoredEvents
                        RelaysConnected = connectedCount
                        ActiveSubscriptions = snapshot.Subscriptions } },
            Cmd.batch (threadRelaysCmd :: eventInfoRelaysCmd :: authorCmd :: statusCmds)

        | RelayLogged (relay, entry) ->
            { model with Store = DomainStore.logRelay relay entry model.Store }, Cmd.none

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

        | ThreadShown note ->
            model.ThreadSubscription |> Option.iter (fun subscription -> NdkClient.unsubscribe subscription model.Ndk)
            let root = NdkClient.tryEvent note.Id model.Ndk |> Option.bind (fun event -> extractRoot event.Tags)
            let threadIds = [ Some note.Id; root ] |> List.choose id |> List.map EventId.toBytes |> Set.ofList
            let isParent (eventId: EventId) = note.ReplyTo |> Option.exists (fun parent -> EventId.toBytes parent = EventId.toBytes eventId)
            // Ndk does not pass on the events it stored when relays send them again, so what it
            // holds of the thread is read from it: what names the note or the thread's root, and
            // the note the shown one replies to. A comment (NIP-22) names the root in its "E" tag.
            let stored =
                NdkClient.events model.Ndk
                |> List.filter (fun event ->
                    isParent event.Id
                    || threadReferences event.Tags |> List.exists (fun eventId -> threadIds.Contains (EventId.toBytes eventId)))
                |> List.map (fun event ->
                    match classifyEvent "" event with
                    | NoteEvent stored -> NoteEvent { stored with Relays = NdkClient.seenOn stored.Id model.Ndk }
                    | other -> other)
            let storedNotes = stored |> List.choose (function NoteEvent stored -> Some stored | _ -> None)
            let storedInteractions =
                stored |> List.choose (function NoteEvent _ -> None | other -> threadFeedMsg other)
            let parentToFetch =
                note.ReplyTo
                |> Option.filter (fun parent ->
                    not (model.Home.Feed.EventCache.ContainsKey (EventId.toBytes parent))
                    && not (storedNotes |> List.exists (fun stored -> isParent stored.Id)))
            let subscription = subscribeThread model.Ndk (currentAccount model) (hintsFor (EventId.toHex note.Id) model) note.Id root parentToFetch
            { model with ThreadSubscription = Some subscription },
            Cmd.batch [
                if not storedNotes.IsEmpty then
                    Cmd.ofMsg (HomeMsg (Home.FeedMsg (Feed.ThreadNotesReceived storedNotes)))
                for msg in storedInteractions do
                    Cmd.ofMsg (HomeMsg (Home.FeedMsg msg))
                Cmd.ofMsg (HomeMsg (Home.ThreadMsg (Thread.RelaysSeen (note.Id, NdkClient.seenOn note.Id model.Ndk))))
            ]

        | ThreadClosed ->
            model.ThreadSubscription |> Option.iter (fun subscription -> NdkClient.unsubscribe subscription model.Ndk)
            { model with ThreadSubscription = None }, Cmd.none

        | EventInfoShown note ->
            model.EventInfoSubscription |> Option.iter (fun subscription -> NdkClient.unsubscribe subscription model.Ndk)
            // The relays that sent it so far, then, as the relays are asked for it again, each
            // that has it: the relay snapshot adds them every second
            let subscription = subscribeSeenOn model.Ndk (currentAccount model) note.Id
            { model with EventInfoSubscription = Some subscription },
            Cmd.ofMsg (HomeMsg (Home.FeedMsg (Feed.EventInfoRelaysSeen (note.Id, NdkClient.seenOn note.Id model.Ndk))))

        | EventInfoClosed ->
            model.EventInfoSubscription |> Option.iter (fun subscription -> NdkClient.unsubscribe subscription model.Ndk)
            { model with EventInfoSubscription = None }, Cmd.none

        | RelayShown relay ->
            match DomainStore.relayDocument relay model.Store with
            // Asked again, as it is wanted again
            | Some (DocumentFailed _) ->
                { model with Store = DomainStore.setRelayDocument relay DocumentLoading model.Store }, fetchRelayDocumentOf relay
            | _ -> model, askRelayOwner relay model

        | RelayDocumentFetched (relay, result) ->
            let document =
                match result with
                | Ok (document, json) -> DocumentLoaded (document, json)
                | Error reason -> DocumentFailed reason
            let model = { model with Store = DomainStore.setRelayDocument relay document model.Store }
            model, (if Home.showsRelay relay model.Home then askRelayOwner relay model else Cmd.none)

        | AuthorRelayHintsFound (author, relays) ->
            // The newest first: a subscription goes to the first relays it names only
            let key = AuthorId.toHex author
            withHints key (relays @ hintsFor key model) model, Cmd.none

        | AuthorShown author ->
            model.AuthorSubscription |> Option.iter (fun (_, subscription) -> NdkClient.unsubscribe subscription model.Ndk)
            // What Ndk holds now, then what the relays send: the relay snapshot reads it again
            // every second. Relays that never answer would leave the page waiting.
            let subscription = subscribeAuthorPage model.Ndk (currentAccount model) (hintsFor (AuthorId.toHex author) model) author
            { model with AuthorSubscription = Some (author, subscription) },
            Cmd.batch [
                Cmd.ofMsg (AuthorDetailsFound (author, authorDetails author model))
                if (DomainStore.getCachedProfile author model.Store).IsNone then
                    handleHomeExternal model (Home.RequestProfile author)
                UICmd.ofAsyncPerform (fun () -> Async.Sleep 10000) () (fun () -> AuthorSearchEnded subscription)
            ]

        | AuthorDetailsFound (author, details) ->
            // The pictures of the accounts both follow: the profiles not loaded yet are asked for
            let missing =
                details.CommonFollows
                |> List.filter (fun follow -> (DomainStore.getCachedProfile follow model.Store).IsNone)
                |> List.map Home.RequestProfile
            model,
            Cmd.batch [
                Cmd.ofMsg (HomeMsg (Home.AuthorMsg (Author.DetailsFound (author, details))))
                if not missing.IsEmpty then
                    handleHomeExternal model (Home.Batch missing)
            ]

        | AuthorSearchEnded subscription ->
            match model.AuthorSubscription with
            | Some (author, shown) when shown = subscription ->
                model, Cmd.ofMsg (HomeMsg (Home.AuthorMsg (Author.SearchEnded author)))
            | _ -> model, Cmd.none

        | LookupEventReceived (subscription, relayUrl, event) ->
            match model.Lookup with
            | Some lookup when lookup.Subscription = subscription && isLookedFor lookup.Target event ->
                NdkClient.unsubscribe subscription model.Ndk
                // Its thread asks the same relays: the code named them, or its author writes there
                { withHints (EventId.toHex event.Id) lookup.Relays model with Lookup = None },
                let what = match lookup.Target with Search.Address _ -> "the event" | _ -> "the note"
                openFoundNote what (toFeedEvent [ relayUrl ] event)
            | _ -> model, Cmd.none

        | LookupEnded subscription ->
            match model.Lookup with
            | Some lookup when lookup.Subscription = subscription ->
                NdkClient.unsubscribe subscription model.Ndk
                let asked =
                    match lookup.Relays.Length with
                    | 0 -> "the ones the app reads"
                    | n -> $"the ones the app reads, and {n} more that the code names or its author writes to"
                { model with Lookup = None },
                Cmd.ofMsg (SearchMsg (Search.SearchFailed $"Not found: none of the relays asked has it. They were {asked}."))
            | _ -> model, Cmd.none

        | NotesWanted (source, until) ->
            model.NotesLoad |> Option.iter (fun load -> NdkClient.unsubscribe load.Subscription model.Ndk)
            // An author's notes are on the relays they write to, and on those a pasted code
            // named. A hashtag's are wherever people wrote them: the relays the app reads.
            let relays =
                match source with
                | ByAuthor author -> hintsFor (AuthorId.toHex author) model @ writeRelaysOf (Some author) model |> List.distinct
                | WithHashtag _ -> []
                // Asked of that relay alone
                | OnRelay relay -> [ relay ]
            let subscription =
                subscribeNoteList model.Ndk (currentAccount model) relays source until NoteList.pageSize
            { model with NotesLoad = Some { Source = source; Subscription = subscription; Until = until } },
            Cmd.batch [
                notesFound source (storedNotesOf source until model)
                // Relays that never answer would leave the page waiting
                UICmd.ofAsyncPerform (fun () -> Async.Sleep 10000) () (fun () -> NotesLoadEnded subscription)
            ]

        | ListedNoteReceived (subscription, note) ->
            match model.NotesLoad with
            | Some load when load.Subscription = subscription -> model, notesFound load.Source [ note ]
            | _ -> model, Cmd.none

        | NotesLoadEnded subscription ->
            match model.NotesLoad with
            | Some load when load.Subscription = subscription ->
                NdkClient.unsubscribe subscription model.Ndk
                { model with NotesLoad = None },
                Cmd.batch [
                    // What Ndk received meanwhile for something else is not passed on again
                    notesFound load.Source (storedNotesOf load.Source load.Until model)
                    Cmd.ofMsg (HomeMsg (Home.NotesMsg (NoteList.LoadEnded load.Source)))
                ]
            | _ -> model, Cmd.none

        | NotesClosed ->
            model.NotesLoad |> Option.iter (fun load -> NdkClient.unsubscribe load.Subscription model.Ndk)
            { model with NotesLoad = None }, Cmd.none

        | AuthorClosed ->
            model.AuthorSubscription |> Option.iter (fun (_, subscription) -> NdkClient.unsubscribe subscription model.Ndk)
            { model with AuthorSubscription = None }, Cmd.none

        | StartSession ->
            // The switcher names the other accounts after the profiles Ndk stored; the account
            // shown gets its own from showAccount
            let otherProfiles =
                model.Navigation.Accounts
                |> List.filter (fun account -> not (Navigation.isCurrentAccount account.PublicKey model.Navigation))
                |> List.choose (fun account ->
                    storedProfile account.PublicKey model
                    |> Option.map (fun profile -> Cmd.ofMsg (StoredProfileLoaded (account.PublicKey, profile))))
            // Without an account there is no feed: the app waits for one to be added
            let shown, showCmd =
                match model.Navigation.CurrentAccount with
                | Some account -> showAccount account model
                | None -> model, Cmd.none
            shown, Cmd.batch (Cmd.ofMsg ConnectToAllRelays :: showCmd :: otherProfiles)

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

    /// Writes the accounts file when an update changed what is saved of the accounts: one was
    /// added, shown, or given or stripped of its secret key
    let private saveAccounts (previous: Model) (model: Model, cmd: Cmd<Msg>) =
        let saved = Navigation.savedAccounts model.Navigation
        // Most updates leave Navigation as it was
        if LanguagePrimitives.PhysicalEquality previous.Navigation model.Navigation
           || not (AccountStore.differ (Navigation.savedAccounts previous.Navigation) saved) then
            model, cmd
        else
            match AccountStore.save model.AccountsFile saved with
            | Ok () -> model, cmd
            | Error error ->
                let status = $"The accounts could not be saved: {error}"
                eprintfn "%s" status
                model, Cmd.batch [ cmd; Cmd.ofMsg (SetStatusMessage status) ]

    /// Asks the relays shown, in Settings and on Home's pages, for their information documents
    /// (NIP-11), for their icons and names: each once, until it answers or fails
    let private askRelayDocuments (model: Model, cmd: Cmd<Msg>) =
        let wanted =
            (model.Settings.Relays.Relays |> List.map _.Url) @ Home.relaysShown model.Home
            |> List.filter (fun relay -> (DomainStore.relayDocument relay model.Store).IsNone)
            |> List.distinctBy RelayInformation.normalizeUrl
        if wanted.IsEmpty then
            model, cmd
        else
            { model with Store = wanted |> List.fold (fun store relay -> DomainStore.setRelayDocument relay DocumentLoading store) model.Store },
            Cmd.batch (cmd :: (wanted |> List.map fetchRelayDocumentOf))

    let update (msg: Msg) (model: Model) : Model * Cmd<Msg> =
        updateModel msg model |> saveAccounts model |> askRelayDocuments

    /// Home before an account is added: there is no feed to show
    let private welcomeView dispatch : Avalonia.FuncUI.Types.IView =
        StackPanel.create [
            StackPanel.orientation Orientation.Vertical
            StackPanel.horizontalAlignment HorizontalAlignment.Center
            StackPanel.verticalAlignment VerticalAlignment.Center
            StackPanel.maxWidth 420.0
            StackPanel.spacing 12.0
            StackPanel.children [
                TextBlock.create (Attrs.heading @ [
                    TextBlock.horizontalAlignment HorizontalAlignment.Center
                    TextBlock.text "Welcome to Nostra"
                ])
                TextBlock.create (Attrs.caption @ Attrs.wrappedText @ [
                    TextBlock.textAlignment TextAlignment.Center
                    TextBlock.text "Add an account to see its feed: its nsec to read and publish, or its npub or hex public key to read only."
                ])
                Button.create (Attrs.primaryButton @ [
                    Button.horizontalAlignment HorizontalAlignment.Center
                    Button.content "Add account"
                    Button.onClick (fun _ -> dispatch (NavigationMsg Navigation.OpenAccountSwitcher))
                ])
            ]
        ]

    let private contentView (model: Model) dispatch =
        match model.Navigation.CurrentPage with
        // Without an account there is no feed, but a page Search opened is shown
        | HomePage when model.Navigation.CurrentAccount.IsNone && not (Home.showsPage model.Home) ->
            welcomeView dispatch
        | HomePage ->
            let canPublish = Navigation.currentAccount model.Navigation |> Option.exists _.SecretKey.IsSome
            Home.view model.Store model.Home canPublish model.Settings.Relays.Relays (HomeMsg >> dispatch)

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
            Settings.view model.Settings (Navigation.currentAccount model.Navigation) model.AccountsFile (fun relay -> DomainStore.relayDocument relay model.Store) (SettingsMsg >> dispatch)

    let view (model: Model) dispatch =
        DockPanel.create [
            DockPanel.background Colors.contentBackground
            DockPanel.children [
                // Left sidebar with navigation
                Navigation.view model.Navigation model.Stats (NavigationMsg >> dispatch)

                // Main content area, under the bar of a visit. The bar comes after the content,
                // so the content keeps its place among the children when the bar comes and goes.
                Grid.create [
                    Grid.rowDefinitions "Auto,*"
                    Grid.children [
                        Border.create [
                            Grid.row 1
                            Border.child (contentView model dispatch)
                        ]
                        match Navigation.visitBar model.Navigation (NavigationMsg >> dispatch) with
                        | Some bar -> Border.create [ Grid.row 0; Border.child bar ]
                        | None -> ()
                    ]
                ]
            ]
        ]

    /// Routes Ndk's callbacks into the app and starts watching Ndk's relay state.
    /// Returns the watcher, to be disposed with the subscription.
    let initializeNostrClient (ndk: NdkClient.NdkClient) (dispatch: Msg -> unit) =
        dispatchRef <- Some dispatch
        let toFeed = Home.FeedMsg >> HomeMsg >> dispatch
        let onEvent relayUrl subscriptionId owner event =
            match classifyEvent relayUrl event with
            // What Search looks for, whatever its kind: it opens as a thread, not in the feed
            | _ when isLookupSubscription subscriptionId -> dispatch (LookupEventReceived (subscriptionId, relayUrl, event))
            // A thread's notes are kept for it, not shown in the feed
            | update when isThreadSubscription subscriptionId -> threadFeedMsg update |> Option.iter toFeed
            // A list's notes are for the page that shows them, not for the feed
            | update when isNoteListSubscription subscriptionId ->
                match update with
                | NoteEvent note -> dispatch (ListedNoteReceived (subscriptionId, note))
                | _ -> ()
            // Asked for again only to learn which relays have it
            | _ when isEventInfoSubscription subscriptionId -> ()
            // The author's page reads the rest from Ndk: their follow list must not be taken
            // for the account's when the page is the account's own
            | update when isAuthorPageSubscription subscriptionId ->
                match update with
                | ProfileEvent (author, profile) -> dispatch (NostrProfileReceived (author, profile))
                | _ -> ()
            | NoteEvent note -> dispatch (NostrEventReceived (owner, note))
            | RepostEvent (item, repost) ->
                dispatch (NostrEventReceived (owner, item))
                toFeed (Feed.RepostReceived repost)
            | ReactionEvent reaction -> toFeed (Feed.ReactionReceived reaction)
            | ZapEvent zap -> toFeed (Feed.ZapReceived zap)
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
                if isAuthorPageSubscription subscriptionId then
                    dispatch (AuthorSearchEnded subscriptionId)
                if isLookupSubscription subscriptionId then
                    dispatch (LookupEnded subscriptionId)
                if isNoteListSubscription subscriptionId then
                    dispatch (NotesLoadEnded subscriptionId)
                onEose subscriptionId
            OnNotice = fun relayUrl notice ->
                dispatch (RelayLogged (relayUrl, { At = DateTime.UtcNow; Kind = LogNotice; Message = notice }))
                dispatch (SetStatusMessage $"[{relayUrl}] Notice: {notice}")
            // A subscription the relay ended. Some relays answer CLOSE with an empty CLOSED: only
            // those with a reason are worth showing.
            OnSubscriptionClosed = fun relayUrl subscription reason ->
                if not (String.IsNullOrWhiteSpace reason) then
                    dispatch (RelayLogged (relayUrl, { At = DateTime.UtcNow; Kind = LogClosed subscription; Message = reason }))
            OnPublishResult = fun relayUrl eventId accepted reason ->
                if not accepted then
                    dispatch (RelayLogged (relayUrl, { At = DateTime.UtcNow; Kind = LogRefused eventId; Message = reason }))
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
                wrappedDispatch App.StartSession
                watcher
            [ ["nostr"], sub ]

        Elmish.Program.mkProgram init App.update App.view
        |> Elmish.Program.withSubscription nostrSubscription
        |> Avalonia.FuncUI.Elmish.Program.withHost this
        |> Elmish.Program.run
