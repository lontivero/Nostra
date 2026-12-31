namespace Nostra.Desktop

open System
open Avalonia.Controls
open Avalonia.FuncUI.DSL
open Avalonia.Layout
open Avalonia.Media
open Avalonia.Threading
open Nostra
open Nostra.Client.Request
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

    /// A gift wrap of a private message (NIP-17) sent from here, for one member of its room: the
    /// relays it went to (by relay key), those of the member's list of relays for private messages
    type MessageWrap = {
        Message: string
        Member: string
        Relays: Set<string>
        Refused: Set<string>
        LastRefusal: string option
    }

    /// A private message waiting for the relays its members receive messages on (kind 10050),
    /// asked for as it was sent: it goes to those members once the relays answered
    type PendingMessage = {
        Rumor: Rumor
        Secret: SecretKey
        Members: AuthorId list
    }

    /// What Search looks for on the relays, when it is not stored here
    type Lookup = {
        Subscription: SubscriptionId
        Target: Search.Target
        /// The relays asked besides the ones the app reads: the ones the code named, and the
        /// author's write relays
        Relays: string list
    }

    /// What a list of notes asked the relays for, and for which list
    type NotesLoad = {
        /// The column of Home's that lists them; None: the Articles page
        Column: int option
        Source: NoteSource
        Subscription: SubscriptionId
        Until: DateTime option
    }

    /// What the app asks of the notes on screen (`WatchedNotes`), which their cards count: one
    /// subscription, made again with the same id as the notes change (`NostrService.subscribeCounts`)
    type Counts = {
        Subscription: SubscriptionId option
        /// The notes it asks for, by their ids' hex
        Asked: Set<string>
        /// Whether every relay answered it: from then on it brings what comes, as it comes
        Answered: bool
        /// Until when what was done with each note came, by its id's hex: only what came after
        /// is asked for again, as Amethyst asks. Only for the notes whose author's relay list Ndk
        /// held then: the read relays it names, which the outbox model adds later, must be asked
        /// for everything.
        CompleteUntil: Map<string, DateTime>
    }

    module Counts =
        let empty = { Subscription = None; Asked = Set.empty; Answered = false; CompleteUntil = Map.empty }

        /// How far back what came before a note's `CompleteUntil` is asked for again: relays
        /// receive events late, and clocks differ
        let margin = TimeSpan.FromMinutes 2.0

        /// What is complete once the subscription stops asking for its notes, `now`: those it
        /// asked for, if every relay answered it, whose relays the outbox model knew (`routed`)
        let completeAt (now: DateTime) (routed: string -> bool) (counts: Counts) =
            if counts.Answered then
                counts.Asked
                |> Set.filter routed
                |> Set.fold (fun complete note -> complete |> Map.add note now) counts.CompleteUntil
            else
                counts.CompleteUntil

        /// The notes asked for everything, and those asked for what came after a time, and that
        /// time: the earliest of theirs, less the margin
        let split (complete: Map<string, DateTime>) (notes: Set<string>) =
            let fresh, caughtUp = notes |> Set.toList |> List.partition (complete.ContainsKey >> not)
            let since =
                if caughtUp.IsEmpty then None
                else Some ((caughtUp |> List.map (fun note -> complete[note]) |> List.min) - margin)
            fresh, caughtUp, since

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
        Messages: Messages.Model
        Bookmarks: Bookmarks.Model
        // The Articles page: the articles of the authors the account follows (`FollowedArticles`)
        Articles: NoteList.Model
        Search: Search.Model
        Settings: Settings.Model
        Stats: ConnectionStats
        StatusMessage: string
        // Metadata subscriptions whose EOSE starts the events subscription: the account and its contacts
        PendingMetadataSubscriptions: Map<string, AuthorId * AuthorId list>
        // The subscription of the feed's notes and reposts (subscribeEventsOnly), for the latest
        // follow list the account was shown with: a new list replaces it
        FeedSubscription: SubscriptionId option
        // The authors whose follow list was asked for since the account was shown, by hex: the
        // ones it follows, for its web of trust
        FollowListsAsked: Set<string>
        // Published events still waiting for answers, by event id (hex)
        Deliveries: Map<string, Delivery>
        // Notes to fetch together in one subscription, once the requests made close in time are in
        NotesToFetch: EventId list
        // The notes notifications are about, to fetch together the same way: for the feed's cache,
        // not for the feed
        NotifiedNotesToFetch: EventId list
        // Profiles to fetch together in one subscription, the same way as NotesToFetch
        ProfilesToFetch: AuthorId list
        // Where the accounts are saved
        AccountsFile: string
        // Where the settings are saved: settings.json, next to the accounts file
        SettingsFile: string
        // The relays the app uses besides an account's, and in place of the lists it lacks: the
        // config.json next to the accounts file (`AppConfig`)
        Config: AppConfig.Config
        // The bits of proof of work (NIP-13) each account gives its events, by the hex of its
        // public key, saved in the settings file. Settings > Content shows the current account's.
        ProofOfWork: Map<string, int>
        // The accounts whose events do not say they were published with the app (NIP-89's "client"
        // tag), by the hex of their public key, saved in the settings file (`ClientTagChoice`)
        WithoutClientTag: Set<string>
        // The events whose proof of work is being computed, to be published after, and the id of
        // the next
        Mining: Mining list
        NextMiningId: int
        // When each saved account last looked at its notifications, and the file it is saved in,
        // notifications.json, next to the accounts file
        NotificationsSeen: NotificationsStore.Saved
        NotificationsFile: string
        // What each saved account read of its private messages, and the file it is saved in,
        // messages.json, next to the accounts file
        MessagesRead: MessagesStore.Saved
        MessagesFile: string
        // The subscription of the account's gift wraps, and the relays it names: those it
        // receives private messages on (kind 10050), where others send them
        MessagesSubscription: (SubscriptionId * string list) option
        // The searches for the relays members of rooms receive messages on, and whom each is for
        MessageRelaysSearches: Map<SubscriptionId, AuthorId list>
        // The messages sent while their members' relays were being searched, by search
        PendingMessages: Map<SubscriptionId, PendingMessage list>
        // The gift wraps sent from here still waiting for answers, by event id (hex)
        MessageWraps: Map<string, MessageWrap>
        // The subscription of each thread Home's columns show, by column, for the replies,
        // reposts, reactions and zaps of its note
        ThreadSubscriptions: Map<int, SubscriptionId>
        // What is asked of the notes on screen, which their cards count
        Counts: Counts
        // The relay traffic panel, at the bottom of the window (`TrafficPanel`)
        Traffic: TrafficPanel.Model
        // The subscription of the note whose info is shown, for the relays that have it
        EventInfoSubscription: SubscriptionId option
        // The subscription of each author whose page Home's columns show, by column, for their
        // profile, follows and relay list
        AuthorSubscriptions: Map<int, AuthorId * SubscriptionId>
        // What Search looks for on the relays
        Lookup: Lookup option
        // The search of words (NIP-50) whose results Search shows, while the relays answer
        WordsSearch: SubscriptionId option
        // The notes each list of notes of Home's columns asked for, by column: an author's, a
        // hashtag's or a relay's
        NotesLoads: Map<int, NotesLoad>
        // The articles the Articles page asked for
        ArticlesLoad: NotesLoad option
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
        | MessagesMsg of Messages.Msg
        // A gift wrap for an account, from a relay: it may hold a private message (NIP-17)
        | GiftWrapReceived of AuthorId * Event
        // The messages gift wraps for an account held, and how many held none or could not be
        // opened. `stored`: they are the ones Ndk held when the account was shown.
        | ChatMessagesOpened of AuthorId * ChatMessage list * unopened: int * stored: bool
        // Someone's list of the relays they receive private messages on (kind 10050)
        | MessageRelaysReceived of Event
        // The account changed its relays for private messages here: its gift wraps are asked there
        | MessageRelaysListed of AuthorId * relays: string list
        // The relays answered a search for the relays members of rooms receive messages on, or took too long
        | MessageRelaysSearched of SubscriptionId
        // Home asked for a private message to an author: Messages, which Home opened, shows their room
        | WriteTo of AuthorId
        // A message'"'"'s content sent this: what it opens shows in Home, as from a note card
        | FromMessages of Feed.Msg
        | BookmarksMsg of Bookmarks.Msg
        // A note card of the Bookmarks page sent this: what it opens shows in Home
        | FromBookmarks of Feed.Msg
        | ArticlesMsg of NoteList.Msg
        // A card of the Articles page sent this: what it opens shows in Home
        | FromArticles of Feed.Msg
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
        // Something an event a relay sent tells an account, whatever subscription brought it
        | NotificationReceived of AuthorId * Notification
        // What Ndk stored of an account's notifications, read when it is shown
        | StoredNotificationsFound of AuthorId * Notification list
        // The notes notifications are about, fetched together as QueueNoteFetches does
        | QueueNotifiedNotes of EventId list
        | FetchQueuedNotifiedNotes
        // A note card of the notifications page sent this: what it opens shows in Home
        | FromNotifications of Feed.Msg
        // What a note Search found opens, in Home: a thread, an author's page, a picture...
        | FromSearch of Feed.Msg
        | NostrProfileReceived of AuthorId * Nostra.Profile
        | StoredProfileLoaded of AuthorId * Nostra.Profile   // From Ndk's event store
        // A profile's picture, downloaded from the URL
        | ProfileImageFetched of AuthorId * url: string * byte[]
        | NostrContactsReceived of AuthorId * AuthorId list
        // A follow list (kind 3) or relay list (kind 10002), whole: Settings shows the account's and
        // changes it (Follows, AccountRelays)
        | NostrListReceived of Event
        | NostrRelayListReceived of AuthorId * string list
        // The relays answered the subscription of an account's metadata, or took too long (the
        // account's key): if its lists of media servers and follows did not come, it has none
        | AccountMetadataEnded of SubscriptionId
        | AccountListsSearchEnded of AuthorId
        | NdkStateChanged of NdkClient.Snapshot
        | UpdateStats of (ConnectionStats -> ConnectionStats)
        // Metadata-first subscription flow
        | MetadataEoseReceived of subscriptionId: string
        // Ndk is attached: relays connect, and the saved account shown last is shown
        | StartSession
        // Removes the cached pictures kept long enough, then again an hour later
        | RemoveExpiredPictures
        // A column of Home's shows a note as a thread, or the column is closed
        | ThreadShown of column: int * FeedEvent
        | ThreadClosed of column: int
        // The notes on screen changed (`WatchedNotes`): their cards count what was done with them
        | NotesWatched of Set<string>
        // The relay traffic panel's messages
        | TrafficMsg of TrafficPanel.Msg
        // Every relay answered the subscription of what was done with them
        | CountsAnswered of SubscriptionId
        // What it brought, and whom it was for: a note, a repost, a reaction or a zap
        | CountsEventReceived of AuthorId option * NostrUpdate
        // A note's info is shown, or it is closed
        | EventInfoShown of FeedEvent
        | EventInfoClosed
        // A column of Home's shows an author's page, or the column is closed
        | AuthorShown of column: int * AuthorId
        | AuthorClosed of column: int
        // A relay's page is shown: its information document (NIP-11) is wanted, and its owner's profile
        | RelayShown of string
        // A relay answered with its information document, or did not
        | RelayDocumentFetched of relay: string * Result<RelayInformation.Document * string, string>
        // The relays a mention of an author named: their page looks there too
        | AuthorRelayHintsFound of AuthorId * relays: string list
        // What an author's page shows that Ndk holds, read anew, for the column that shows it
        | AuthorDetailsFound of column: int * AuthorId * Author.Details
        // Every relay answered the author page's subscription, or some took too long
        | AuthorSearchEnded of SubscriptionId
        // An event the lookup of Search brought, from the relay that sent it
        | LookupEventReceived of SubscriptionId * relayUrl: string * Event
        // Every relay asked answered the lookup, or some took too long
        | LookupEnded of SubscriptionId
        // A note a search of words found
        | SearchNoteFound of SubscriptionId * FeedEvent
        // Someone whose profile a search of words found: the newest of their profiles, and its date
        | SearchPersonFound of SubscriptionId * AuthorId * Nostra.Profile * publishedAt: DateTime
        // Every relay asked answered the search of words, or some took too long
        | WordsSearchEnded of SubscriptionId
        // A column of Home's that lists notes wants the newest, or those posted until a time
        | NotesWanted of column: int * NoteSource * until: DateTime option
        // The Articles page wants the newest articles, or those published until a time
        | ArticlesWanted of until: DateTime option
        // The column of a list of notes was closed
        | NotesClosed of column: int
        // A note a list of notes asked for
        | ListedNoteReceived of SubscriptionId * FeedEvent
        // Every relay answered the list of notes, or some took too long
        | NotesLoadEnded of SubscriptionId
        | ConnectToAllRelays
        | SetAccountSecretKey of SecretKey option
        // Publishing
        | EventSent of EventId * Delivery
        | PublishResult of relayUrl: string * EventId * accepted: bool * reason: string
        // An event to publish with proof of work (NIP-13): it is computed off the UI thread, and
        // can be canceled (Home's StopMining). `onFailure` runs when it is not published.
        | MinePublication of what: string * SecretKey * Publication * bits: int * extraRelays: string list * onFailure: Cmd<Msg>
        // Its proof of work was computed, or was canceled or failed (None)
        | PublicationMined of id: int * what: string * Event option * extraRelays: string list * onFailure: Cmd<Msg>

    let mutable dispatchRef: (Msg -> unit) option = None
    let mutable failedImageUrls: Set<string> = Set.empty
    let mutable pendingImageFetches: Set<string> = Set.empty

    /// The app on `ndk`, with the accounts saved in `accountsFile` and the settings in the
    /// settings.json beside it, and the relays in the config.json there (written from the shipped
    /// one the first time), and the spam rules in the spam-rules.cel there (the same). An accounts
    /// file that cannot be read is moved aside, so saving the accounts added next does not
    /// overwrite it. Settings that cannot be read are the defaults.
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
        let settingsFile = SettingsStore.pathNextTo accountsFile
        let settings =
            match SettingsStore.load settingsFile with
            | Ok settings -> settings
            | Error error ->
                eprintfn "The settings file could not be read (%s): the settings are the defaults." error
                SettingsStore.defaults
        // The relays: the first run writes the shipped config.json there
        let config, problems = AppConfig.load AppConfig.shippedPath (AppConfig.pathNextTo accountsFile)
        for problem in problems do
            eprintfn "The configuration could not be read whole (%s): what it lacks is the shipped one's, or no relay." problem
        // The spam rules, before anything is connected, so that no event comes unjudged: the first
        // run writes the shipped spam-rules.cel there
        let spamRulesFile = SpamRulesFile.pathNextTo accountsFile
        let spamRules = SpamRulesFile.load NdkClient.spamRuleLanguage SpamRulesFile.shippedPath spamRulesFile
        NdkClient.setSpamRules spamRules.Rules ndk
        match spamRules.Failure, spamRules.Problems with
        | Some failure, _ -> eprintfn "The spam rules could not be read (%s): the default ones apply." failure
        | None, [] -> ()
        | None, problems ->
            eprintfn "The spam rules in %s have problems: the default ones apply until they are fixed. %s"
                spamRulesFile (problems |> List.map Nostra.Ndk.SpamRules.Problem.text |> String.concat " ")
        let shippedSpamRules = SpamRulesFile.shippedText SpamRulesFile.shippedPath |> Result.toOption
        let notificationsFile = NotificationsStore.pathNextTo accountsFile
        let notificationsSeen =
            match NotificationsStore.load notificationsFile with
            | Ok saved -> saved
            | Error error ->
                eprintfn "The notifications file could not be read (%s): every notification counts as new." error
                Map.empty
        let messagesFile = MessagesStore.pathNextTo accountsFile
        let messagesRead =
            match MessagesStore.load messagesFile with
            | Ok saved -> saved
            | Error error ->
                eprintfn "The messages file could not be read (%s): the messages until now count as read." error
                Map.empty
        let navigation = Navigation.init () |> Navigation.withSavedAccounts saved
        { Store = DomainStore.empty
          Ndk = ndk
          Navigation = navigation
          // The feed of the account shown last, or the welcome screen without one
          Home =
            Home.init ()
            |> Home.withAccount navigation.CurrentAccount
            |> Home.update (Home.FeedMsg (Feed.PicturesChanged settings.Pictures)) |> fst
            |> Home.update (Home.FeedMsg (Feed.ApplicationsChanged config.Applications)) |> fst
          Notifications = Notifications.init None
          Messages = Messages.init None None
          Bookmarks = Bookmarks.init ()
          Articles = NoteList.init FollowedArticles
          Search = Search.init ()
          Settings = Settings.init settings.Pictures config.SharedRelays config.Applications (SpamRulesEditor.init spamRulesFile shippedSpamRules spamRules)
          Stats = { EventsReceived = 0; EventsStored = 0; RelaysConnected = 0; ActiveSubscriptions = 0 }
          StatusMessage = status
          PendingMetadataSubscriptions = Map.empty
          FeedSubscription = None
          FollowListsAsked = Set.empty
          Deliveries = Map.empty
          NotesToFetch = []
          NotifiedNotesToFetch = []
          ProfilesToFetch = []
          AccountsFile = accountsFile
          SettingsFile = settingsFile
          Config = config
          ProofOfWork = settings.ProofOfWork
          WithoutClientTag = settings.WithoutClientTag
          Mining = []
          NextMiningId = 0
          NotificationsSeen = notificationsSeen
          NotificationsFile = notificationsFile
          MessagesRead = messagesRead
          MessagesFile = messagesFile
          MessagesSubscription = None
          MessageRelaysSearches = Map.empty
          PendingMessages = Map.empty
          MessageWraps = Map.empty
          ThreadSubscriptions = Map.empty
          Counts = Counts.empty
          Traffic = TrafficPanel.init ()
          EventInfoSubscription = None
          AuthorSubscriptions = Map.empty
          Lookup = None
          WordsSearch = None
          NotesLoads = Map.empty
          ArticlesLoad = None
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

    /// Subscribes the feed to the notes and reposts of the accounts the account follows, in place
    /// of the subscription made for the follow list before: relays would send every note twice
    let private subscribeFeed (account: AuthorId) (contacts: AuthorId list) (model: Model) =
        model.FeedSubscription |> Option.iter (fun subscription -> NdkClient.unsubscribe subscription model.Ndk)
        { model with FeedSubscription = subscribeEventsOnly model.Ndk (Some account) contacts (getLatestEventTimestamp model) }

    /// Fills the feed of the account, whose column is open, with what Ndk stored of the authors it
    /// follows, and subscribes it to their notes, metadata first: once Ndk holds their profiles
    /// and relay lists (`MetadataEoseReceived`), or at once when it holds them all
    let private startFeed (account: AuthorId) (contacts: AuthorId list) (model: Model) =
        let users = NdkClient.users model.Ndk
        // The authors whose profile or relay list Ndk does not hold yet
        let authorsNeedingMetadata =
            contacts
            |> List.filter (fun contact ->
                match users |> Map.tryFind (AuthorId.toBytes contact) with
                | Some user -> user.Profile.IsNone || user.Relays.IsEmpty
                | None -> true)
            |> List.distinctBy AuthorId.toBytes
        // The stored notes of the contacts, newest first. The feed does not show replies, so they
        // do not count against the limit. Without contacts, the filter would ask for everyone's.
        let storedNotes =
            if contacts.IsEmpty then []
            else
                NdkClient.query [ Filter.all |> Filter.kinds [ Kind.Text; Kind.Repost ] |> Filter.authors contacts ] model.Ndk
                |> List.filter (isReply >> not)
                |> List.truncate 200  // Limit to avoid overwhelming the UI
        let storedNoteCmds =
            storedNotes |> List.map (fun event -> Cmd.ofMsg (HomeMsg (Home.FeedMsg (Feed.EventReceived (toFeedEvent [] event)))))
        // A list still waiting for its metadata is replaced by this one: its EOSE must not
        // subscribe the feed to the authors it named
        let pendingSubscriptions =
            let others = model.PendingMetadataSubscriptions |> Map.filter (fun _ (owner, _) -> not (AuthorId.equals owner account))
            match subscribeMetadataOnly model.Ndk (Some account) authorsNeedingMetadata with
            | Some subscriptionId -> others |> Map.add subscriptionId (account, contacts)
            | None -> others
        let model = { model with PendingMetadataSubscriptions = pendingSubscriptions }
        let model, status =
            if authorsNeedingMetadata.IsEmpty then
                subscribeFeed account contacts model,
                $"Loaded {contacts.Length} contacts, {storedNotes.Length} stored notes. Subscribing to new events..."
            else
                model,
                $"Loaded {contacts.Length} contacts, {storedNotes.Length} stored notes. Fetching metadata for {authorsNeedingMetadata.Length} authors..."
        model, Cmd.batch (storedNoteCmds @ [ Cmd.ofMsg (SetStatusMessage status) ])

    /// The feed, as its column opens: of the account shown, from the follows it has now. A follow
    /// list that arrives later fills it again (`NostrContactsReceived`).
    let private openFeed (model: Model) =
        match Home.feedAccount model.Home, Navigation.currentAccount model.Navigation with
        | Some feed, Some account when AuthorId.equals feed account.PublicKey -> startFeed feed account.Following model
        | _ -> model, Cmd.none

    /// Stops the feed, as its column closes: its subscription closes, and a metadata subscription
    /// still pending no longer subscribes it. The feed dropped its notes (`Feed.withShown`).
    let private stopFeed (model: Model) =
        model.FeedSubscription |> Option.iter (fun subscription -> NdkClient.unsubscribe subscription model.Ndk)
        { model with FeedSubscription = None; PendingMetadataSubscriptions = Map.empty }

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
          IsYou = isYou
          Events =
            // The newest version of each kind of theirs that is replaceable
            NdkClient.query [ Filter.all |> Filter.authors [ author ] ] model.Ndk
            |> List.filter Event.isReplaceable
            |> List.groupBy _.Kind
            |> List.choose (snd >> Event.newestVersion)
            |> List.sortBy _.Kind
            |> List.map (fun event -> { Id = event.Id; Kind = event.Kind; CreatedAt = event.CreatedAt } : Author.PublishedEvent) }

    /// The details of the account's own page, in Settings > Account, when they changed and the
    /// tab is shown: reading them goes through every event Ndk holds
    let private accountPageDetails (model: Model) =
        match model.Settings.Profile with
        | Some page when Home.showsPage SettingsPage model.Home && model.Settings.CurrentTab = Settings.AccountTab ->
            let details = authorDetails page.Author model
            if page.Details |> Option.exists (Author.Details.same details) then Cmd.none
            else Cmd.ofMsg (SettingsMsg (Settings.ProfileMsg (Author.DetailsFound (page.Author, details))))
        | _ -> Cmd.none

    let private toUserProfile (profile: Domain.Profile) (pictureData: byte[] option) : UserProfile = {
        AuthorId = profile.AuthorId
        Name = profile.Name
        DisplayName = profile.DisplayName
        About = profile.About
        Picture = profile.Picture
        PictureData = pictureData
        Nip05 = profile.Nip05
    }

    /// The notifications of an account that Ndk holds, newest first, judged by the spam filter as
    /// it is now: a note may have been stored before the filter, or before its web of trust. Ndk
    /// never passes on again what it stored, when relays send it again. Off the UI thread.
    let private storedNotifications (account: AuthorId) (ndk: NdkClient.NdkClient) = async {
        do! Async.SwitchToThreadPool ()
        // The filter trusts the accounts and whom they follow: showAccount has just added this one
        let! _ = NdkClient.awaitAccount account ndk
        // What tags it, of the kinds that notify, as the notifications subscription asks
        let found =
            NdkClient.query [ Filter.all |> Filter.kinds notificationKinds |> Filter.referenceAuthor [ account ] ] ndk
            |> List.filter (fun event -> (notificationOf [] account event).IsSome)
        let accepted = NdkClient.accepted found ndk
        return
            accepted
            |> List.truncate Notifications.limit
            |> List.choose (fun event -> notificationOf (NdkClient.seenOn event.Id ndk) account event)
    }

    // ---- Private messages (NIP-17) ----

    let private toMessages (msg: Messages.Msg) = MessagesMsg msg

    /// The relays an author receives private messages on: for the account shown, its list as
    /// Settings > Relays has it (changed here at once); for others, the newest Ndk holds. None:
    /// no list is known.
    let private messageRelaysFor (author: AuthorId) (model: Model) =
        if currentAccount model |> Option.exists (AuthorId.equals author) then
            RelayTagList.known model.Settings.MessageRelays
        else
            messageRelaysOf author model.Ndk

    /// Makes the account's subscription of gift wraps name `relays`, its relays for private
    /// messages, when they changed: made again with the same id, which Ndk takes as a replacement
    let private followMessageRelays (account: AuthorId) (relays: string list) (model: Model) =
        let keys (urls: string list) = urls |> List.map RelayInformation.normalizeUrl |> Set.ofList
        match model.MessagesSubscription with
        | Some (subscription, named) when currentAccount model |> Option.exists (AuthorId.equals account) && keys named <> keys relays ->
            subscribeMessages model.Ndk account relays subscription
            { model with MessagesSubscription = Some (subscription, relays) }
        | _ -> model

    /// Saves what the account read of its private messages. A visited account is not saved, and
    /// neither is what it read.
    let private saveMessagesRead (account: AuthorId) (read: MessagesRead) (model: Model) =
        if model.Navigation.Accounts |> List.exists (fun saved -> AuthorId.equals saved.PublicKey account) then
            let saved = model.MessagesRead |> Map.add (AuthorId.toHex account) read
            let cmd =
                match MessagesStore.save model.MessagesFile saved with
                | Ok () -> Cmd.none
                | Error error ->
                    let status = $"What was read of the messages could not be saved: {error}"
                    eprintfn "%s" status
                    Cmd.ofMsg (SetStatusMessage status)
            { model with MessagesRead = saved }, cmd
        else
            model, Cmd.none

    /// The account's private messages that Ndk holds in their gift wraps, opened with its secret
    /// key, and how many it could not open (all of them, without the key). Off the UI thread:
    /// each opening takes two key exchanges.
    let private storedMessages (account: AuthorId) (secret: SecretKey option) (ndk: NdkClient.NdkClient) = async {
        do! Async.SwitchToThreadPool ()
        let giftWraps = NdkClient.query [ Filter.all |> Filter.kinds [ Kind.GiftWrap ] |> Filter.referenceAuthor [ account ] ] ndk
        return
            match secret with
            | Some secret -> openGiftWraps secret giftWraps
            | None -> [], giftWraps.Length
    }

    /// The account shown, with its secret key here, when it is `account`
    let private secretOf (account: AuthorId) (model: Model) =
        Navigation.currentAccount model.Navigation
        |> Option.filter (fun shown -> AuthorId.equals shown.PublicKey account)
        |> Option.bind _.SecretKey

    /// Shows an account (Navigation already has it as the current account): Ndk keeps its relays
    /// connected and fetches its profile, contacts and relay list, which start its feed.
    let private showAccount (account: AuthorId) (model: Model) =
        // Ndk connects the relays of the account's relay list, as it knows it now and as it changes
        NdkClient.addAccount account model.Ndk
        // And logs in as the account on the relays that want a login, when the app has its key
        // (before the subscriptions, which relays may refuse without it)
        Navigation.currentAccount model.Navigation
        |> Option.filter (fun shown -> AuthorId.equals shown.PublicKey account)
        |> Option.iter (fun shown -> NdkClient.setSigner account shown.SecretKey model.Ndk)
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
            { model with
                Store = { model.Store with CurrentUser = Some account }
                // Home's column, if open, shows its feed
                Home = Home.withAccount (Some account) model.Home
                // Those that came after it last looked are new
                Notifications = Notifications.init (model.NotificationsSeen |> Map.tryFind (AuthorId.toHex account))
                Messages = Messages.init (Some account) (Some read)
                MessagesSubscription = Some (messagesSubscription, messageRelays)
                Settings =
                    { model.Settings with
                        ProofOfWork = ProofOfWork.ofAccount account model.ProofOfWork
                        NamesClient = ClientTagChoice.ofAccount account model.WithoutClientTag
                        // Settings > Account: the account's page, which the relay snapshots keep up to date
                        Profile = Some (Author.init account) } }
        let model, savedRead = if isNewRead then saveMessagesRead account read model else model, Cmd.none
        model,
        Cmd.batch [
            savedRead
            UICmd.ofAsyncPerform (storedMessages account (secretOf account model)) model.Ndk (fun (messages, unopened) ->
                ChatMessagesOpened (account, messages, unopened, true))
            Cmd.ofMsg (SettingsMsg (Settings.ProfileMsg (Author.DetailsFound (account, authorDetails account model))))
            yield! (storedAccountMsgs @ storedLists @ storedReactions) |> List.map Cmd.ofMsg
            // The relays answer at all-EOSE (AccountMetadataEnded), or not at all
            UICmd.ofAsyncPerform (fun () -> Async.Sleep 10000) () (fun () -> AccountListsSearchEnded account)
            UICmd.ofAsyncPerform (storedNotifications account) model.Ndk (fun found -> StoredNotificationsFound (account, found))
        ]

    /// Stops showing an account: Ndk closes its subscriptions (and the relays only it needed), and
    /// what the app shows for it is dropped. What is the same for every account (profiles, notes,
    /// link previews, relays, deliveries) is kept.
    let private leaveAccount (account: AuthorId) (model: Model) =
        NdkClient.removeAccount account model.Ndk
        // The connections it logged in on stay logged in until they end
        NdkClient.setSigner account None model.Ndk
        model.ThreadSubscriptions |> Map.iter (fun _ subscription -> NdkClient.unsubscribe subscription model.Ndk)
        model.Counts.Subscription |> Option.iter (fun subscription -> NdkClient.unsubscribe subscription model.Ndk)
        model.EventInfoSubscription |> Option.iter (fun subscription -> NdkClient.unsubscribe subscription model.Ndk)
        model.AuthorSubscriptions |> Map.iter (fun _ (_, subscription) -> NdkClient.unsubscribe subscription model.Ndk)
        model.Lookup |> Option.iter (fun lookup -> NdkClient.unsubscribe lookup.Subscription model.Ndk)
        model.NotesLoads |> Map.iter (fun _ load -> NdkClient.unsubscribe load.Subscription model.Ndk)
        model.ArticlesLoad |> Option.iter (fun load -> NdkClient.unsubscribe load.Subscription model.Ndk)
        { model with
            Home = Home.forAnotherAccount model.Home
            // The articles of whom the new account follows are asked for when the page shows
            Articles = NoteList.init FollowedArticles
            ArticlesLoad = None
            Notifications = Notifications.init None
            // Ndk closed the subscription of its gift wraps with the account. Sent messages still
            // waiting for relays are dropped with the page that shows them.
            Messages = Messages.init None None
            MessagesSubscription = None
            PendingMessages = Map.empty
            MessageWraps = Map.empty
            Bookmarks = Bookmarks.forAnotherAccount model.Bookmarks
            // A lookup belonged to the account: Ndk closed it with the account
            Search = { model.Search with Status = (match model.Search.Status with Search.Looking _ -> Search.Idle | status -> status) }
            Settings = Settings.forAnotherAccount model.Settings
            PendingMetadataSubscriptions = Map.empty
            // Ndk closed it with the account
            FeedSubscription = None
            FollowListsAsked = Set.empty
            ThreadSubscriptions = Map.empty
            // Its relays are not the next account's: what came is asked for again, from the
            // notes on screen once they change
            Counts = Counts.empty
            EventInfoSubscription = None
            AuthorSubscriptions = Map.empty
            Lookup = None
            NotesLoads = Map.empty
            // Notes quoted in the feed being left would show up in the new feed as its own notes
            NotesToFetch = []
            NotifiedNotesToFetch = [] }

    /// The feed's message for what a thread shows: a note (kept, not shown in the feed), or a
    /// repost, reaction or zap of a note
    let private threadFeedMsg (update: NostrUpdate) =
        match update with
        | NoteEvent note -> Some (Feed.ThreadNotesReceived [ note ])
        | RepostEvent (_, repost) -> Some (Feed.RepostReceived repost)
        | ReactionEvent reaction -> Some (Feed.ReactionReceived reaction)
        | ZapEvent zap -> Some (Feed.ZapReceived zap)
        | _ -> None

    /// What the notifications page asks of `account`'s notifications
    let private handleNotificationsExternal (account: AuthorId option) (extMsg: Notifications.ExternalMsg) (model: Model) =
        match extMsg with
        | Notifications.NoOp -> model, Cmd.none
        | Notifications.NotesWanted eventIds -> model, Cmd.ofMsg (QueueNotifiedNotes eventIds)
        | Notifications.SeenChanged seen ->
            match account with
            // A visited account is not saved, and neither is what it saw
            | Some account when model.Navigation.Accounts |> List.exists (fun saved -> AuthorId.equals saved.PublicKey account) ->
                let saved = model.NotificationsSeen |> Map.add (AuthorId.toHex account) seen
                let cmd =
                    match NotificationsStore.save model.NotificationsFile saved with
                    | Ok () -> Cmd.none
                    | Error error ->
                        let status = $"What the notifications seen are could not be saved: {error}"
                        eprintfn "%s" status
                        Cmd.ofMsg (SetStatusMessage status)
                { model with NotificationsSeen = saved }, cmd
            | _ -> model, Cmd.none
        // Its thread, over what Home shows: the feed's cache has the notes notifications are about
        | Notifications.ShowNote (eventId, opening) ->
            match model.Home.Feed.EventCache |> Map.tryFind (EventId.toBytes eventId) with
            | Some note -> model, Cmd.ofMsg (FromNotifications (Feed.placed opening (Feed.ViewThread note)))
            | None ->
                match NdkClient.tryEvent eventId model.Ndk with
                | Some event -> model, Cmd.ofMsg (FromNotifications (Feed.placed opening (Feed.ViewThread (toFeedEvent (NdkClient.seenOn eventId model.Ndk) event))))
                | None -> model, Cmd.none
        | Notifications.ShowAuthor (author, opening) -> model, Cmd.ofMsg (FromNotifications (Feed.placed opening (Feed.ViewAuthor author)))

    let private updateNotifications (account: AuthorId option) (msg: Notifications.Msg) (model: Model) =
        let updated, extMsg = Notifications.update msg model.Notifications
        handleNotificationsExternal account extMsg { model with Notifications = updated }

    /// Notifications of the account shown. The notes among them go to the feed's cache, which
    /// draws their cards and asks for what they show, and the profiles of who did them are asked for.
    let private receiveNotifications (notifications: Notification list) (model: Model) =
        let model, cmd = updateNotifications (currentAccount model) (Notifications.Received notifications) model
        let notes = notifications |> List.choose Notification.note
        let authors = notifications |> List.choose _.From
        model,
        Cmd.batch [
            cmd
            if not notes.IsEmpty then
                Cmd.ofMsg (HomeMsg (Home.FeedMsg (Feed.ThreadNotesReceived notes)))
            if not authors.IsEmpty then
                Cmd.ofMsg (HomeMsg (Home.FeedMsg (Feed.ProfilesWanted authors)))
        ]

    let private handleNavigationExternal (extMsg: Navigation.ExternalMsg) (model: Model) =
        match extMsg with
        | Navigation.NoOp -> model, Cmd.none
        | Navigation.RelayTrafficToggled -> model, Cmd.ofMsg (TrafficMsg TrafficPanel.Toggle)
        | Navigation.LookUpAccount address ->
            model,
            UICmd.ofAsyncPerform lookupNip05 address (fun found -> NavigationMsg (Navigation.AccountAddressResolved (address, found)))
        // A page chosen in the sidebar: its column of Home's opens after the others, or scrolls
        // into view when it is open. What opening and closing it does is `followPages`'.
        | Navigation.PageChosen page ->
            let isOpen = Home.showsPage page model.Home
            let pageCmd =
                match page with
                // Opened from the sidebar, Messages shows the list of chats; open, the chat shown
                | MessagesPage when not isOpen -> Cmd.ofMsg (MessagesMsg Messages.CloseRoom)
                // Articles asks for the newest articles each time it is chosen, keeping the
                // older ones it loaded
                | ArticlesPage when isOpen -> Cmd.ofMsg (ArticlesWanted None)
                | _ -> Cmd.none
            model, Cmd.batch [ pageCmd; Cmd.ofMsg (HomeMsg (Home.OpenPage (page, Home.AtEnd))) ]
        | Navigation.AccountSwitched (previous, current) ->
            // With the notifications' column open, the account left saw what came while it was, and
            // the account shown now sees its own
            let onNotifications = Home.showsPage NotificationsPage model.Home
            let model, seenCmd =
                match previous with
                | Some previous when onNotifications -> updateNotifications (Some previous) (Notifications.Left DateTime.UtcNow) model
                | _ -> model, Cmd.none
            let left =
                match previous with
                | Some previous -> leaveAccount previous model
                | None -> model
            match current with
            | Some current ->
                let shown, cmd = showAccount current left
                let shown, openedCmd =
                    if onNotifications then updateNotifications (Some current) (Notifications.Opened DateTime.UtcNow) shown
                    else shown, Cmd.none
                let name =
                    Navigation.currentAccount shown.Navigation
                    |> Option.map _.Name
                    |> Option.defaultValue (formatAuthorId current)
                let status =
                    if shown.Navigation.Visit.IsSome then $"Viewing the feed of {name}" else $"Switched to account: {name}"
                // With Messages' column open, the new account's room shown is read
                let messagesCmd =
                    if Home.showsPage MessagesPage shown.Home then Cmd.ofMsg (MessagesMsg Messages.PageShown) else Cmd.none
                shown, Cmd.batch [ seenCmd; cmd; openedCmd; messagesCmd; Cmd.ofMsg (SetStatusMessage status) ]
            // A visit started without an account ended: there is no feed to show
            | None ->
                { left with Store = { left.Store with CurrentUser = None }; Home = Home.withAccount None left.Home }, seenCmd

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

    /// Sends a signed event to the connected main relays, to the relays the outbox model picks
    /// (NIP-65), and to `extraRelays`. When it cannot be sent, `onFailure` runs.
    let private publishEvent (model: Model) (what: string) (event: Event) (extraRelays: string list) (onFailure: Cmd<Msg>) =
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
                // Notes are shown at once (replies and comments only go to the feed's cache);
                // reposts are not. A note whose proof of work took a while may be of an account no
                // longer shown.
                if (event.Kind = Kind.Text || event.Kind = Kind.Comment) && currentAccount model |> Option.exists (AuthorId.equals event.PubKey) then
                    Cmd.ofMsg (HomeMsg (Home.FeedMsg (Feed.EventReceived (toFeedEvent [] event))))
                // A reaction and a deletion count at once too: Ndk does not pass on what is
                // published from here
                match classifyEvent "" event with
                | ReactionEvent reaction -> Cmd.ofMsg (HomeMsg (Home.FeedMsg (Feed.ReactionReceived reaction)))
                | DeletionEvent (author, eventIds) -> Cmd.ofMsg (HomeMsg (Home.FeedMsg (Feed.ReactionsDeleted (author, eventIds))))
                | _ -> ()
            ]

    /// The bits of proof of work (NIP-13) the account shown gives its events (Settings > Content)
    let private accountProofOfWork (model: Model) =
        currentAccount model
        |> Option.map (fun account -> ProofOfWork.ofAccount account model.ProofOfWork)
        |> Option.defaultValue 0

    /// Whether an account's events say they were published with the app (NIP-89's "client" tag,
    /// Settings > Content)
    let private namesClient (account: AuthorId) (model: Model) =
        ClientTagChoice.ofAccount account model.WithoutClientTag

    /// Signs a publication with the current account's key, with `proofOfWork` bits of proof of
    /// work (NIP-13) and the app's "client" tag unless the account left it out, and sends it as
    /// `publishEvent` does. Proof of work is computed off the UI thread first (`MinePublication`).
    let private publish (model: Model) (what: string) (publication: Publication) (proofOfWork: int) (extraRelays: string list) (onFailure: Cmd<Msg>) =
        match Navigation.currentAccount model.Navigation with
        | Some { SecretKey = Some secret } when proofOfWork > 0 ->
            Cmd.ofMsg (MinePublication (what, secret, publication, proofOfWork, extraRelays, onFailure))
        | Some ({ SecretKey = Some secret } as account) ->
            let signed = signPublication secret 0 (namesClient account.PublicKey model) Threading.CancellationToken.None publication
            publishEvent model what signed extraRelays onFailure
        | _ ->
            Cmd.batch [ onFailure; Cmd.ofMsg (SetStatusMessage "Cannot publish: add the account's secret key in Settings > Account") ]

    /// Asks for the account's reactions to be deleted (NIP-09), where they went: the relays that
    /// sent them, and those Ndk sends a reaction to (its author's, and the read relays of the
    /// author of the note)
    let private deleteReactions (model: Model) (reactions: Reaction list) =
        let relays =
            reactions
            |> List.collect (fun reaction ->
                NdkClient.seenOn reaction.Id model.Ndk
                @ (NdkClient.tryEvent reaction.Id model.Ndk
                   |> Option.map (fun event -> NdkClient.outboxRelays event model.Ndk)
                   |> Option.defaultValue []))
            |> List.distinct
        let deletion = Deletion [ for reaction in reactions -> reaction.Id, Kind.Reaction ]
        publish model "Deletion" deletion (accountProofOfWork model) relays Cmd.none

    /// What a delivery of the account's list of media servers is called. Settings > Media shows
    /// what the relays did with it.
    let private mediaServersWhat = "The list of media servers"

    let private toMediaServers (msg: MediaServers.Msg) =
        SettingsMsg (Settings.MediaServersMsg msg)

    /// What a delivery of the account's follow list is called, published or broadcast. Settings >
    /// Follows shows what the relays did with it.
    let private followListWhat = "The follow list"

    let private toFollows (msg: Follows.Msg) =
        SettingsMsg (Settings.FollowsMsg msg)

    /// What a delivery of the account's relay list is called, published or broadcast. Settings >
    /// Relays shows what the relays did with it.
    let private relayListWhat = "The relay list"

    let private toAccountRelays (msg: AccountRelays.Msg) =
        SettingsMsg (Settings.AccountRelaysMsg msg)

    /// What a delivery of the account's profile is called, published or broadcast. Settings >
    /// Account shows what the relays did with it.
    let private profileWhat = "The profile"

    let private toProfileEditor (msg: ProfileEditor.Msg) =
        SettingsMsg (Settings.ProfileEditorMsg msg)

    /// What a delivery of the account's list of relays for private messages is called. Settings >
    /// Relays shows what the relays did with it.
    let private messageRelaysWhat = "The list of message relays"

    let private toMessageRelays (msg: RelayTagList.Msg) =
        SettingsMsg (Settings.MessageRelaysMsg msg)

    /// What a delivery of the account's list of search relays is called. Settings > Relays shows
    /// what the relays did with it.
    let private searchRelaysWhat = "The list of search relays"

    let private toSearchRelays (msg: RelayTagList.Msg) =
        SettingsMsg (Settings.SearchRelaysMsg msg)

    /// What a delivery of the account's mute list is called. Settings > Muted shows what the
    /// relays did with it.
    let private muteListWhat = "The mute list"

    let private toMutes (msg: MuteEditor.Msg) =
        SettingsMsg (Settings.MutesMsg msg)

    /// What a delivery of the account's bookmarks is called. The Bookmarks page shows what the
    /// relays did with them.
    let private bookmarksWhat = "The bookmarks"

    /// The private items of one of the account's lists (NIP-51), read with its secret key: none
    /// for an empty content, sealed without the key
    let private privateItemsOf (secret: SecretKey option) (event: Event) =
        if String.IsNullOrWhiteSpace event.Content then PrivateList.Read []
        else
            match secret with
            | None -> PrivateList.Sealed
            | Some secret ->
                match PrivateItems.decrypt secret event.Content with
                | Ok tags -> PrivateList.Read tags
                | Error reason -> PrivateList.Unreadable reason

    /// Uploads a file to the account's media servers (Settings > Media), in the order of its list,
    /// off the UI thread, and answers with what the server says of it or why none took it
    let private uploadToMediaServers (model: Model) (media: ClipboardMedia.Media) (answer: Result<Blossom.BlobDescriptor, string> -> Msg) =
        let mediaServers = model.Settings.MediaServers
        match Navigation.currentAccount model.Navigation |> Option.bind _.SecretKey, MediaServers.servers mediaServers with
        | None, _ ->
            Cmd.ofMsg (answer (Error "the account has no secret key here, and uploads are signed with it"))
        | Some _, [] when MediaServers.isSearching mediaServers ->
            Cmd.ofMsg (answer (Error "the list of media servers has not come from your relays yet: try again in a moment"))
        | Some _, [] ->
            Cmd.ofMsg (answer (Error "there is no media server to upload it to: add one in Settings > Media"))
        | Some secret, servers ->
            UICmd.ofAsyncEither
                (fun () -> uploadMedia secret servers media.ContentType media.Bytes) ()
                answer
                (fun ex -> answer (Error ex.Message))

    /// The relays answered for the account's lists, or took too long: they can be changed now
    let private accountListsSearched (account: AuthorId) =
        Cmd.batch [
            Cmd.ofMsg (toMediaServers MediaServers.SearchEnded)
            Cmd.ofMsg (toFollows Follows.SearchEnded)
            Cmd.ofMsg (toAccountRelays AccountRelays.SearchEnded)
            Cmd.ofMsg (toMessageRelays RelayTagList.SearchEnded)
            Cmd.ofMsg (toSearchRelays RelayTagList.SearchEnded)
            Cmd.ofMsg (toMutes MuteEditor.SearchEnded)
            Cmd.ofMsg (BookmarksMsg Bookmarks.SearchEnded)
            Cmd.ofMsg (toProfileEditor ProfileEditor.SearchEnded)
            Cmd.ofMsg (SettingsMsg (Settings.ProfileMsg (Author.SearchEnded account))) ]

    /// What a delivery shows besides the status: StatusMessage is not drawn yet
    let private deliveryShown (delivery: Delivery) =
        if delivery.What = mediaServersWhat then
            Cmd.ofMsg (toMediaServers (MediaServers.DeliveryChanged (deliveryStatus delivery)))
        elif delivery.What = followListWhat then
            Cmd.ofMsg (toFollows (Follows.DeliveryChanged (deliveryStatus delivery)))
        elif delivery.What = relayListWhat then
            Cmd.ofMsg (toAccountRelays (AccountRelays.DeliveryChanged (deliveryStatus delivery)))
        elif delivery.What = profileWhat then
            Cmd.ofMsg (toProfileEditor (ProfileEditor.DeliveryChanged (deliveryStatus delivery)))
        elif delivery.What = messageRelaysWhat then
            Cmd.ofMsg (toMessageRelays (RelayTagList.DeliveryChanged (deliveryStatus delivery)))
        elif delivery.What = searchRelaysWhat then
            Cmd.ofMsg (toSearchRelays (RelayTagList.DeliveryChanged (deliveryStatus delivery)))
        elif delivery.What = muteListWhat then
            Cmd.ofMsg (toMutes (MuteEditor.DeliveryChanged (deliveryStatus delivery)))
        elif delivery.What = bookmarksWhat then
            Cmd.ofMsg (BookmarksMsg (Bookmarks.DeliveryChanged (deliveryStatus delivery)))
        else
            Cmd.none

    /// The relays an author writes to, as far as Ndk knows their relay list: where their notes are
    let private writeRelaysOf (author: AuthorId option) (model: Model) =
        author
        |> Option.bind (fun author -> NdkClient.tryUser author model.Ndk)
        |> Option.map (fun user -> user.Relays |> List.choose (function uri, (ReadWrite | WriteOnly) -> Some uri.OriginalString | _ -> None))
        |> Option.defaultValue []

    /// A picture for the image viewer, as Settings > Content says: downloaded at its own size, and
    /// kept on disk when full-size pictures are cached; or else the copy the note shows
    let private loadViewerPicture (pictures: PictureSettings) (url: string) = async {
        // Large pictures take a while to decode: not on the UI thread
        do! Async.SwitchToThreadPool ()
        let download () = async {
            let! downloaded = downloadPicture url
            return downloaded, downloaded |> Result.bind ImageViewer.decode
        }
        match pictures.FullSizePictures with
        | DoNotDisplay ->
            // The picture loader's, at most 1024 pixels on a side, which the note loaded already
            let source = PictureSource.ofChoice pictures.NotePictures PictureCache.notes url
            let! bitmap = AsyncImageLoader.ImageLoader.AsyncImageLoader.ProvideImageAsync source |> Async.AwaitTask
            return
                match bitmap with
                | null -> Error "it could not be downloaded"
                | bitmap -> Ok bitmap
        | Display ->
            let! _, picture = download ()
            return picture
        | DisplayAndCache ->
            let folder = PictureCache.folderOf PictureCache.fullSize
            // A file that is not a picture the app can show is downloaded again
            match PictureCache.tryRead folder url |> Option.map ImageViewer.decode with
            | Some (Ok bitmap) -> return Ok bitmap
            | _ ->
                let! downloaded, picture = download ()
                match downloaded, picture with
                | Ok bytes, Ok _ -> PictureCache.write folder url bytes
                | _ -> ()
                return picture
    }

    /// Asks for the relays these authors receive private messages on, those Ndk has no list of
    /// and that no search asks for already, of the relays they write to too. The others are known.
    let private searchMessageRelays (authors: AuthorId list) (model: Model) =
        let searched = model.MessageRelaysSearches |> Map.values |> Seq.concat |> Seq.map AuthorId.toHex |> Set.ofSeq
        let wanted =
            authors
            |> List.distinctBy AuthorId.toHex
            |> List.filter (fun author -> (messageRelaysFor author model).IsNone && not (searched.Contains (AuthorId.toHex author)))
        if wanted.IsEmpty then
            model, None, Cmd.none
        else
            let relays = wanted |> List.collect (fun author -> writeRelaysOf (Some author) model |> List.truncate 3)
            let subscription = fetchMessageRelays model.Ndk (currentAccount model) wanted relays
            { model with MessageRelaysSearches = Map.add subscription wanted model.MessageRelaysSearches },
            Some subscription,
            // At all-EOSE, or after this
            UICmd.ofAsyncPerform (fun () -> Async.Sleep 8000) () (fun () -> MessageRelaysSearched subscription)

    /// What the Messages page knows of these authors' relays for private messages: those known
    let private knownMessageRelays (authors: AuthorId list) (model: Model) =
        authors |> List.choose (fun author -> messageRelaysFor author model |> Option.map (fun relays -> author, relays))

    /// Seals a private message for each of `members` and sends each gift wrap to the relays that
    /// member receives private messages on, and nowhere else (NIP-17). A member whose relays are
    /// not known yet waits for a search of them, unless `searched`: then they have none.
    let private deliverMessage (pending: PendingMessage) (searched: bool) (model: Model) =
        let messageId = EventId.toHex pending.Rumor.Id
        let isYou (author: AuthorId) = AuthorId.equals author pending.Rumor.PubKey
        let notDelivered (author: AuthorId) (reason: string) =
            Cmd.ofMsg (toMessages (Messages.DeliveryChanged (messageId, AuthorId.toHex author, Messages.NotDelivered reason)))
        let ready, waiting =
            if searched then pending.Members, []
            else pending.Members |> List.partition (fun author -> (messageRelaysFor author model).IsSome)
        let now = DateTime.UtcNow
        let model, cmds =
            ready
            |> List.fold (fun (model: Model, cmds) author ->
                match messageRelaysFor author model |> Option.defaultValue [] with
                | [] ->
                    let reason =
                        if isYou author then "you have no relays for private messages (kind 10050): set them in Settings > Relays"
                        else "they have no relays for private messages (kind 10050), and cannot receive any yet"
                    model, notDelivered author reason :: cmds
                | relays ->
                    let giftWrap = GiftWrap.create pending.Secret author now pending.Rumor
                    match NdkClient.publishTo relays giftWrap model.Ndk with
                    | [] -> model, notDelivered author "none of their relays for private messages is a relay's address" :: cmds
                    | sentTo ->
                        let wrap = { Message = messageId; Member = AuthorId.toHex author; Relays = Set.ofList sentTo; Refused = Set.empty; LastRefusal = None }
                        { model with MessageWraps = Map.add (EventId.toHex giftWrap.Id) wrap model.MessageWraps }, cmds) (model, [])
        match waiting with
        | [] -> model, Cmd.batch cmds
        | waiting ->
            let model, subscription, searchCmd = searchMessageRelays waiting model
            let waitingFor =
                // Asked by a search under way already: the message waits for that one
                subscription
                |> Option.orElse (model.MessageRelaysSearches |> Map.tryFindKey (fun _ authors -> authors |> List.exists (fun author -> waiting |> List.exists (AuthorId.equals author))))
            match waitingFor with
            | Some subscription ->
                let others = model.PendingMessages |> Map.tryFind subscription |> Option.defaultValue []
                { model with PendingMessages = Map.add subscription (others @ [ { pending with Members = waiting } ]) model.PendingMessages },
                Cmd.batch (searchCmd :: cmds)
            | None -> model, Cmd.batch (cmds @ (waiting |> List.map (fun author -> notDelivered author "their relays for private messages could not be asked for")))

    /// Writes a private message from the account shown to the members of a room
    let private sendMessage (members: AuthorId list) (content: string) (model: Model) =
        match Navigation.currentAccount model.Navigation with
        | Some { PublicKey = account; SecretKey = Some secret } ->
            let receivers = ChatMessage.othersFor account members
            let rumor = PrivateMessage.create account receivers DateTime.UtcNow None None content
            match ChatMessage.ofRumor rumor with
            | Some message ->
                // Shown at once, waiting for the relays
                let shown, sent = Messages.update (Messages.Sent message) model.Messages
                let model = { model with Messages = shown }
                let model, deliverCmd = deliverMessage { Rumor = rumor; Secret = secret; Members = message.Members } false model
                // What its content shows, drawn as a note's
                let wanted = Feed.wantedBy [ content ] |> List.map (Home.FeedMsg >> HomeMsg >> Cmd.ofMsg)
                model, sent, Cmd.batch (deliverCmd :: wanted)
            | None -> model, [], Cmd.none
        | _ ->
            model, [], Cmd.ofMsg (SetStatusMessage "Cannot send the message: add the account's secret key in Settings > Account")

    /// What a feed message from a page of the sidebar's menu opens: in the page's column, or
    /// right of it with `Feed.OpenRight` (after every column when it is not open; see
    /// `Home.PageFeedMsg`)
    let private openFrom (page: AppPage) (feedMsg: Feed.Msg) =
        Cmd.ofMsg (HomeMsg (Home.PageFeedMsg (page, feedMsg)))

    /// A page of the sidebar's menu, in its column of Home's: it opens where `opening` says from
    /// the column of `from`, the page it was asked from (after every column when that is not
    /// open), or scrolls into view when it is open
    let private showPage (from: AppPage) (opening: Opening) (page: AppPage) (model: Model) =
        let placement =
            match Home.columnOfPage from model.Home with
            | Some column -> Home.placementOf column opening
            | None -> Home.AtEnd
        Cmd.ofMsg (HomeMsg (Home.OpenPage (page, placement)))

    /// Articles wanted for the feed's cache, by their addresses (NIP-23), each with the relays named
    /// with it (an naddr's), as `cacheNotes` wants notes: the newest version of each that Ndk holds
    /// goes there at once, and `fetch` asks the relays for the others, those named and those their
    /// authors write to too. Those the cache has a version of are not wanted again.
    let private cacheArticles fetch (articles: (string * string list) list) (model: Model) =
        let wanted =
            articles
            |> List.distinctBy fst
            |> List.filter (fun (address, _) -> not (model.Home.Feed.EventCache.ContainsKey (Feed.addressKey address)))
        if wanted.IsEmpty then Cmd.none
        else
            // The newest version Ndk holds of each
            let heldByAddress =
                wanted
                |> List.choose (fun (address, _) ->
                    match Event.parseAddress address with
                    | Some (kind, author, identifier) when kind = Kind.Article ->
                        NdkClient.tryLatest kind author identifier model.Ndk |> Option.map (fun event -> address, event)
                    | _ -> None)
            let held = heldByAddress |> List.map snd
            let heldAddresses = heldByAddress |> List.map fst |> Set.ofList
            let missing =
                wanted
                |> List.filter (fst >> heldAddresses.Contains >> not)
                |> List.choose (fun (address, relays) ->
                    Event.parseAddress address |> Option.map (fun (_, author, identifier) -> author, identifier, relays))
            if not missing.IsEmpty then
                let relays =
                    missing
                    |> List.collect (fun (author, _, named) -> named @ writeRelaysOf (Some author) model)
                    |> List.distinct
                fetch model.Ndk (currentAccount model) relays (missing |> List.map (fun (author, identifier, _) -> author, identifier))
            if held.IsEmpty then Cmd.none
            else
                let articles = held |> List.map (fun event -> toFeedEvent (NdkClient.seenOn event.Id model.Ndk) event)
                Cmd.ofMsg (HomeMsg (Home.FeedMsg (Feed.ThreadNotesReceived articles)))

    let rec private handleHomeExternal (model: Model) (extMsg: Home.ExternalMsg) =
        match extMsg with
        | Home.NoOp -> Cmd.none
        | Home.Batch extMsgs -> extMsgs |> List.map (handleHomeExternal model) |> Cmd.batch
        // Settings > Follows holds the account's list: it changes it and App publishes it. A new
        // follow names a relay they write to, where to find them (NIP-02).
        | Home.ChangeFollow (author, true) ->
            Cmd.ofMsg (toFollows (Follows.Follow (author, writeRelaysOf (Some author) model |> List.tryHead)))
        | Home.ChangeFollow (author, false) ->
            Cmd.ofMsg (toFollows (Follows.Unfollow author))
        // Settings > Muted holds the account's mute list, and the Bookmarks page its bookmarks:
        // they change them and App publishes them
        | Home.ChangeMute (item, true) -> Cmd.ofMsg (toMutes (MuteEditor.Mute item))
        | Home.ChangeMute (item, false) -> Cmd.ofMsg (toMutes (MuteEditor.Unmute item))
        | Home.ChangeBookmark (note, bookmarked) -> Cmd.ofMsg (BookmarksMsg (Bookmarks.Change (note, bookmarked)))
        // Settings > Relays holds the account's relay list, as it holds its follow list
        | Home.ChangeAccountRelay (url, true) ->
            Cmd.ofMsg (toAccountRelays (AccountRelays.Add url))
        | Home.ChangeAccountRelay (url, false) ->
            Cmd.ofMsg (toAccountRelays (AccountRelays.Remove url))
        | Home.AuthorRelayHints (author, relays) -> Cmd.ofMsg (AuthorRelayHintsFound (author, relays))
        | Home.WatchAuthor (column, author) -> Cmd.ofMsg (AuthorShown (column, author))
        | Home.WatchRelay relay -> Cmd.ofMsg (RelayShown relay)
        | Home.UnwatchAuthor column -> Cmd.ofMsg (AuthorClosed column)
        // Their feed is shown: Home's column opens where it was asked for when it is closed, once
        // the visit started
        | Home.ViewFeedOf (author, placement) ->
            Cmd.batch [ Cmd.ofMsg (NavigationMsg (Navigation.VisitAccount author)); Cmd.ofMsg (HomeMsg (Home.OpenPage (HomePage, placement))) ]
        | Home.MessageTo author -> Cmd.ofMsg (WriteTo author)
        | Home.RequestProfile author ->
            match storedProfile author model with
            | Some profile ->
                Cmd.ofMsg (StoredProfileLoaded (author, profile))
            | None ->
                Cmd.ofMsg (QueueProfileFetches [author])
        // Articles quoted by their address (an naddr), for the feed's cache, which draws them
        | Home.RequestArticles articles ->
            let addressed = articles |> List.map (fun (author, identifier, relays) -> Event.address Kind.Article author identifier, relays)
            cacheArticles fetchQuotedArticles addressed model
        | Home.RequestEvents eventIds ->
            // Notes Ndk holds are shown directly; only the others are fetched
            let storedNotes =
                if eventIds.IsEmpty then []
                else NdkClient.query [ Filter.all |> Filter.ids eventIds ] model.Ndk |> List.filter isQuotable
            let storedIds = storedNotes |> List.map (fun event -> EventId.toBytes event.Id) |> Set.ofList
            let missing = eventIds |> List.filter (fun eventId -> not (storedIds.Contains (EventId.toBytes eventId)))
            Cmd.batch [
                if not missing.IsEmpty then
                    Cmd.ofMsg (QueueNoteFetches missing)
                for event in storedNotes do
                    Cmd.ofMsg (HomeMsg (Home.FeedMsg (Feed.EventReceived (toFeedEvent [] event))))
            ]
        | Home.PublishNote (content, media, proofOfWork) ->
            let restoreDraft = Cmd.ofMsg (HomeMsg (Home.RestoreDraft (content, None, media, proofOfWork)))
            let bits = proofOfWork |> Option.defaultValue (accountProofOfWork model)
            publish model "Note" (NewNote (content, media)) bits [] restoreDraft
        | Home.PublishReply (parent, content, media, proofOfWork) ->
            let restoreDraft = Cmd.ofMsg (HomeMsg (Home.RestoreDraft (content, Some parent, media, proofOfWork)))
            let bits = proofOfWork |> Option.defaultValue (accountProofOfWork model)
            match NdkClient.tryEvent parent.Id model.Ndk with
            | Some parentEvent ->
                // The reply also goes where the parent was seen, so it is found next to it. To
                // anything but a text note it is a comment (NIP-22).
                let relayHint = parent.Relays |> List.tryHead |> Option.defaultValue ""
                let what = if parentEvent.Kind = Kind.Text then "Reply" else "Comment"
                publish model what (Reply (parentEvent, relayHint, content, media)) bits parent.Relays restoreDraft
            | None ->
                let what = (Feed.replyName parent).ToLowerInvariant()
                Cmd.batch [ restoreDraft; Cmd.ofMsg (SetStatusMessage $"Cannot {what}: the note is not available anymore") ]
        | Home.UploadMedia (id, media) ->
            uploadToMediaServers model media (fun result -> HomeMsg (Home.MediaUploaded (id, result)))
        | Home.React (note, content, emojiPicture, replacing) ->
            match NdkClient.tryEvent note.Id model.Ndk with
            | Some noteEvent ->
                let bits = accountProofOfWork model
                let relayHint = note.Relays |> List.tryHead |> Option.defaultValue ""
                Cmd.batch [
                    if not replacing.IsEmpty then deleteReactions model replacing
                    // Also where the note was seen, as a reply; Ndk adds its author's read relays
                    publish model "Reaction" (NostrService.Reaction (noteEvent, relayHint, content, emojiPicture)) bits note.Relays Cmd.none
                ]
            | None ->
                Cmd.ofMsg (SetStatusMessage "Cannot react: the note is not available anymore")
        | Home.Unreact reactions ->
            deleteReactions model reactions
        | Home.Repost note ->
            match NdkClient.tryEvent note.Id model.Ndk with
            | Some noteEvent ->
                let relayHint = note.Relays |> List.tryHead |> Option.defaultValue ""
                publish model "Repost" (NostrService.Repost (noteEvent, relayHint)) (accountProofOfWork model) [] Cmd.none
            | None ->
                Cmd.ofMsg (SetStatusMessage "Cannot repost: the note is not available anymore")
        | Home.StopMining id ->
            // Its PublicationMined takes it away
            model.Mining
            |> List.tryFind (fun work -> work.Id = id)
            |> Option.iter (fun work -> work.Cancellation.Cancel())
            Cmd.none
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
        | Home.WatchThread (column, note) -> Cmd.ofMsg (ThreadShown (column, note))
        | Home.UnwatchThread column -> Cmd.ofMsg (ThreadClosed column)
        | Home.WatchEventInfo note -> Cmd.ofMsg (EventInfoShown note)
        // Ndk holds every event a relay sent that the spam filter let through. It opens where it
        // was asked for.
        | Home.InspectEvent (placement, eventId) ->
            match NdkClient.tryEvent eventId model.Ndk with
            | Some event ->
                let shown = NostrService.toFeedEvent (NdkClient.seenOn eventId model.Ndk) event
                Cmd.ofMsg (HomeMsg (Home.feedMsgAt placement (Feed.ViewEventInfo shown)))
            | None -> Cmd.none
        | Home.ShowList (placement, eventId) ->
            match NdkClient.tryEvent eventId model.Ndk with
            | Some event ->
                let shown = NostrService.toFeedEvent (NdkClient.seenOn eventId model.Ndk) event
                Cmd.ofMsg (HomeMsg (Home.feedMsgAt placement (Feed.ViewList shown)))
            | None -> Cmd.none
        | Home.UnwatchEventInfo -> Cmd.ofMsg EventInfoClosed
        | Home.LoadNotes (column, source, until) -> Cmd.ofMsg (NotesWanted (column, source, until))
        | Home.UnwatchNotes column -> Cmd.ofMsg (NotesClosed column)
        | Home.LoadPicture url ->
            UICmd.ofAsyncPerform (loadViewerPicture model.Settings.Pictures) url (fun picture ->
                HomeMsg (Home.ImageMsg (ImageViewer.PictureLoaded (url, picture))))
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
    /// An event Ndk holds, shown in a column of Home's where `opening` says from `from`'s (see `openFrom`): `show` gives the feed
    /// message that opens it, as Event Info or as a list. Nothing happens for an event Ndk does
    /// not hold.
    let private showInHome (from: AppPage) (opening: Opening) (model: Model) (show: FeedEvent -> Feed.Msg) (eventId: EventId) =
        match NdkClient.tryEvent eventId model.Ndk with
        | Some event -> openFrom from (Feed.placed opening (show (toFeedEvent (NdkClient.seenOn eventId model.Ndk) event)))
        | None -> Cmd.none

    /// An event Ndk holds, shown in Event Info, a column of Home's
    let private inspectInHome (from: AppPage) (opening: Opening) (model: Model) (eventId: EventId) = showInHome from opening model Feed.ViewEventInfo eventId

    /// What Search found, opened in Home: a note as its thread, over what Home showed
    let private openFoundNote (model: Model) (what: string) (note: FeedEvent) =
        Cmd.batch [
            Cmd.ofMsg (HomeMsg (Home.FeedMsg (Feed.ThreadNotesReceived [ note ])))
            // Right of Search, which stays to search again
            openFrom SearchPage (Feed.OpenRight (Feed.ViewThread note))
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
            // Right of Search, which stays to search again
            openFrom SearchPage (Feed.OpenRight (Feed.ViewAuthor author))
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
        | Search.Address (kind, author, identifier, _) -> Event.hasAddress kind author identifier event
        | Search.Profile _ | Search.Nip05 _ | Search.Words _ -> false

    /// The newest notes of a list that Ndk holds, posted until a time if there is one. Ndk does
    /// not pass on again what it already received, for the feed or a thread, so the list reads
    /// it from here. Of the kinds the list shows (`noteListKinds`): an author's reposts too.
    let private storedNotesOf (source: NoteSource) (until: DateTime option) (model: Model) =
        let followed =
            Navigation.currentAccount model.Navigation |> Option.map _.Following |> Option.defaultValue []
        // What relays cannot tell, of what the filter finds
        let belongs (event: Event) =
            match source with
            | ByAuthor _ | ArticlesBy _ -> true
            // Their articles, and their reposts of articles
            | FollowedArticles -> event.Kind = Kind.Article || Repost.sharedKind event = Some Kind.Article
            // In any case
            | WithHashtag hashtag -> hasHashtag hashtag event
            // Ndk records every relay that sent an event, even when it passed the event on once only
            | OnRelay relay ->
                let relay = RelayInformation.normalizeUrl relay
                NdkClient.seenOn event.Id model.Ndk |> List.exists (fun seen -> RelayInformation.normalizeUrl seen = relay)
        let filter =
            Filter.all
            |> Filter.kinds (noteListKinds source)
            |> fun filter ->
                match source with
                | ByAuthor author | ArticlesBy author -> Filter.authors [ author ] filter
                | FollowedArticles -> Filter.authors followed filter
                | WithHashtag _ | OnRelay _ -> filter
            |> fun filter -> match until with Some until -> Filter.until until filter | None -> filter
        // Without authors, the filter would ask for everyone's
        (match source with FollowedArticles when followed.IsEmpty -> [] | _ -> NdkClient.query [ filter ] model.Ndk)
        |> List.filter belongs
        // What a list of an author asks for by author is not spam, and a relay's feed shows the
        // relay as it is; a hashtag's notes may have been stored before the spam filter, or
        // before its web of trust
        |> fun notes ->
            match source with
            | ByAuthor _ | ArticlesBy _ | OnRelay _ | FollowedArticles -> notes
            | WithHashtag _ -> NdkClient.accepted notes model.Ndk
        |> List.truncate NoteList.pageSize
        |> List.map (fun event -> toFeedEvent (NdkClient.seenOn event.Id model.Ndk) event)

    /// A list's message, for what shows it: a column of Home's, or the Articles page (None)
    let private toNoteList (column: int option) (msg: NoteList.Msg) =
        match column with
        | Some column -> HomeMsg (Home.NotesMsg (column, msg))
        | None -> ArticlesMsg msg

    /// Notes for a list of notes, in a column of Home's or the Articles page (None). The feed
    /// caches them, as it does a thread's, so its cards can show them.
    let private notesFound (column: int option) (source: NoteSource) (notes: FeedEvent list) =
        if notes.IsEmpty then Cmd.none
        else
            // The feed caches what their reposts hold (`Feed.withHeldNote`)
            Cmd.batch [
                Cmd.ofMsg (HomeMsg (Home.FeedMsg (Feed.ThreadNotesReceived notes)))
                Cmd.ofMsg (toNoteList column (NoteList.NotesFound (source, notes)))
            ]

    /// What a list of notes asked the relays for with this subscription: a column's, or the
    /// Articles page's
    let private notesLoadOf (subscription: SubscriptionId) (model: Model) =
        Option.toList model.ArticlesLoad @ List.ofSeq model.NotesLoads.Values
        |> List.tryFind (fun load -> load.Subscription = subscription)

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
            | Some event -> withHints (EventId.toHex eventId) relays model, openFoundNote model "the note" (toFeedEvent (NdkClient.seenOn event.Id model.Ndk) event)
            | None -> lookUp target (noteFilter eventId) relays author model
        | Search.Find (Search.Address (kind, author, identifier, relays) as target) ->
            // The newest version Ndk holds
            match NdkClient.tryLatest kind author identifier model.Ndk with
            | Some event -> withHints (EventId.toHex event.Id) relays model, openFoundNote model "the event" (toFeedEvent (NdkClient.seenOn event.Id model.Ndk) event)
            | None -> lookUp target (addressFilter kind author identifier) relays (Some author) model
        | Search.Find (Search.Words text) ->
            // On the account's search relays (its kind 10007, or the one Ndk stored while the
            // relays answer), else on the configuration's. A search still running is replaced.
            model.WordsSearch |> Option.iter (fun search -> NdkClient.unsubscribe search model.Ndk)
            let relays =
                match RelayTagList.relays model.Settings.SearchRelays with
                | [] -> model.Config.SearchRelays
                | listed -> listed
            let subscription = subscribeSearch model.Ndk (currentAccount model) relays text
            // Before any result arrives
            let search, _ = Search.update (Search.WordsSearched (text, relays)) model.Search
            { model with WordsSearch = Some subscription; Search = search },
            // Relays that never answer would leave Search searching
            UICmd.ofAsyncPerform (fun () -> Async.Sleep 15000) () (fun () -> WordsSearchEnded subscription)
        | Search.OpenAuthor (author, opening) ->
            model, openFrom SearchPage (Feed.placed opening (Feed.ViewAuthor author))
        | Search.OpenRelaySettings opening ->
            model,
            Cmd.batch [
                Cmd.ofMsg (SettingsMsg (Settings.SwitchTab Settings.RelaysTab))
                showPage SearchPage opening SettingsPage model ]

    /// Writes the settings file, and says when it could not
    let private saveSettings (file: string) (saved: SettingsStore.Saved) =
        match SettingsStore.save file saved with
        | Ok () -> Cmd.none
        | Error error ->
            let status = $"The settings could not be saved: {error}"
            eprintfn "%s" status
            Cmd.ofMsg (SetStatusMessage status)

    /// Publishes a change of one of the account's lists that hold items privately (NIP-51): its
    /// mute list or its bookmarks, with its private items encrypted for it alone. To the shared
    /// relays and the account's write relays (publishEvent's outbox), where its other clients look
    /// for it. `shown` tells its page what became of it.
    let private publishPrivateList (model: Model) (kind: Kind) (what: string) (shown: string -> Msg) (change: PrivateList.Change) =
        match Navigation.currentAccount model.Navigation with
        | Some { SecretKey = Some secret } ->
            let enabledRelays = model.Settings.Relays.Relays |> List.filter _.Enabled |> List.map _.Url
            let notSent = Cmd.ofMsg (shown "Not published: there is no relay to send it to.")
            let bits = accountProofOfWork model
            let content = PrivateItems.encrypt secret change.Private
            Cmd.batch [
                if bits > 0 then
                    Cmd.ofMsg (shown $"Computing its proof of work ({bits} bits) before publishing it…")
                publish model what (ReplaceableList (kind, change.Public, content, change.PublishedAt)) bits enabledRelays notSent
            ]
        | _ ->
            Cmd.ofMsg (shown "Not published: the account has no secret key here.")

    /// The newest event of a kind of the account's that Ndk holds (one of its lists), shown in
    /// Event Info: published from here or by a relay
    let private inspectAccountList (from: AppPage) (opening: Opening) (model: Model) (kind: Kind) =
        match currentAccount model with
        | Some account ->
            NdkClient.tryLatest kind account "" model.Ndk
            |> Option.map (fun event -> inspectInHome from opening model event.Id)
            |> Option.defaultValue Cmd.none
        | None -> Cmd.none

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
        | Settings.OpenRelay (url, opening) ->
            // Its page is a column of Home's: in place of Settings, or right of it
            openFrom SettingsPage (Feed.placed opening (Feed.ViewRelay url))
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
        | Settings.PicturesChanged pictures ->
            NdkClient.setProfilePictureDownloads (pictures.ProfilePictures = DisplayAndCache) model.Ndk
            let saved = saveSettings model.SettingsFile { Pictures = pictures; ProofOfWork = model.ProofOfWork; WithoutClientTag = model.WithoutClientTag }
            // The feed's copy draws the notes
            Cmd.batch [ saved; Cmd.ofMsg (HomeMsg (Home.FeedMsg (Feed.PicturesChanged pictures))) ]
        // The SettingsMsg branch of update keeps it, as it changes the model
        | Settings.ProofOfWorkChanged _ | Settings.NamesClientChanged _ | Settings.ApplicationsChanged _ | Settings.SaveSpamRules _ | Settings.ReloadSpamRules -> Cmd.none
        | Settings.MediaServersChanged (tags, content, publishedAt) ->
            match Navigation.currentAccount model.Navigation with
            | Some { SecretKey = Some _ } ->
                // Ndk keeps what it publishes, and sends it to the relays that are not connected
                // yet once they are: the list is not lost when it is changed offline
                let enabledRelays = model.Settings.Relays.Relays |> List.filter _.Enabled |> List.map _.Url
                let notSent = Cmd.ofMsg (toMediaServers (MediaServers.DeliveryChanged "Not published: there is no relay to send it to."))
                let bits = accountProofOfWork model
                Cmd.batch [
                    if bits > 0 then
                        Cmd.ofMsg (toMediaServers (MediaServers.DeliveryChanged $"Computing its proof of work ({bits} bits) before publishing it…"))
                    publish model mediaServersWhat (ReplaceableList (Kind.BlossomServerList, tags, content, publishedAt)) bits enabledRelays notSent
                ]
            | _ ->
                Cmd.ofMsg (toMediaServers (MediaServers.DeliveryChanged "Not published: the account has no secret key here."))
        | Settings.FollowListChanged (tags, content, publishedAt) ->
            match Navigation.currentAccount model.Navigation with
            | Some { PublicKey = account; SecretKey = Some _ } ->
                // To the enabled relays too, connected or not, as the list of media servers
                let enabledRelays = model.Settings.Relays.Relays |> List.filter _.Enabled |> List.map _.Url
                let notSent = Cmd.ofMsg (toFollows (Follows.DeliveryChanged "Not published: there is no relay to send it to."))
                let bits = accountProofOfWork model
                Cmd.batch [
                    // The feed and the author pages go by the new list at once: Ndk does not pass
                    // on what is published from here
                    Cmd.ofMsg (NostrContactsReceived (account, FollowList.follows tags |> List.map _.Author))
                    if bits > 0 then
                        Cmd.ofMsg (toFollows (Follows.DeliveryChanged $"Computing its proof of work ({bits} bits) before publishing it…"))
                    publish model followListWhat (ReplaceableList (Kind.Contacts, tags, content, publishedAt)) bits enabledRelays notSent
                ]
            | _ ->
                Cmd.ofMsg (toFollows (Follows.DeliveryChanged "Not published: the account has no secret key here."))
        | Settings.BroadcastFollowList ->
            match currentAccount model with
            | Some account ->
                // The list as published, signed already: no key is needed to send it again
                let latest =
                    NdkClient.tryLatest Kind.Contacts account "" model.Ndk
                match latest, model.Settings.Follows.List.PublishedAt with
                | Some event, Some shown when event.CreatedAt >= shown ->
                    let enabledRelays = model.Settings.Relays.Relays |> List.filter _.Enabled |> List.map _.Url
                    let accountRelays =
                        NdkClient.tryUser account model.Ndk
                        |> Option.map (fun user -> user.Relays |> List.map (fun (uri, _) -> uri.OriginalString))
                        |> Option.defaultValue []
                    let notSent = Cmd.ofMsg (toFollows (Follows.DeliveryChanged "Not sent: there is no relay to send it to."))
                    publishEvent model followListWhat event (enabledRelays @ accountRelays) notSent
                | _ ->
                    Cmd.ofMsg (toFollows (Follows.DeliveryChanged "Not sent: the list shown is still being published. Broadcast it once it is."))
            | None -> Cmd.none
        | Settings.ProfileChanged (content, tags, publishedAt) ->
            match Navigation.currentAccount model.Navigation with
            | Some { PublicKey = account; SecretKey = Some _ } ->
                // To the enabled relays too, connected or not, as the lists
                let enabledRelays = model.Settings.Relays.Relays |> List.filter _.Enabled |> List.map _.Url
                let notSent = Cmd.ofMsg (toProfileEditor (ProfileEditor.DeliveryChanged "Not published: there is no relay to send it to."))
                let bits = accountProofOfWork model
                Cmd.batch [
                    // The app draws the new profile at once: Ndk does not pass on what is published
                    // from here. As a stored one: Ndk downloads the pictures of the profiles relays
                    // send, not of this one, so the app has its picture downloaded.
                    match Thoth.Json.Net.Decode.fromString Profile.Decode.profile content with
                    | Ok profile -> Cmd.ofMsg (StoredProfileLoaded (account, profile))
                    | Error _ -> ()
                    if bits > 0 then
                        Cmd.ofMsg (toProfileEditor (ProfileEditor.DeliveryChanged $"Computing its proof of work ({bits} bits) before publishing it…"))
                    publish model profileWhat (ReplaceableList (Kind.Metadata, tags, content, publishedAt)) bits enabledRelays notSent
                ]
            | _ ->
                Cmd.ofMsg (toProfileEditor (ProfileEditor.DeliveryChanged "Not published: the account has no secret key here."))
        | Settings.BroadcastProfile ->
            match currentAccount model with
            | Some account ->
                // The profile as published, signed already: no key is needed to send it again
                let latest =
                    NdkClient.tryLatest Kind.Metadata account "" model.Ndk
                match latest, model.Settings.ProfileEditor.Profile.PublishedAt with
                | Some event, Some shown when event.CreatedAt >= shown ->
                    let enabledRelays = model.Settings.Relays.Relays |> List.filter _.Enabled |> List.map _.Url
                    let accountRelays =
                        NdkClient.tryUser account model.Ndk
                        |> Option.map (fun user -> user.Relays |> List.map (fun (uri, _) -> uri.OriginalString))
                        |> Option.defaultValue []
                    let notSent = Cmd.ofMsg (toProfileEditor (ProfileEditor.DeliveryChanged "Not sent: there is no relay to send it to."))
                    publishEvent model profileWhat event (enabledRelays @ accountRelays) notSent
                | _ ->
                    Cmd.ofMsg (toProfileEditor (ProfileEditor.DeliveryChanged "Not sent: the profile shown is still being published. Broadcast it once it is."))
            | None -> Cmd.none
        | Settings.UploadProfilePicture (field, id, media) ->
            uploadToMediaServers model media (fun result ->
                toProfileEditor (ProfileEditor.PictureUploaded (field, id, result |> Result.map _.Url)))
        | Settings.OpenAuthor (author, opening) ->
            openFrom SettingsPage (Feed.placed opening (Feed.ViewAuthor author))
        | Settings.Open feedMsg ->
            openFrom SettingsPage feedMsg
        | Settings.ShowList (eventId, opening) ->
            showInHome SettingsPage opening model Feed.ViewList eventId
        | Settings.Inspect (eventId, opening) ->
            inspectInHome SettingsPage opening model eventId
        | Settings.InspectList (kind, opening) ->
            inspectAccountList SettingsPage opening model kind
        | Settings.RelayListChanged (tags, content, publishedAt) ->
            match Navigation.currentAccount model.Navigation with
            | Some { PublicKey = account; SecretKey = Some _ } ->
                // To the shared relays, and to the relays of the list before and after the change:
                // a relay taken out learns of it too. Ndk connects the new ones and closes the others
                // once the list is published, as for a list a relay sends.
                let enabledRelays = model.Settings.Relays.Relays |> List.filter _.Enabled |> List.map _.Url
                let listed (tags: Tag list) = RelayList.relays tags |> List.map _.Url
                let relays = enabledRelays @ listed model.Settings.AccountRelays.List.Tags @ listed tags
                let notSent = Cmd.ofMsg (toAccountRelays (AccountRelays.DeliveryChanged "Not published: there is no relay to send it to."))
                let bits = accountProofOfWork model
                Cmd.batch [
                    // The pages that show the account's relays go by the new list at once
                    Cmd.ofMsg (NostrRelayListReceived (account, listed tags))
                    if bits > 0 then
                        Cmd.ofMsg (toAccountRelays (AccountRelays.DeliveryChanged $"Computing its proof of work ({bits} bits) before publishing it…"))
                    publish model relayListWhat (ReplaceableList (Kind.RelayList, tags, content, publishedAt)) bits relays notSent
                ]
            | _ ->
                Cmd.ofMsg (toAccountRelays (AccountRelays.DeliveryChanged "Not published: the account has no secret key here."))
        | Settings.MessageRelaysChanged (tags, content, publishedAt) ->
            match Navigation.currentAccount model.Navigation with
            | Some { PublicKey = account; SecretKey = Some _ } ->
                // To the shared relays and the account's write relays (publishEvent's outbox),
                // where others look for it, and to the relays of the list before and after
                let enabledRelays = model.Settings.Relays.Relays |> List.filter _.Enabled |> List.map _.Url
                let relays = enabledRelays @ RelayTagList.relays model.Settings.MessageRelays @ PrivateMessage.Relays.relays tags
                let notSent = Cmd.ofMsg (toMessageRelays (RelayTagList.DeliveryChanged "Not published: there is no relay to send it to."))
                let bits = accountProofOfWork model
                Cmd.batch [
                    // The account's gift wraps are asked of the new relays at once
                    Cmd.ofMsg (MessageRelaysListed (account, PrivateMessage.Relays.relays tags))
                    if bits > 0 then
                        Cmd.ofMsg (toMessageRelays (RelayTagList.DeliveryChanged $"Computing its proof of work ({bits} bits) before publishing it…"))
                    publish model messageRelaysWhat (ReplaceableList (Kind.DirectMessageRelays, tags, content, publishedAt)) bits relays notSent
                ]
            | _ ->
                Cmd.ofMsg (toMessageRelays (RelayTagList.DeliveryChanged "Not published: the account has no secret key here."))
        | Settings.MuteListChanged change ->
            publishPrivateList model Kind.MuteList muteListWhat (MuteEditor.DeliveryChanged >> toMutes) change
        | Settings.SearchRelaysChanged (tags, content, publishedAt) ->
            match Navigation.currentAccount model.Navigation with
            | Some { SecretKey = Some _ } ->
                // To the shared relays and the account's write relays (publishEvent's outbox),
                // where its other clients look for it
                let enabledRelays = model.Settings.Relays.Relays |> List.filter _.Enabled |> List.map _.Url
                let notSent = Cmd.ofMsg (toSearchRelays (RelayTagList.DeliveryChanged "Not published: there is no relay to send it to."))
                let bits = accountProofOfWork model
                Cmd.batch [
                    if bits > 0 then
                        Cmd.ofMsg (toSearchRelays (RelayTagList.DeliveryChanged $"Computing its proof of work ({bits} bits) before publishing it…"))
                    publish model searchRelaysWhat (ReplaceableList (Kind.SearchRelays, tags, content, publishedAt)) bits enabledRelays notSent
                ]
            | _ ->
                Cmd.ofMsg (toSearchRelays (RelayTagList.DeliveryChanged "Not published: the account has no secret key here."))
        | Settings.BroadcastRelayList ->
            match currentAccount model with
            | Some account ->
                // The list as published, signed already: no key is needed to send it again
                let latest =
                    NdkClient.tryLatest Kind.RelayList account "" model.Ndk
                match latest, model.Settings.AccountRelays.List.PublishedAt with
                | Some event, Some shown when event.CreatedAt >= shown ->
                    let enabledRelays = model.Settings.Relays.Relays |> List.filter _.Enabled |> List.map _.Url
                    let listed = RelayList.relays event.Tags |> List.map _.Url
                    let notSent = Cmd.ofMsg (toAccountRelays (AccountRelays.DeliveryChanged "Not sent: there is no relay to send it to."))
                    publishEvent model relayListWhat event (enabledRelays @ listed) notSent
                | _ ->
                    Cmd.ofMsg (toAccountRelays (AccountRelays.DeliveryChanged "Not sent: the list shown is still being published. Broadcast it once it is."))
            | None -> Cmd.none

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

        // Profile pictures are read from disk only when they are cached there (Settings > Content):
        // otherwise they load from their URLs as they are drawn
        let caches = model.Settings.Pictures.ProfilePictures = DisplayAndCache

        let domainProfile = Domain.Profile.fromNostrProfile author profile
        // A new picture drops the bytes of the old one (CachedProfile.updateProfile)
        let withProfile = DomainStore.setProfile domainProfile model.Store

        // The picture shown already, if the profile's picture is still that one, or else the one
        // Ndk saved, if it is the profile's. The file of a profile from a relay is not read here:
        // Ndk may be downloading its new picture right now, so it is awaited below.
        let knownImage =
            if not caches then None
            else
                DomainStore.getCachedProfile author withProfile
                |> Option.bind _.PictureData
                |> Option.orElseWith (fun () ->
                    match source with
                    | FromStore -> NdkClient.tryLoadImage author profile.Picture model.Ndk
                    | FromRelay -> None)

        let newStore =
            match knownImage with
            | Some bytes -> DomainStore.setProfilePictureData author bytes withProfile
            | None -> withProfile

        let userProfile = toUserProfile domainProfile knownImage

        // The switcher names accounts after their profiles
        let newNavigation =
            model.Navigation
            |> Navigation.updateAccount author (Account.withProfile (Domain.Profile.displayName domainProfile) domainProfile.Picture)

        // Home passes it on to the feed's profile cache
        let newHome, _ = Home.update (Home.ProfileUpdated (authorBytes, userProfile)) model.Home

        // Load the picture when it is not known yet
        match knownImage, profile.Picture, dispatchRef with
        | None, pictureUrl, Some dispatch
            when caches
                 && not (String.IsNullOrEmpty pictureUrl)
                 && not (failedImageUrls.Contains pictureUrl)
                 && not (pendingImageFetches.Contains pictureUrl) ->
            pendingImageFetches <- pendingImageFetches.Add pictureUrl
            let loadImage =
                match source with
                // Ndk downloads the picture of every profile event it receives, unless it has it
                | FromRelay -> NdkClient.awaitImage author pictureUrl model.Ndk
                // Ndk never downloads the pictures of stored profiles
                | FromStore -> NdkClient.fetchImage pictureUrl author model.Ndk
            async {
                let! imageData = loadImage
                pendingImageFetches <- pendingImageFetches.Remove pictureUrl
                match imageData with
                | Some bytes ->
                    dispatch (ProfileImageFetched (author, pictureUrl, bytes))
                | None ->
                    printfn "[TRACE] Image fetch FAILED for %s" (authorHex.[..7])
                    failedImageUrls <- failedImageUrls.Add pictureUrl
            } |> Async.Start
        | _ -> ()

        { model with Store = newStore; Home = newHome; Navigation = newNavigation }, Cmd.none

    /// What the Messages page asks of the account shown
    let rec private handleMessagesExternal (model: Model) (extMsg: Messages.ExternalMsg) : Model * Cmd<Msg> =
        match extMsg with
        | Messages.SendMessage (members, content) ->
            let model, sent, cmd = sendMessage members content model
            let model, sentCmd = handleMessagesExternals sent model
            model, Cmd.batch [ cmd; sentCmd ]
        | Messages.ReadChanged read ->
            match model.Messages.Account with
            | Some account -> saveMessagesRead account read model
            | None -> model, Cmd.none
        | Messages.RelaysWanted authors ->
            let known = knownMessageRelays authors model
            let model, _, searchCmd = searchMessageRelays authors model
            model,
            Cmd.batch [
                if not known.IsEmpty then Cmd.ofMsg (toMessages (Messages.RelaysFound known))
                searchCmd
            ]
        | Messages.ProfilesWanted authors ->
            model, Cmd.ofMsg (HomeMsg (Home.FeedMsg (Feed.ProfilesWanted authors)))
        | Messages.ResolveAddresses addresses ->
            model,
            Cmd.batch [
                for address in addresses ->
                    UICmd.ofAsyncPerform lookupNip05 address (fun found -> toMessages (Messages.AddressResolved (address, found)))
            ]
        | Messages.OpenAuthor (author, opening) -> model, openFrom MessagesPage (Feed.placed opening (Feed.ViewAuthor author))
        | Messages.OpenRelaySettings opening ->
            model,
            Cmd.batch [
                Cmd.ofMsg (SettingsMsg (Settings.SwitchTab Settings.RelaysTab))
                showPage MessagesPage opening SettingsPage model ]

    and private handleMessagesExternals (extMsgs: Messages.ExternalMsg list) (model: Model) =
        extMsgs
        |> List.fold (fun (model, cmds) extMsg ->
            let model, cmd = handleMessagesExternal model extMsg
            model, cmd :: cmds) (model, [])
        |> fun (model, cmds) -> model, Cmd.batch (List.rev cmds)

    let private updateMessages (msg: Messages.Msg) (model: Model) =
        let updated, extMsgs = Messages.update msg model.Messages
        handleMessagesExternals extMsgs { model with Messages = updated }

    /// Notes wanted for the feed's cache, which draws them, and not for the feed: those Ndk holds
    /// go there at once, and `fetch` asks the relays for the others. Those the cache has are not
    /// wanted again.
    let private cacheNotes (fetch: NdkClient.NdkClient -> AuthorId option -> EventId list -> unit) (eventIds: EventId list) (model: Model) =
        let wanted =
            eventIds
            |> List.distinctBy EventId.toHex
            |> List.filter (fun eventId -> not (model.Home.Feed.EventCache.ContainsKey (EventId.toBytes eventId)))
        if wanted.IsEmpty then Cmd.none
        else
            let held = NdkClient.query [ Filter.all |> Filter.ids wanted ] model.Ndk |> List.filter isQuotable
            let heldKeys = held |> List.map (fun event -> EventId.toBytes event.Id) |> Set.ofList
            wanted
            |> List.filter (fun eventId -> not (heldKeys.Contains (EventId.toBytes eventId)))
            |> fetch model.Ndk (currentAccount model)
            if held.IsEmpty then Cmd.none
            else
                let notes = held |> List.map (fun event -> toFeedEvent (NdkClient.seenOn event.Id model.Ndk) event)
                Cmd.ofMsg (HomeMsg (Home.FeedMsg (Feed.ThreadNotesReceived notes)))

    /// What the Bookmarks page asks for
    let private handleBookmarksExternal (model: Model) (extMsg: Bookmarks.ExternalMsg) =
        match extMsg with
        | Bookmarks.NoOp -> Cmd.none
        | Bookmarks.ListChanged change ->
            publishPrivateList model Kind.Bookmarks bookmarksWhat (Bookmarks.DeliveryChanged >> BookmarksMsg) change
        | Bookmarks.NotesWanted items ->
            let notes = items |> List.choose (function BookmarkList.Item.Note id -> EventId.parse id |> Result.toOption | BookmarkList.Item.Article _ -> None)
            let articles = items |> List.choose (function BookmarkList.Item.Article address -> Some address | BookmarkList.Item.Note _ -> None)
            Cmd.batch [ cacheNotes fetchBookmarkedNotes notes model; cacheArticles fetchBookmarkedArticles (articles |> List.map (fun address -> address, [])) model ]
        | Bookmarks.InspectList opening -> inspectAccountList BookmarksPage opening model Kind.Bookmarks

    let private updateModel (msg: Msg) (model: Model) : Model * Cmd<Msg> =
        match msg with
        | NavigationMsg subMsg ->
            let newNav, extMsg = Navigation.update subMsg model.Navigation
            handleNavigationExternal extMsg { model with Navigation = newNav }

        | HomeMsg subMsg ->
            let newHome, extMsg = Home.update subMsg model.Home
            let cmd = handleHomeExternal model extMsg
            { model with Home = newHome }, cmd

        | MessagesMsg subMsg -> updateMessages subMsg model

        // Opened off the UI thread: each takes two key exchanges, and relays send hundreds at once
        | GiftWrapReceived (account, giftWrap) ->
            if currentAccount model |> Option.exists (AuthorId.equals account) then
                match secretOf account model with
                | Some secret ->
                    let opened () = async {
                        do! Async.SwitchToThreadPool ()
                        return openGiftWraps secret [ giftWrap ]
                    }
                    model, UICmd.ofAsyncPerform opened () (fun (messages, unopened) -> ChatMessagesOpened (account, messages, unopened, false))
                | None -> model, Cmd.ofMsg (ChatMessagesOpened (account, [], 1, false))
            else
                model, Cmd.none

        | ChatMessagesOpened (account, messages, unopened, stored) ->
            if currentAccount model |> Option.exists (AuthorId.equals account) then
                let model, receivedCmd = updateMessages (Messages.Received messages) model
                let model, unopenedCmd = if unopened > 0 then updateMessages (Messages.NotOpened unopened) model else model, Cmd.none
                let model, loadedCmd = if stored then updateMessages Messages.Loaded model else model, Cmd.none
                let authors = messages |> List.collect _.Members |> List.distinctBy AuthorId.toHex
                model,
                Cmd.batch [
                    receivedCmd; unopenedCmd; loadedCmd
                    // Their names and pictures, and where to answer them
                    if not authors.IsEmpty then
                        Cmd.ofMsg (HomeMsg (Home.FeedMsg (Feed.ProfilesWanted authors)))
                    // What their contents show, drawn as notes': who they mention, the notes
                    // they quote, the cards of their links
                    yield! Feed.wantedBy (messages |> List.map _.Content) |> List.map (Home.FeedMsg >> HomeMsg >> Cmd.ofMsg)
                    match knownMessageRelays authors model with
                    | [] -> ()
                    | known -> Cmd.ofMsg (toMessages (Messages.RelaysFound known))
                ]
            else
                model, Cmd.none

        | MessageRelaysReceived event ->
            let author = event.PubKey
            // Relays send older versions too: the newest Ndk holds, unless this one is newer
            let relays =
                match NdkClient.tryLatest Kind.DirectMessageRelays author "" model.Ndk with
                | Some newest when Event.replaces newest event -> PrivateMessage.Relays.relays newest.Tags
                | _ -> PrivateMessage.Relays.relays event.Tags
            let isAccount = currentAccount model |> Option.exists (AuthorId.equals author)
            let model = if isAccount then followMessageRelays author relays model else model
            model,
            Cmd.batch [
                if isAccount then
                    Cmd.ofMsg (toMessageRelays (RelayTagList.ListReceived event))
                Cmd.ofMsg (toMessages (Messages.RelaysFound [ author, relays ]))
            ]

        | MessageRelaysListed (account, relays) ->
            followMessageRelays account relays model,
            Cmd.ofMsg (toMessages (Messages.RelaysFound [ account, relays ]))

        | MessageRelaysSearched subscription ->
            match model.MessageRelaysSearches |> Map.tryFind subscription with
            | Some authors ->
                // Closed at all-EOSE already, unless it took too long
                NdkClient.unsubscribe subscription model.Ndk
                let pending = model.PendingMessages |> Map.tryFind subscription |> Option.defaultValue []
                let model =
                    { model with
                        MessageRelaysSearches = Map.remove subscription model.MessageRelaysSearches
                        PendingMessages = Map.remove subscription model.PendingMessages }
                // Those of whom no list came have none
                let found = authors |> List.map (fun author -> author, messageRelaysFor author model |> Option.defaultValue [])
                let model, cmds =
                    pending
                    |> List.fold (fun (model, cmds) message ->
                        let model, cmd = deliverMessage message true model
                        model, cmd :: cmds) (model, [])
                model, Cmd.batch (Cmd.ofMsg (toMessages (Messages.RelaysFound found)) :: cmds)
            | None -> model, Cmd.none

        // A picture, a mention, a hashtag, a quoted note... in a column of Home's, or over them
        | FromMessages feedMsg -> model, openFrom MessagesPage feedMsg

        | WriteTo author ->
            let model, cmd = updateMessages (Messages.OpenWith [ author ]) model
            model,
            Cmd.batch [
                cmd
                Cmd.ofMsg (HomeMsg (Home.FeedMsg (Feed.ProfilesWanted [ author ]))) ]

        | NotificationsMsg subMsg ->
            updateNotifications (currentAccount model) subMsg model

        | NotificationReceived (account, notification) ->
            // A notification of an account left a moment ago is dropped: Ndk stored its event,
            // so the account finds it there when shown again
            if currentAccount model |> Option.exists (AuthorId.equals account) then
                receiveNotifications [ notification ] model
            else
                model, Cmd.none

        | StoredNotificationsFound (account, notifications) ->
            if currentAccount model |> Option.exists (AuthorId.equals account) then
                receiveNotifications notifications model
            else
                model, Cmd.none

        | QueueNotifiedNotes eventIds ->
            // Notifications come one at a time from the relays: the notes asked for close in
            // time share a subscription, as QueueNoteFetches does
            let fetchSoon =
                if model.NotifiedNotesToFetch.IsEmpty then
                    UICmd.ofAsyncPerform (fun () -> Async.Sleep 300) () (fun () -> FetchQueuedNotifiedNotes)
                else
                    Cmd.none
            { model with NotifiedNotesToFetch = model.NotifiedNotesToFetch @ eventIds }, fetchSoon

        | FetchQueuedNotifiedNotes ->
            { model with NotifiedNotesToFetch = [] }, cacheNotes fetchNotifiedNotes model.NotifiedNotesToFetch model

        | FromNotifications feedMsg ->
            // What a card opens goes right of the column: a thread, an author's page..., or a picture
            model, openFrom NotificationsPage feedMsg

        | BookmarksMsg subMsg ->
            let bookmarks, extMsg = Bookmarks.update subMsg model.Bookmarks
            let model = { model with Bookmarks = bookmarks }
            model, handleBookmarksExternal model extMsg

        | FromBookmarks feedMsg ->
            // What a note card opens goes right of the column: a thread, an author's page..., or a picture
            model, openFrom BookmarksPage feedMsg

        | ArticlesMsg subMsg ->
            let articles, extMsg = NoteList.update subMsg model.Articles
            let model = { model with Articles = articles }
            match extMsg with
            | NoteList.NoOp -> model, Cmd.none
            | NoteList.Load (_, until) -> model, Cmd.ofMsg (ArticlesWanted until)

        | FromArticles feedMsg ->
            // What an article's card opens goes right of the column: its thread, its author's page...
            model, openFrom ArticlesPage feedMsg

        | SearchMsg subMsg ->
            let newSearch, extMsg = Search.update subMsg model.Search
            handleSearchExternal extMsg { model with Search = newSearch }

        | SettingsMsg subMsg ->
            let newSettings, extMsg = Settings.update subMsg model.Settings
            match extMsg, currentAccount model with
            // Kept for the account shown, and saved
            | Settings.ProofOfWorkChanged bits, Some account ->
                let proofOfWork = ProofOfWork.withAccount account bits model.ProofOfWork
                { model with Settings = newSettings; ProofOfWork = proofOfWork },
                saveSettings model.SettingsFile { Pictures = newSettings.Pictures; ProofOfWork = proofOfWork; WithoutClientTag = model.WithoutClientTag }
            | Settings.NamesClientChanged withClient, Some account ->
                let withoutClientTag = ClientTagChoice.withAccount account withClient model.WithoutClientTag
                { model with Settings = newSettings; WithoutClientTag = withoutClientTag },
                saveSettings model.SettingsFile { Pictures = newSettings.Pictures; ProofOfWork = model.ProofOfWork; WithoutClientTag = withoutClientTag }
            // Saved in config.json, the rest of which stays as it is; shown once saved
            | Settings.ApplicationsChanged apps, _ ->
                match AppConfig.saveApplications (AppConfig.pathNextTo model.AccountsFile) apps with
                | Ok () ->
                    { model with Settings = newSettings; Config = { model.Config with Applications = apps } },
                    Cmd.batch [
                        Cmd.ofMsg (SettingsMsg (Settings.ApplicationsMsg (Applications.Saved apps)))
                        // The feed's copy draws the events' menus
                        Cmd.ofMsg (HomeMsg (Home.FeedMsg (Feed.ApplicationsChanged apps))) ]
                | Error reason ->
                    { model with Settings = newSettings },
                    Cmd.ofMsg (SettingsMsg (Settings.ApplicationsMsg (Applications.NotSaved reason)))
            // Written in spam-rules.cel, then applied: Ndk judges again what the rules hid before
            | Settings.SaveSpamRules text, _ ->
                let path = SpamRulesFile.pathNextTo model.AccountsFile
                let answer =
                    match SpamRulesFile.save path text with
                    | Ok () ->
                        let loaded = SpamRulesFile.ofText NdkClient.spamRuleLanguage SpamRulesFile.shippedPath text None
                        NdkClient.setSpamRules loaded.Rules model.Ndk
                        SpamRulesEditor.Loaded (loaded.Text, loaded.Problems, loaded.Applied, loaded.Failure)
                    | Error reason -> SpamRulesEditor.NotSaved reason
                { model with Settings = newSettings }, Cmd.ofMsg (SettingsMsg (Settings.SpamRulesMsg answer))
            // Read again, as changed elsewhere, and applied
            | Settings.ReloadSpamRules, _ ->
                let loaded =
                    SpamRulesFile.load NdkClient.spamRuleLanguage SpamRulesFile.shippedPath (SpamRulesFile.pathNextTo model.AccountsFile)
                NdkClient.setSpamRules loaded.Rules model.Ndk
                { model with Settings = newSettings },
                Cmd.ofMsg (SettingsMsg (Settings.SpamRulesMsg (SpamRulesEditor.Loaded (loaded.Text, loaded.Problems, loaded.Applied, loaded.Failure))))
            | _ ->
                let cmd = handleSettingsExternal model extMsg
                let model = { model with Settings = newSettings }
                match subMsg with
                // The account's page is read again as it shows
                | Settings.SwitchTab Settings.AccountTab -> model, Cmd.batch [ cmd; accountPageDetails model ]
                | _ -> model, cmd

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

        | ProfileImageFetched (author, pictureUrl, imageData) ->
            let authorBytes = authorIdToBytes author

            // The profile is in the DomainStore: it was put there before its picture was loaded.
            // A picture the author replaced since then is not theirs anymore.
            match DomainStore.getProfile author model.Store with
            | Some profile when profile.Picture = Some pictureUrl ->
                let newStore = DomainStore.setProfilePictureData author imageData model.Store
                let userProfile = toUserProfile profile (Some imageData)

                // Home passes it on to the feed's profile cache
                let newHome, _ = Home.update (Home.ProfileUpdated (authorBytes, userProfile)) model.Home

                { model with Store = newStore; Home = newHome }, Cmd.none
            | _ ->
                model, Cmd.none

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
            // The relays each thread's note came from grow as more relays send it
            let threadRelaysCmd =
                Cmd.batch [
                    for column, thread in Home.threads model.Home do
                        match NdkClient.seenOn thread.Note.Id model.Ndk with
                        | relays when relays <> thread.SeenOn ->
                            Cmd.ofMsg (HomeMsg (Home.ThreadMsg (column, Thread.RelaysSeen (thread.Note.Id, relays))))
                        | _ -> ()
                ]
            // And so do those of the note whose info is shown
            let eventInfoRelaysCmd =
                match model.Home.Feed.EventInfo with
                | Some note ->
                    match NdkClient.seenOn note.Id model.Ndk with
                    | relays when relays |> List.exists (fun relay -> not (List.contains relay note.Relays)) ->
                        Cmd.ofMsg (HomeMsg (Home.FeedMsg (Feed.EventInfoRelaysSeen (note.Id, relays))))
                    | _ -> Cmd.none
                | None -> Cmd.none
            // And each author's page shows what the relays have sent of the author since
            let authorCmd =
                Cmd.batch [
                    for column, page in Home.authors model.Home do
                        let details = authorDetails page.Author model
                        if not (page.Details |> Option.exists (Author.Details.same details)) then
                            Cmd.ofMsg (AuthorDetailsFound (column, page.Author, details))
                ]
            // And so does the account's own page, in Settings > Account, while it is shown
            let accountPageCmd = accountPageDetails model
            let authorCmd = Cmd.batch [ authorCmd; accountPageCmd ]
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
                    (DomainStore.setRelaySubscriptions snapshot.RelaySubscriptions model.Store)
            // So does a login that failed (NIP-42), when a snapshot first sees it
            let store =
                snapshot.RelayLogins
                |> Map.fold (fun store relay logins ->
                    let before = DomainStore.relayLogins relay model.Store
                    logins
                    |> List.fold (fun store (account, status) ->
                        match status with
                        | Nostra.Ndk.State.AuthenticationFailed reason
                            when not (before |> List.exists (fun (known, was) -> AuthorId.equals known account && was = status)) ->
                            DomainStore.logRelay relay { At = now; Kind = LogLoginFailed account; Message = reason } store
                        | _ -> store) store) store
                |> DomainStore.setRelayLogins snapshot.RelayLogins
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

                // Whom the author pages say the account follows: these, and no others
                let followCmds = [ Cmd.ofMsg (HomeMsg (Home.SetFollowed contacts)) ]

                // The profiles Ndk already holds of the contacts, from its event store or from relays
                let users = NdkClient.users model.Ndk
                let storedProfileCmds =
                    contacts
                    |> List.choose (fun contact ->
                        users
                        |> Map.tryFind (AuthorId.toBytes contact)
                        |> Option.bind _.Profile
                        |> Option.map (fun profile -> Cmd.ofMsg (StoredProfileLoaded (contact, profile))))

                // The feed, while its column shows this account's: what Ndk stored of the
                // contacts, then the relays, metadata first
                let model, feedCmd =
                    if Home.feedAccount model.Home |> Option.exists (AuthorId.equals author) then
                        startFeed author contacts model
                    else
                        model, Cmd.ofMsg (SetStatusMessage $"Loaded {contacts.Length} contacts")

                // The follow lists of the contacts, which Ndk keeps for the web of trust of the
                // spam filter. Each is asked for once while the account is shown. The account's
                // own list is left to its own subscription: Ndk passes an event on only once.
                let followListsToAsk =
                    contacts
                    |> List.filter (fun contact -> not (AuthorId.equals contact author))
                    |> List.distinctBy AuthorId.toBytes
                    |> List.filter (fun contact -> not (model.FollowListsAsked.Contains (AuthorId.toHex contact)))
                fetchFollowLists model.Ndk (Some author) followListsToAsk
                let followListsAsked =
                    followListsToAsk |> List.fold (fun asked contact -> Set.add (AuthorId.toHex contact) asked) model.FollowListsAsked

                { model with
                    Store = newStore
                    Navigation = newNav
                    FollowListsAsked = followListsAsked },
                // The Articles page shown asks again, of whom the account follows now: at startup
                // and after a switch of account, the list arrives after the page asked
                let articlesCmd =
                    if Home.showsPage ArticlesPage model.Home then Cmd.ofMsg (ArticlesWanted None)
                    else Cmd.none
                Cmd.batch (followCmds @ storedProfileCmds @ [ feedCmd; articlesCmd ])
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

        | NostrListReceived event ->
            match currentAccount model with
            | Some account when AuthorId.equals account event.PubKey ->
                match event.Kind with
                | Kind.BlossomServerList -> model, Cmd.ofMsg (toMediaServers (MediaServers.ListReceived event))
                | Kind.Contacts -> model, Cmd.ofMsg (toFollows (Follows.ListReceived event))
                | Kind.RelayList -> model, Cmd.ofMsg (toAccountRelays (AccountRelays.ListReceived event))
                | Kind.Metadata -> model, Cmd.ofMsg (toProfileEditor (ProfileEditor.ProfileReceived event))
                | Kind.SearchRelays -> model, Cmd.ofMsg (toSearchRelays (RelayTagList.ListReceived event))
                // Read with the account's key: the private items of its mute list and bookmarks
                | Kind.MuteList ->
                    model, Cmd.ofMsg (toMutes (MuteEditor.ListReceived (event, privateItemsOf (secretOf account model) event)))
                | Kind.Bookmarks ->
                    model, Cmd.ofMsg (BookmarksMsg (Bookmarks.ListReceived (event, privateItemsOf (secretOf account model) event)))
                | _ -> model, Cmd.none
            | _ -> model, Cmd.none

        // The relays answered for the account's lists, which can be changed from now on
        | AccountMetadataEnded subscription ->
            match NdkClient.subscriptionOwner subscription model.Ndk, currentAccount model with
            | Some owner, Some current when AuthorId.equals owner current -> model, accountListsSearched current
            | _ -> model, Cmd.none

        | AccountListsSearchEnded account ->
            if currentAccount model |> Option.exists (AuthorId.equals account) then
                model, accountListsSearched account
            else
                model, Cmd.none

        | MetadataEoseReceived subscriptionId ->
            // Metadata subscription completed - now subscribe to events for those authors
            match model.PendingMetadataSubscriptions |> Map.tryFind subscriptionId with
            | Some (account, contacts) ->
                { subscribeFeed account contacts model with
                    PendingMetadataSubscriptions = model.PendingMetadataSubscriptions |> Map.remove subscriptionId },
                Cmd.ofMsg (SetStatusMessage $"Metadata loaded, subscribing to events from {contacts.Length} authors...")
            | None ->
                // Unknown subscription, ignore
                model, Cmd.none

        | ThreadShown (column, note) ->
            model.ThreadSubscriptions |> Map.tryFind column |> Option.iter (fun subscription -> NdkClient.unsubscribe subscription model.Ndk)
            let root = NdkClient.tryEvent note.Id model.Ndk |> Option.bind (fun event -> ThreadTags.root event.Tags)
            let isParent (eventId: EventId) = note.ReplyTo |> Option.exists (fun parent -> EventId.toBytes parent = EventId.toBytes eventId)
            // An article is named by its address too, in all its versions (NIP-22, NIP-25): by
            // what answers or reacts to it ("a"), and by every comment under it ("A")
            let address = FeedEvent.address note
            let rootAddress = FeedEvent.threadAddress note
            // Ndk does not pass on the events it stored when relays send them again, so what it
            // holds of the thread is read from it, as relays are asked for it (`threadFilters`):
            // what names the note, its address or the thread's root, and the note the shown one
            // replies to. What names them may have been stored before the spam filter, or before
            // its web of trust, so it goes through the filter again; the parent, asked for by its
            // id, does not.
            let parent, named =
                NdkClient.query (threadFilters note.Id root note.ReplyTo address rootAddress) model.Ndk
                |> List.filter (fun event -> EventId.toBytes event.Id <> EventId.toBytes note.Id)
                |> List.partition (fun event -> isParent event.Id)
            let stored =
                parent @ NdkClient.accepted named model.Ndk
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
            let subscription =
                subscribeThread model.Ndk (currentAccount model) (hintsFor (EventId.toHex note.Id) model) note.Id root parentToFetch address rootAddress
            { model with ThreadSubscriptions = model.ThreadSubscriptions |> Map.add column subscription },
            Cmd.batch [
                if not storedNotes.IsEmpty then
                    Cmd.ofMsg (HomeMsg (Home.FeedMsg (Feed.ThreadNotesReceived storedNotes)))
                for msg in storedInteractions do
                    Cmd.ofMsg (HomeMsg (Home.FeedMsg msg))
                Cmd.ofMsg (HomeMsg (Home.ThreadMsg (column, Thread.RelaysSeen (note.Id, NdkClient.seenOn note.Id model.Ndk))))
            ]

        | ThreadClosed column ->
            model.ThreadSubscriptions |> Map.tryFind column |> Option.iter (fun subscription -> NdkClient.unsubscribe subscription model.Ndk)
            { model with ThreadSubscriptions = model.ThreadSubscriptions |> Map.remove column }, Cmd.none

        | TrafficMsg subMsg ->
            let traffic, extMsg = TrafficPanel.update subMsg model.Traffic
            let model = { model with Traffic = traffic }
            match extMsg with
            | TrafficPanel.NoOp -> model, Cmd.none
            | TrafficPanel.ClearLog ->
                RelayTraffic.clear model.Ndk.Traffic
                model, Cmd.none
            | TrafficPanel.ShowRelay relay -> model, Cmd.ofMsg (HomeMsg (Home.FeedMsg (Feed.ViewRelay relay)))
            // The event as the relay sent it or the app sent it: Ndk may not hold it (the spam
            // filter hid it, or nothing kept it)
            | TrafficPanel.InspectEvent event ->
                model, Cmd.ofMsg (HomeMsg (Home.FeedMsg (Feed.ViewEventInfo (toFeedEvent (NdkClient.seenOn event.Id model.Ndk) event))))

        | NotesWatched notes when notes = model.Counts.Asked -> model, Cmd.none

        | NotesWatched notes ->
            let cache = model.Home.Feed.EventCache
            let noteOf (hex: string) =
                EventId.parse hex |> Result.toOption |> Option.bind (fun id -> cache |> Map.tryFind (EventId.toBytes id))
            // The outbox model knows where their author reads
            let routed (hex: string) =
                noteOf hex
                |> Option.bind (fun note -> NdkClient.tryUser note.Author model.Ndk)
                |> Option.exists _.RelaysFrom.IsSome
            let complete = Counts.completeAt DateTime.UtcNow routed model.Counts
            if notes.IsEmpty then
                model.Counts.Subscription |> Option.iter (fun subscription -> NdkClient.unsubscribe subscription model.Ndk)
                { model with Counts = { Counts.empty with CompleteUntil = complete } }, Cmd.none
            else
                let fresh, caughtUp, since = Counts.split complete notes
                let filtersOf (notes: string list) since =
                    if notes.IsEmpty then []
                    else
                        countsFilters
                            (notes |> List.choose (EventId.parse >> Result.toOption))
                            (notes |> List.choose noteOf |> List.choose FeedEvent.address |> List.distinct)
                            since
                let subscription =
                    subscribeCounts model.Ndk (currentAccount model) model.Counts.Subscription (filtersOf fresh None @ filtersOf caughtUp since)
                // Ndk does not pass on what it holds when relays send it again: what it holds of
                // the notes just shown is read from it, as relays are asked for it, and goes
                // through the spam filter again, as a thread's (see ThreadShown)
                let stored =
                    let shown = Set.difference notes model.Counts.Asked |> Set.toList
                    if shown.IsEmpty then []
                    else
                        let held = NdkClient.query (filtersOf shown None) model.Ndk
                        NdkClient.accepted held model.Ndk |> List.map (classifyEvent "")
                let storedNotes =
                    stored
                    |> List.choose (function NoteEvent note -> Some { note with Relays = NdkClient.seenOn note.Id model.Ndk } | _ -> None)
                { model with
                    Counts = { Subscription = Some subscription; Asked = notes; Answered = false; CompleteUntil = complete } },
                Cmd.batch [
                    if not storedNotes.IsEmpty then
                        Cmd.ofMsg (HomeMsg (Home.FeedMsg (Feed.ThreadNotesReceived storedNotes)))
                    for update in stored do
                        match update with
                        | NoteEvent _ -> ()
                        | update ->
                            for msg in threadFeedMsg update |> Option.toList do
                                Cmd.ofMsg (HomeMsg (Home.FeedMsg msg))
                ]

        | CountsAnswered subscription when model.Counts.Subscription = Some subscription ->
            { model with Counts = { model.Counts with Answered = true } }, Cmd.none

        | CountsAnswered _ -> model, Cmd.none

        | CountsEventReceived (owner, update) ->
            let toFeed msg = Cmd.ofMsg (HomeMsg (Home.FeedMsg msg))
            // Ndk passes an event on once, with the first subscription that brought it: what the
            // feed asks for (text notes and reposts by the account and the authors it follows)
            // goes to the feed, which shows it if it is not a reply, and keeps and counts it
            let forFeed (item: FeedEvent) =
                (item.Kind = Kind.Text || item.Kind = Kind.Repost)
                && (model.Home.FollowedAuthors.Contains (AuthorId.toBytes item.Author)
                    || currentAccount model |> Option.exists (AuthorId.equals item.Author))
            match update with
            | NoteEvent note when forFeed note -> model, Cmd.ofMsg (NostrEventReceived (owner, note))
            // A reply or a comment: kept and counted, as a thread's
            | NoteEvent note -> model, toFeed (Feed.ThreadNotesReceived [ note ])
            | RepostEvent (item, repost) ->
                model,
                Cmd.batch [
                    toFeed (Feed.RepostReceived repost)
                    if forFeed item then Cmd.ofMsg (NostrEventReceived (owner, item))
                ]
            | ReactionEvent reaction -> model, toFeed (Feed.ReactionReceived reaction)
            | ZapEvent zap -> model, toFeed (Feed.ZapReceived zap)
            | _ -> model, Cmd.none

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

        | AuthorShown (column, author) ->
            model.AuthorSubscriptions |> Map.tryFind column |> Option.iter (fun (_, subscription) -> NdkClient.unsubscribe subscription model.Ndk)
            // What Ndk holds now, then what the relays send: the relay snapshot reads it again
            // every second. Relays that never answer would leave the page waiting.
            let subscription = subscribeAuthorPage model.Ndk (currentAccount model) (hintsFor (AuthorId.toHex author) model) author
            { model with AuthorSubscriptions = model.AuthorSubscriptions |> Map.add column (author, subscription) },
            Cmd.batch [
                Cmd.ofMsg (AuthorDetailsFound (column, author, authorDetails author model))
                if (DomainStore.getCachedProfile author model.Store).IsNone then
                    handleHomeExternal model (Home.RequestProfile author)
                UICmd.ofAsyncPerform (fun () -> Async.Sleep 10000) () (fun () -> AuthorSearchEnded subscription)
            ]

        | AuthorDetailsFound (column, author, details) ->
            // The pictures of the accounts both follow: the profiles not loaded yet are asked for
            let missing =
                details.CommonFollows
                |> List.filter (fun follow -> (DomainStore.getCachedProfile follow model.Store).IsNone)
                |> List.map Home.RequestProfile
            model,
            Cmd.batch [
                Cmd.ofMsg (HomeMsg (Home.AuthorMsg (column, Author.DetailsFound (author, details))))
                if not missing.IsEmpty then
                    handleHomeExternal model (Home.Batch missing)
            ]

        | AuthorSearchEnded subscription ->
            match model.AuthorSubscriptions |> Map.tryFindKey (fun _ (_, shown) -> shown = subscription) with
            | Some column ->
                let author, _ = model.AuthorSubscriptions[column]
                model, Cmd.ofMsg (HomeMsg (Home.AuthorMsg (column, Author.SearchEnded author)))
            | None -> model, Cmd.none

        | LookupEventReceived (subscription, relayUrl, event) ->
            match model.Lookup with
            | Some lookup when lookup.Subscription = subscription && isLookedFor lookup.Target event ->
                NdkClient.unsubscribe subscription model.Ndk
                // Its thread asks the same relays: the code named them, or its author writes there
                { withHints (EventId.toHex event.Id) lookup.Relays model with Lookup = None },
                let what = match lookup.Target with Search.Address _ -> "the event" | _ -> "the note"
                openFoundNote model what (toFeedEvent [ relayUrl ] event)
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

        | SearchNoteFound (subscription, note) when model.WordsSearch = Some subscription ->
            // Cached as a thread's notes are, so that its card draws it and its author is asked for
            model,
            Cmd.batch [
                Cmd.ofMsg (HomeMsg (Home.FeedMsg (Feed.ThreadNotesReceived [ note ])))
                Cmd.ofMsg (SearchMsg (Search.NoteFound note)) ]
        | SearchNoteFound _ -> model, Cmd.none

        | SearchPersonFound (subscription, author, profile, publishedAt) when model.WordsSearch = Some subscription ->
            model, Cmd.ofMsg (SearchMsg (Search.PersonFound (author, profile, publishedAt)))
        | SearchPersonFound _ -> model, Cmd.none

        | WordsSearchEnded subscription when model.WordsSearch = Some subscription ->
            NdkClient.unsubscribe subscription model.Ndk
            { model with WordsSearch = None }, Cmd.ofMsg (SearchMsg Search.WordsSearchEnded)
        | WordsSearchEnded _ -> model, Cmd.none

        | FromSearch feedMsg ->
            // What a note's card opens goes right of the column
            model, openFrom SearchPage feedMsg

        | ArticlesWanted until ->
            model.ArticlesLoad |> Option.iter (fun load -> NdkClient.unsubscribe load.Subscription model.Ndk)
            let follows = Navigation.currentAccount model.Navigation |> Option.map _.Following |> Option.defaultValue []
            match subscribeFollowedArticles model.Ndk (currentAccount model) follows until NoteList.pageSize with
            | Some subscription ->
                { model with ArticlesLoad = Some { Column = None; Source = FollowedArticles; Subscription = subscription; Until = until } },
                Cmd.batch [
                    notesFound None FollowedArticles (storedNotesOf FollowedArticles until model)
                    // Relays that never answer would leave the page waiting
                    UICmd.ofAsyncPerform (fun () -> Async.Sleep 10000) () (fun () -> NotesLoadEnded subscription)
                ]
            // Following no one: no article to ask for
            | None ->
                { model with ArticlesLoad = None }, Cmd.ofMsg (ArticlesMsg (NoteList.LoadEnded FollowedArticles))

        | NotesWanted (column, source, until) ->
            model.NotesLoads |> Map.tryFind column |> Option.iter (fun load -> NdkClient.unsubscribe load.Subscription model.Ndk)
            // An author's notes and articles are on the relays they write to, and on those a
            // pasted code named. A hashtag's are wherever people wrote them: the relays the app reads.
            let relays =
                match source with
                | ByAuthor author | ArticlesBy author -> hintsFor (AuthorId.toHex author) model @ writeRelaysOf (Some author) model |> List.distinct
                | WithHashtag _ | FollowedArticles -> []
                // Asked of that relay alone
                | OnRelay relay -> [ relay ]
            let subscription =
                subscribeNoteList model.Ndk (currentAccount model) relays source until NoteList.pageSize
            { model with NotesLoads = model.NotesLoads |> Map.add column { Column = Some column; Source = source; Subscription = subscription; Until = until } },
            Cmd.batch [
                notesFound (Some column) source (storedNotesOf source until model)
                // Relays that never answer would leave the page waiting
                UICmd.ofAsyncPerform (fun () -> Async.Sleep 10000) () (fun () -> NotesLoadEnded subscription)
            ]

        | ListedNoteReceived (subscription, note) ->
            match notesLoadOf subscription model with
            | Some load -> model, notesFound load.Column load.Source [ note ]
            | None -> model, Cmd.none

        | NotesLoadEnded subscription ->
            match notesLoadOf subscription model with
            | Some load ->
                NdkClient.unsubscribe subscription model.Ndk
                let model =
                    match load.Column with
                    | Some column -> { model with NotesLoads = model.NotesLoads |> Map.remove column }
                    | None -> { model with ArticlesLoad = None }
                model,
                Cmd.batch [
                    // What Ndk received meanwhile for something else is not passed on again
                    notesFound load.Column load.Source (storedNotesOf load.Source load.Until model)
                    Cmd.ofMsg (toNoteList load.Column (NoteList.LoadEnded load.Source))
                ]
            | None -> model, Cmd.none

        | NotesClosed column ->
            model.NotesLoads |> Map.tryFind column |> Option.iter (fun load -> NdkClient.unsubscribe load.Subscription model.Ndk)
            { model with NotesLoads = model.NotesLoads |> Map.remove column }, Cmd.none

        | AuthorClosed column ->
            model.AuthorSubscriptions |> Map.tryFind column |> Option.iter (fun (_, subscription) -> NdkClient.unsubscribe subscription model.Ndk)
            { model with AuthorSubscriptions = model.AuthorSubscriptions |> Map.remove column }, Cmd.none

        | StartSession ->
            // Before any relay connects. Ndk saves profile pictures unless told not to.
            NdkClient.setProfilePictureDownloads (model.Settings.Pictures.ProfilePictures = DisplayAndCache) model.Ndk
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
            shown, Cmd.batch (Cmd.ofMsg ConnectToAllRelays :: Cmd.ofMsg RemoveExpiredPictures :: showCmd :: otherProfiles)

        | RemoveExpiredPictures ->
            // Off the UI thread. The app can stay open for days, so it looks again every hour.
            let remove () = async {
                do! Async.SwitchToThreadPool ()
                let removed = PictureCache.removeExpired PictureCache.defaultFolder DateTime.UtcNow
                if removed > 0 then printfn "[TRACE] Removed %d cached pictures kept long enough" removed
                do! Async.Sleep (TimeSpan.FromHours 1.0)
            }
            model, UICmd.ofAsyncPerform remove () (fun () -> RemoveExpiredPictures)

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
            Cmd.batch [ Cmd.ofMsg (SetStatusMessage (deliveryStatus delivery)); deliveryShown delivery ]

        | MinePublication (what, secret, publication, bits, extraRelays, onFailure) ->
            let id = model.NextMiningId
            let cancellation = new Threading.CancellationTokenSource()
            let work = { Id = id; What = what; Bits = bits; Account = SecretKey.getPubKey secret; Cancellation = cancellation }
            let withClient = namesClient work.Account model
            // The miner waits for its threads: not on the UI thread
            let mine () = async {
                do! Async.SwitchToThreadPool ()
                return
                    try Some (signPublication secret bits withClient cancellation.Token publication)
                    with :? OperationCanceledException -> None
            }
            let mined signed = PublicationMined (id, what, signed, extraRelays, onFailure)
            { model with Mining = model.Mining @ [ work ]; NextMiningId = id + 1 },
            UICmd.ofAsyncEither mine () mined (fun error ->
                eprintfn "The proof of work of a %s failed: %s" (what.ToLower()) error.Message
                mined None)

        | PublicationMined (id, what, signed, extraRelays, onFailure) ->
            let work = model.Mining |> List.tryFind (fun work -> work.Id = id)
            work |> Option.iter (fun work -> work.Cancellation.Dispose())
            let model = { model with Mining = model.Mining |> List.filter (fun work -> work.Id <> id) }
            match signed, work with
            | Some event, _ ->
                model, publishEvent model what event extraRelays onFailure
            // Canceled: a note goes back to the compose box, unless another account is shown now
            | None, Some work when currentAccount model |> Option.exists (AuthorId.equals work.Account) ->
                if what = mediaServersWhat then
                    model, Cmd.ofMsg (toMediaServers (MediaServers.DeliveryChanged "Not published: its proof of work was canceled."))
                elif what = followListWhat then
                    model, Cmd.ofMsg (toFollows (Follows.DeliveryChanged "Not published: its proof of work was canceled. Your relays still have the list before this change."))
                elif what = relayListWhat then
                    model, Cmd.ofMsg (toAccountRelays (AccountRelays.DeliveryChanged "Not published: its proof of work was canceled. Your relays still have the list before this change."))
                elif what = messageRelaysWhat then
                    model, Cmd.ofMsg (toMessageRelays (RelayTagList.DeliveryChanged "Not published: its proof of work was canceled. Your relays still have the list before this change."))
                elif what = searchRelaysWhat then
                    model, Cmd.ofMsg (toSearchRelays (RelayTagList.DeliveryChanged "Not published: its proof of work was canceled. Your relays still have the list before this change."))
                elif what = profileWhat then
                    model, Cmd.ofMsg (toProfileEditor (ProfileEditor.DeliveryChanged "Not published: its proof of work was canceled. Your relays still have your profile before this change."))
                else
                    model, onFailure
            | None, _ ->
                model, Cmd.none

        // A gift wrap of a private message sent from here: delivered once a relay of the member's
        // took it, not delivered once all refused it
        | PublishResult (relayUrl, eventId, accepted, reason) when model.MessageWraps.ContainsKey (EventId.toHex eventId) ->
            let key = EventId.toHex eventId
            let wrap = model.MessageWraps[key]
            let relay = NdkClient.relayKey relayUrl |> Option.defaultValue relayUrl
            let changed delivery = Cmd.ofMsg (toMessages (Messages.DeliveryChanged (wrap.Message, wrap.Member, delivery)))
            if not (wrap.Relays.Contains relay) then
                model, Cmd.none
            elif accepted then
                { model with MessageWraps = Map.remove key model.MessageWraps }, changed Messages.Delivered
            else
                let refused = { wrap with Refused = wrap.Refused.Add relay; LastRefusal = Some $"{relayUrl}: {reason}" }
                if refused.Refused.Count >= refused.Relays.Count then
                    let reason =
                        if refused.Relays.Count = 1 then $"their relay refused it ({refused.LastRefusal.Value})"
                        else $"their {refused.Relays.Count} relays refused it (last, {refused.LastRefusal.Value})"
                    { model with MessageWraps = Map.remove key model.MessageWraps }, changed (Messages.NotDelivered reason)
                else
                    { model with MessageWraps = Map.add key refused model.MessageWraps }, Cmd.none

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
                { model with Deliveries = deliveries },
                Cmd.batch [ Cmd.ofMsg (SetStatusMessage (deliveryStatus answered)); deliveryShown answered ]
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

    /// Asks the relays shown, in Settings and in Home's columns, for their information documents
    /// (NIP-11), for their icons and names: each once, until it answers or fails
    let private askRelayDocuments (model: Model, cmd: Cmd<Msg>) =
        let wanted =
            (model.Settings.Relays.Relays |> List.map _.Url)
            @ (AccountRelays.relays model.Settings.AccountRelays |> List.map _.Url)
            @ RelayTagList.relays model.Settings.MessageRelays
            @ RelayTagList.relays model.Settings.SearchRelays
            @ Home.relaysShown model.Home
            |> List.filter (fun relay -> (DomainStore.relayDocument relay model.Store).IsNone)
            |> List.distinctBy RelayInformation.normalizeUrl
        if wanted.IsEmpty then
            model, cmd
        else
            { model with Store = wanted |> List.fold (fun store relay -> DomainStore.setRelayDocument relay DocumentLoading store) model.Store },
            Cmd.batch (cmd :: (wanted |> List.map fetchRelayDocumentOf))

    /// Wraps `updateModel`: the feed draws the reactions of the account shown, and lets it react
    /// when it has its secret key here
    let private withFeedAccount (model: Model, cmd: Cmd<Msg>) =
        let account = Navigation.currentAccount model.Navigation
        let feed =
            Feed.withAccount (account |> Option.map _.PublicKey) (account |> Option.exists _.SecretKey.IsSome) model.Home.Feed
        if obj.ReferenceEquals(feed, model.Home.Feed) then model, cmd
        else { model with Home = { model.Home with Feed = feed } }, cmd

    // What each version of the lists hides and holds, computed once: `update` runs for every message
    let private mutesOfList = System.Runtime.CompilerServices.ConditionalWeakTable<PrivateList.Model, Mutes>()
    let private bookmarkedOfList = System.Runtime.CompilerServices.ConditionalWeakTable<PrivateList.Model, Set<BookmarkList.Item>>()

    /// Wraps `updateModel`: the feed hides what the account's mute list hides (NIP-51), and its
    /// notes' menus say which notes and articles it bookmarked, and why its lists cannot change, if they cannot.
    /// The profiles of the muted authors are asked for once for each version of the list:
    /// Settings > Muted draws their pictures and names.
    let private withLists (model: Model, cmd: Cmd<Msg>) =
        let canPublish = Navigation.currentAccount model.Navigation |> Option.exists _.SecretKey.IsSome
        let seenBefore, _ = mutesOfList.TryGetValue model.Settings.Mutes.List
        let profilesCmd =
            if seenBefore then Cmd.none
            else
                match MuteEditor.authorsWanted model.Settings.Mutes with
                | [] -> Cmd.none
                | authors -> Cmd.ofMsg (HomeMsg (Home.FeedMsg (Feed.ProfilesWanted authors)))
        let cmd = Cmd.batch [ cmd; profilesCmd ]
        let mutes = mutesOfList.GetValue(model.Settings.Mutes.List, fun _ -> MuteEditor.mutes model.Settings.Mutes)
        let bookmarked = bookmarkedOfList.GetValue(model.Bookmarks.List, fun _ -> Bookmarks.bookmarked model.Bookmarks)
        let feed =
            Feed.withLists mutes bookmarked
                (MuteEditor.whyNotEditable canPublish model.Settings.Mutes)
                (Bookmarks.whyNotEditable canPublish model.Bookmarks)
                model.Home.Feed
        if obj.ReferenceEquals(feed, model.Home.Feed) then model, cmd
        else { model with Home = { model.Home with Feed = feed } }, cmd

    /// Wraps `updateModel`: Ndk logs in as the account shown (NIP-42) with its secret key, on the
    /// relays that want a login, and is told when the account is given its key, or stripped of
    /// it. `showAccount` and `leaveAccount` tell it when the account shown changes.
    /// The account's private messages are opened again with the key given, or closed without it.
    let private followSecretKey (previous: Model) (model: Model, cmd: Cmd<Msg>) =
        if LanguagePrimitives.PhysicalEquality previous.Navigation model.Navigation then
            model, cmd
        else
            match Navigation.currentAccount previous.Navigation, Navigation.currentAccount model.Navigation with
            | Some before, Some after when AuthorId.equals before.PublicKey after.PublicKey ->
                let keyOf (account: Account) = account.SecretKey |> Option.map SecretKey.toBytes
                if keyOf before <> keyOf after then
                    NdkClient.setSigner after.PublicKey after.SecretKey model.Ndk
                    let account = after.PublicKey
                    let messages = { Messages.init (Some account) model.Messages.Read with IsShown = model.Messages.IsShown }
                    // Its lists' private items (NIP-51) are read with the key given
                    let storedLists =
                        [ Kind.MuteList; Kind.Bookmarks ]
                        |> List.choose (fun kind -> NdkClient.tryLatest kind account "" model.Ndk)
                        |> List.map (NostrListReceived >> Cmd.ofMsg)
                    { model with Messages = messages },
                    Cmd.batch [
                        cmd
                        yield! storedLists
                        UICmd.ofAsyncPerform (storedMessages account after.SecretKey) model.Ndk (fun (messages, unopened) ->
                            ChatMessagesOpened (account, messages, unopened, true)) ]
                else
                    model, cmd
            | _ -> model, cmd

    /// Wraps `updateModel`: what a page of the sidebar's menu does as its column of Home's opens or
    /// closes. Home's feed is filled and subscribed as its column opens, and its subscription
    /// closes with it. The notifications shown are seen: as their column opens, and what came
    /// while it was open as it closes. Messages reads the room shown while its column is open.
    /// Bookmarks asks for its notes as it opens, Articles for the newest articles, and Settings >
    /// Account reads its details then, not a second later.
    let private followPages (previous: Model) (model: Model, cmd: Cmd<Msg>) =
        if LanguagePrimitives.PhysicalEquality previous.Home.Columns model.Home.Columns then
            model, cmd
        else
            let before, after = Home.pagesShown previous.Home, Home.pagesShown model.Home
            let opened, closed = Set.difference after before, Set.difference before after
            if opened.IsEmpty && closed.IsEmpty then
                model, cmd
            else
                let model, feedCmd =
                    if opened.Contains HomePage then openFeed model
                    elif closed.Contains HomePage then stopFeed model, Cmd.none
                    else model, Cmd.none
                let model, seenCmd =
                    if opened.Contains NotificationsPage then
                        updateNotifications (currentAccount model) (Notifications.Opened DateTime.UtcNow) model
                    elif closed.Contains NotificationsPage then
                        updateNotifications (currentAccount model) (Notifications.Left DateTime.UtcNow) model
                    else model, Cmd.none
                let pageCmds = [
                    if opened.Contains MessagesPage then Cmd.ofMsg (MessagesMsg Messages.PageShown)
                    if closed.Contains MessagesPage then Cmd.ofMsg (MessagesMsg Messages.PageLeft)
                    if opened.Contains BookmarksPage then Cmd.ofMsg (BookmarksMsg Bookmarks.Opened)
                    if closed.Contains BookmarksPage then Cmd.ofMsg (BookmarksMsg Bookmarks.Left)
                    if opened.Contains ArticlesPage then Cmd.ofMsg (ArticlesWanted None)
                    if opened.Contains SettingsPage then accountPageDetails model ]
                model, Cmd.batch (cmd :: feedCmd :: seenCmd :: pageCmds)

    let update (msg: Msg) (model: Model) : Model * Cmd<Msg> =
        updateModel msg model |> followPages model |> saveAccounts model |> followSecretKey model |> askRelayDocuments |> withFeedAccount |> withLists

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

    /// Whether the account shown follows an author
    let private follows (model: Model) (author: AuthorId) =
        model.Home.FollowedAuthors.Contains (authorIdToBytes author)

    /// Why the account shown cannot send private messages: none when it can
    let private whyCannotMessage (model: Model) =
        match Navigation.currentAccount model.Navigation with
        | None -> Some "Add an account to send private messages."
        // Messages are sealed and signed with it
        | Some { SecretKey = None } -> Some (Common.noSecretKey "send private messages")
        | Some _ ->
            match RelayTagList.known model.Settings.MessageRelays with
            | None -> Some "Looking for your relays for private messages on your relays…"
            | Some [] -> Some "You have no relays for private messages (kind 10050): no one could answer you, and your other clients would not have what you send. Add them in Settings > Relays."
            | Some _ -> None

    /// A page of the sidebar's menu, in its column of Home's, with what the column's head has
    /// besides its title (`Home.view`'s `menuPage`). Home's is the feed's column.
    let private menuPageView (model: Model) dispatch (page: AppPage) (frame: Common.ColumnFrame) : Avalonia.FuncUI.Types.IView =
        match page with
        | NotificationsPage ->
            Notifications.view model.Store model.Home.Feed (currentAccount model) model.Notifications frame (FromNotifications >> dispatch) (NotificationsMsg >> dispatch)

        | MessagesPage ->
            let relaysMissing = RelayTagList.known model.Settings.MessageRelays = Some []
            Messages.view model.Store model.Home.Feed (follows model) (whyCannotMessage model) relaysMissing model.Messages frame (FromMessages >> dispatch) (MessagesMsg >> dispatch)

        | ArticlesPage ->
            NoteList.articlesView model.Store model.Home.Feed (currentAccount model) model.Articles frame (FromArticles >> dispatch) (ArticlesMsg >> dispatch)

        | BookmarksPage ->
            let canPublish = Navigation.currentAccount model.Navigation |> Option.exists _.SecretKey.IsSome
            Bookmarks.view model.Store model.Home.Feed (currentAccount model) canPublish model.Bookmarks frame (FromBookmarks >> dispatch) (BookmarksMsg >> dispatch)

        | SearchPage ->
            let isConnected =
                model.Settings.Relays.Relays
                |> List.exists (fun r -> r.Status = RelayConnected)
            let followed (author: AuthorId) = model.Home.FollowedAuthors.Contains (AuthorId.toBytes author)
            Search.view model.Store model.Home.Feed followed model.Search isConnected frame (FromSearch >> dispatch) (SearchMsg >> dispatch)

        | SettingsPage ->
            Settings.view model.Settings (Navigation.currentAccount model.Navigation) model.AccountsFile model.Store model.Home.Feed model.Home.FollowedAuthors (fun relay -> NdkClient.statusIn model.RelayStatuses relay |> Option.defaultValue RelayDisconnected) frame (SettingsMsg >> dispatch)

        | HomePage -> TextBlock.create [] :> Avalonia.FuncUI.Types.IView

    /// The content area: Home's columns, the pages of the sidebar's menu among them
    let private contentView (model: Model) dispatch =
        let canPublish = Navigation.currentAccount model.Navigation |> Option.exists _.SecretKey.IsSome
        let lists : Home.AccountLists =
            { FollowBlocked = Follows.whyNotEditable canPublish model.Settings.Follows
              Relays = AccountRelays.relays model.Settings.AccountRelays
              RelaysBlocked = AccountRelays.whyNotEditable canPublish model.Settings.AccountRelays
              MuteBlocked = MuteEditor.whyNotEditable canPublish model.Settings.Mutes }
        // Without an account there is no feed: the form to add one takes its place, beside
        // the columns Search opened
        let welcome = if model.Navigation.CurrentAccount.IsNone then Some (welcomeView model.Navigation dispatch) else None
        Home.view model.Store model.Home canPublish (accountProofOfWork model) model.Mining (Navigation.currentAccount model.Navigation |> Option.map _.PublicKey) model.Settings.Relays.Relays (fun author -> writeRelaysOf (Some author) model) lists welcome (menuPageView model dispatch) (HomeMsg >> dispatch)

    let view (model: Model) dispatch =
        DockPanel.create [
            DockPanel.background Colors.contentBackground
            DockPanel.children [
                // Left sidebar with navigation. The notifications' column shows the new ones: the
                // bell counts them while it is not open.
                let unread =
                    if Home.showsPage NotificationsPage model.Home then 0 else Notifications.unread model.Home.Feed.Mutes model.Notifications
                // Messages count the unread of the account's chats, the page shown or not
                let unreadMessages = Messages.unread (follows model) model.Messages
                // Its icons alone while Home shows more columns than two, which take the room
                let compact = Home.wantsRoom model.Home
                Navigation.view model.Navigation model.Stats (model.Settings.Pictures.ProfilePictures <> DoNotDisplay) unread unreadMessages model.Traffic.Open (fun page -> Home.showsPage page model.Home) compact (NavigationMsg >> dispatch)

                // Main content area, under the bar of a visit and over the relay traffic panel.
                // The bar comes last, so the content and the panel keep their places among the
                // children when it comes and goes; the panel's place is there, empty while closed.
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
        // An account's own profile goes to Settings > Account's editor too, with the whole event
        let profileReceived (author: AuthorId) (profile: Nostra.Profile) (event: Event) =
            dispatch (NostrProfileReceived (author, profile))
            if NdkClient.accounts ndk |> List.exists (AuthorId.equals author) then
                dispatch (NostrListReceived event)
        let onEvent relayUrl subscriptionId owner event =
            // Whatever subscription brought it: Ndk passes an event on once, with the first that
            // did, and a reply in the feed or a thread is a notification as well. What Search or a
            // relay's feed brought skipped the spam filter (`NdkClient.isUncurated`): it notifies
            // only if the filter accepts it, as it would from any other subscription.
            if mayNotify event then
                let notifications =
                    NdkClient.accounts ndk
                    |> List.choose (fun account -> notificationOf [ relayUrl ] account event |> Option.map (fun n -> account, n))
                if not notifications.IsEmpty
                   && (not (NdkClient.isUncurated subscriptionId) || not (NdkClient.accepted [ event ] ndk).IsEmpty) then
                    for account, notification in notifications do
                        dispatch (NotificationReceived (account, notification))
            // A private message, maybe (NIP-17): only the account it is for can tell
            if event.Kind = Kind.GiftWrap then
                for account in NdkClient.accounts ndk do
                    if isGiftWrapFor account event then
                        dispatch (GiftWrapReceived (account, event))
            // Where someone receives private messages: the account's, or a member's of a room
            if event.Kind = Kind.DirectMessageRelays then
                dispatch (MessageRelaysReceived event)
            // The account's search relays: Settings > Relays shows them, and Search uses them
            if event.Kind = Kind.SearchRelays then
                dispatch (NostrListReceived event)
            // An account's mute list and bookmarks (NIP-51): Settings > Muted and the Bookmarks page
            if (event.Kind = Kind.MuteList || event.Kind = Kind.Bookmarks)
               && NdkClient.accounts ndk |> List.exists (AuthorId.equals event.PubKey) then
                dispatch (NostrListReceived event)
            match classifyEvent relayUrl event with
            // What Search looks for, whatever its kind: it opens as a thread, not in the feed
            | _ when isLookupSubscription subscriptionId -> dispatch (LookupEventReceived (subscriptionId, relayUrl, event))
            // What a search of words found is for the Search page, not the feed. A profile goes to
            // the store too, which draws it, unless Ndk holds a newer one.
            | update when isSearchSubscription subscriptionId ->
                match update with
                | NoteEvent note -> dispatch (SearchNoteFound (subscriptionId, note))
                | ProfileEvent (author, profile) ->
                    if NdkClient.isNewestOf event ndk then
                        profileReceived author profile event
                        dispatch (SearchPersonFound (subscriptionId, author, profile, event.CreatedAt))
                    else
                        // An outdated version: the page shows the newest, which Ndk holds
                        match NdkClient.tryUser author ndk with
                        | Some { Profile = Some newest; ProfileFrom = Some (Nostra.Ndk.State.Stamp (publishedAt, _)) } ->
                            dispatch (SearchPersonFound (subscriptionId, author, newest, publishedAt))
                        | _ ->
                            dispatch (SearchPersonFound (subscriptionId, author, profile, event.CreatedAt))
                | _ -> ()
            // An older profile, follow list or relay list than Ndk holds for its author: a relay
            // sent an outdated version, which must not replace the newer one
            | ProfileEvent _ | ContactsEvent _ | RelayListEvent _ when not (NdkClient.isNewestOf event ndk) -> ()
            // What tags the account went to its notifications above. Its notes are not for the
            // feed, nor its reposts, by anyone; they, its reactions and zaps count for their notes,
            // as anywhere.
            | update when isNotificationsSubscription subscriptionId ->
                match update with
                | RepostEvent (_, repost) -> toFeed (Feed.RepostReceived repost)
                | ReactionEvent reaction -> toFeed (Feed.ReactionReceived reaction)
                | ZapEvent zap -> toFeed (Feed.ZapReceived zap)
                | _ -> ()
            // The notes notifications are about and those bookmarked, for the feed's cache, which draws them
            | update when isCachedNotesSubscription subscriptionId ->
                match update with
                | NoteEvent note
                | RepostEvent (note, _) -> toFeed (Feed.ThreadNotesReceived [ note ])
                | _ -> ()
            // A thread's notes are kept for it, not shown in the feed
            | update when isThreadSubscription subscriptionId -> threadFeedMsg update |> Option.iter toFeed
            // What was done with the notes on screen, which their cards count
            | update when isCountsSubscription subscriptionId -> dispatch (CountsEventReceived (owner, update))
            // A list's notes are for the page that shows them, not for the feed. An author's
            // reposts are too, and count for the note they share, as anywhere.
            | update when isNoteListSubscription subscriptionId ->
                match update with
                | NoteEvent note -> dispatch (ListedNoteReceived (subscriptionId, note))
                | RepostEvent (item, repost) ->
                    dispatch (ListedNoteReceived (subscriptionId, item))
                    toFeed (Feed.RepostReceived repost)
                | _ -> ()
            // Asked for again only to learn which relays have it
            | _ when isEventInfoSubscription subscriptionId -> ()
            // Follow lists for the web of trust: Ndk keeps them, the app shows nothing of them
            | _ when isFollowListsSubscription subscriptionId -> ()
            // The author's page reads the rest from Ndk: their follow list must not be taken
            // for the account's when the page is the account's own
            | update when isAuthorPageSubscription subscriptionId ->
                match update with
                | ProfileEvent (author, profile) -> profileReceived author profile event
                | _ -> ()
            | NoteEvent note -> dispatch (NostrEventReceived (owner, note))
            | RepostEvent (item, repost) ->
                dispatch (NostrEventReceived (owner, item))
                toFeed (Feed.RepostReceived repost)
            | ReactionEvent reaction -> toFeed (Feed.ReactionReceived reaction)
            | ZapEvent zap -> toFeed (Feed.ZapReceived zap)
            | ProfileEvent (author, profile) -> profileReceived author profile event
            | ContactsEvent (author, contacts) ->
                dispatch (NostrContactsReceived (author, contacts))
                dispatch (NostrListReceived event)
            | RelayListEvent (author, relays) ->
                dispatch (NostrRelayListReceived (author, relays))
                dispatch (NostrListReceived event)
            | MediaServersEvent _ -> dispatch (NostrListReceived event)
            | DeletionEvent (author, eventIds) -> toFeed (Feed.ReactionsDeleted (author, eventIds))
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
                if isCountsSubscription subscriptionId then
                    dispatch (CountsAnswered subscriptionId)
                if isAuthorPageSubscription subscriptionId then
                    dispatch (AuthorSearchEnded subscriptionId)
                if isLookupSubscription subscriptionId then
                    dispatch (LookupEnded subscriptionId)
                if isSearchSubscription subscriptionId then
                    dispatch (WordsSearchEnded subscriptionId)
                if isMessageRelaysSubscription subscriptionId then
                    dispatch (MessageRelaysSearched subscriptionId)
                if isNoteListSubscription subscriptionId then
                    dispatch (NotesLoadEnded subscriptionId)
                if isAccountMetadataSubscription subscriptionId then
                    dispatch (AccountMetadataEnded subscriptionId)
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
        // Made from Assets/nostra.svg. On Linux the window manager shows it; the packages also
        // install the icon for the desktop file, the Windows executable has it, and so does the
        // macOS bundle
        match typeof<MainWindow>.Assembly.GetManifestResourceStream "nostra.png" with
        | null -> ()
        | stream ->
            use stream = stream
            base.Icon <- WindowIcon(stream)

        let init () = App.init()

        let nostrSubscription (model: App.Model) =
            let sub dispatch =
                let wrappedDispatch msg =
                    Dispatcher.UIThread.Post(fun () -> dispatch msg)
                let watcher = App.initializeNostrClient model.Ndk wrappedDispatch
                wrappedDispatch App.StartSession
                watcher
            // The notes on screen, whose counts the app asks for: heard on the UI thread
            let watchedNotes dispatch = WatchedNotes.listen (App.NotesWatched >> dispatch)
            // The relay traffic, read while its panel is open and not paused: the recorder is
            // looked at a few times a second, on the UI thread, and read when it changed
            let relayTraffic dispatch =
                let read = ref -1L
                let readAgain () =
                    if RelayTraffic.version model.Ndk.Traffic <> read.Value then
                        let version, entries = RelayTraffic.read model.Ndk.Traffic
                        read.Value <- version
                        dispatch (App.TrafficMsg (TrafficPanel.Read (version, entries)))
                let timer = DispatcherTimer(Interval = TimeSpan.FromMilliseconds 300.0)
                timer.Tick.Add(fun _ -> readAgain ())
                timer.Start()
                // Not while Elmish starts the subscription
                Dispatcher.UIThread.Post(fun () -> if timer.IsEnabled then readAgain ())
                { new IDisposable with
                    member _.Dispose () = timer.Stop() }
            [ ["nostr"], sub
              ["watched-notes"], watchedNotes
              if TrafficPanel.isReading model.Traffic then
                  ["relay-traffic"], relayTraffic ]

        Elmish.Program.mkProgram init App.update App.view
        |> Elmish.Program.withSubscription nostrSubscription
        |> UICmd.withBatchedHost this
        |> Elmish.Program.run
