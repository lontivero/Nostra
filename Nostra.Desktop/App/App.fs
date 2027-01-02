namespace Nostra.Desktop

open System
open Nostra
open Nostra.Client.Request
open Nostra.Desktop.Domain
open Nostra.Desktop.Infrastructure
open Nostra.Desktop.Store

/// The app: its model, of every part (`Model`, with each account's `Session`), its messages
/// (`Msg`), `init`, and what its parts share: the accounts and their sessions, the pages that
/// open in Home. Each part of the app's update is a module of its own in this folder, with the
/// messages it handles (its `update`): `AppUpdate.update` sends each message to its part.
module App =
    open NostrService
    open global.Elmish

    /// An event the user published: the relays it went to (by relay key) and their answers
    type Delivery = {
        // The account that published it, whose page shows what came of it
        Author: AuthorId
        What: string
        Relays: Set<string>
        Accepted: Set<string>
        Refused: Set<string>
        LastRefusal: string option
    }

    /// A gift wrap of a private message (NIP-17) sent from here, for one member of its room: the
    /// relays it went to (by relay key), those of the member's list of relays for private messages
    type MessageWrap = {
        // The account that sent it
        Account: AuthorId
        Message: string
        Member: string
        Relays: Set<string>
        Refused: Set<string>
        LastRefusal: string option
    }

    /// A private message waiting for the relays its members receive messages on (kind 10050),
    /// asked for as it was sent: it goes to those members once the relays answered
    type PendingMessage = {
        // The account that sends it
        Account: AuthorId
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
        /// The column of Home's that lists them; None: the Articles page of `Account`
        Column: int option
        /// The account it is asked for
        Account: AuthorId option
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

    /// What a feed a column shows asks of the relays: the notes and reposts of whom its author
    /// follows (`subscribeEventsOnly`), metadata first (`subscribeMetadataOnly`, whose EOSE makes
    /// the notes' subscription), for the follow list it was made from
    type FeedLoad = {
        FeedOf: AuthorId
        Follows: AuthorId list
        /// The authors whose notes the relays have sent the feed: those its notes' subscription
        /// asked for, once every relay answered it (EOSE). An author a later follow list drops
        /// leaves it: the feed drops their notes.
        Answered: AuthorId list
        Notes: SubscriptionId option
        Metadata: SubscriptionId option
    }

    module FeedLoad =
        /// The authors a feed asks for the notes of, with since when: those the relays answered
        /// for since `latest`, the newest note it lists, the others since `start`. One `since`
        /// for all missed the older notes of an author just followed, as it missed those of
        /// whom the account follows when its own new note came before its follow list.
        let notesSince (start: DateTime) (latest: DateTime) (load: FeedLoad) : (AuthorId list * DateTime) list =
            let answered = load.Answered |> List.map AuthorId.toHex |> Set.ofList
            let known, added =
                load.FeedOf :: load.Follows
                |> List.distinctBy AuthorId.toHex
                |> List.partition (fun author -> answered.Contains (AuthorId.toHex author))
            [ known, latest; added, start ] |> List.filter (fst >> List.isEmpty >> not)

    /// What a tag feed a column shows asks of the relays: the notes tagged with its set's
    /// hashtags, as they come (see Tag feeds)
    type TagFeedLoad = {
        Feed: FeedOf
        /// The hashtags asked for: the set's when the feed started, asked again when they change
        Hashtags: string list
        Notes: SubscriptionId option
    }

    /// What each account has of its own, live while the app runs, whether a column shows it or
    /// not: its pages of the sidebar and what they ask of the relays
    type Session = {
        Account: AuthorId
        Notifications: Notifications.Model
        Messages: Messages.Model
        Bookmarks: Bookmarks.Model
        // The Articles page: the articles of the authors the account follows (`FollowedArticles`)
        Articles: NoteList.Model
        // The articles the Articles page asked for
        ArticlesLoad: NotesLoad option
        Search: Search.Model
        // What Search looks for on the relays
        Lookup: Lookup option
        // The search of words (NIP-50) whose results Search shows, while the relays answer
        WordsSearch: SubscriptionId option
        // Its Settings: its own tabs (`Settings.AccountSettings`); the app's are `Model.AppSettings`
        Settings: Settings.Model
        // The subscription of the account's gift wraps, and the relays it names: those it
        // receives private messages on (kind 10050), where others send them
        MessagesSubscription: (SubscriptionId * string list) option
        // The authors whose follow list was asked for, by hex: the ones it follows, for its web of trust
        FollowListsAsked: Set<string>
    }

    // Composed model from all feature modules.
    // FuncUI skips a render when the model equals the previous one; by reference, that check is
    // instant, where comparing by value would compare every cached profile picture byte by byte.
    [<ReferenceEquality>]
    type Model = {
        Store: DomainStore                      // Centralized domain state
        Ndk: NdkClient.NdkClient                // Relays, subscriptions, publishing and stored events
        Navigation: Navigation.Model
        // The prompt that unlocks the accounts whose secret keys are saved with a password
        Unlock: Unlock.Model
        Home: Home.Model
        // Each account's session, by the hex of its key
        Sessions: Map<string, Session>
        // The app's settings, the same for every account (`Settings.AppSettings`): the shared
        // relays, the pictures, the spam rules and the applications events open with
        AppSettings: Settings.Model
        Stats: ConnectionStats
        StatusMessage: string
        // What each feed the columns show asks of the relays, by the hex of whose feed it is
        Feeds: Map<string, FeedLoad>
        // What each tag feed a column shows asks of the relays, by `FeedOf.key`
        TagFeeds: Map<string, TagFeedLoad>
        // Published events still waiting for answers, by event id (hex)
        Deliveries: Map<string, Delivery>
        // Notes to fetch together in one subscription, once the requests made close in time are in,
        // each with the relays and the author its code names (`Home.RequestEvents`)
        NotesToFetch: (EventId * string list * AuthorId option) list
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
        // The notes each list of notes of Home's columns asked for, by column: an author's, a
        // hashtag's or a relay's
        NotesLoads: Map<int, NotesLoad>
        // Relays a code pasted in Search named, by the hex of the note's id or the author's
        // public key: the thread or author page that shows it asks them too, as Ndk connects
        // them for it
        RelayHints: Map<string, string list>
        // Each relay's status in the last relay snapshot: a failure is logged when it starts
        RelayStatuses: Map<string, Nostra.Ndk.RelayPool.RelayStatus>
    }

    // Wrap child messages
    type Msg =
        // The messages of an account's pages name the account: each has its own session
        | NavigationMsg of Navigation.Msg
        | UnlockMsg of Unlock.Msg
        | HomeMsg of Home.Msg
        | NotificationsMsg of AuthorId * Notifications.Msg
        | MessagesMsg of AuthorId * Messages.Msg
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
        // Home asked for a private message of an account's to an author: its Messages, which
        // Home opened, shows their room
        | WriteTo of account: AuthorId * AuthorId
        // A message's content sent this: what it opens shows in Home, as from a note card
        | FromMessages of AuthorId * Feed.Msg
        | BookmarksMsg of AuthorId * Bookmarks.Msg
        // A note card of the Bookmarks page sent this: what it opens shows in Home
        | FromBookmarks of AuthorId * Feed.Msg
        | ArticlesMsg of AuthorId * NoteList.Msg
        // A card of the Articles page sent this: what it opens shows in Home
        | FromArticles of AuthorId * Feed.Msg
        | SearchMsg of AuthorId * Search.Msg
        | SettingsMsg of AuthorId * Settings.Msg
        // The app's settings
        | AppSettingsMsg of Settings.Msg
        | StoreMsg of StoreMsg                  // Domain store updates
        | SetStatusMessage of string
        // A relay told the app something, or something went wrong with it: for its page
        | RelayLogged of relay: string * RelayLogEntry
        // Events from NostrService
        | NostrEventReceived of owner: AuthorId option * FeedEvent
        | QueueNoteFetches of (EventId * string list * AuthorId option) list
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
        | FromNotifications of AuthorId * Feed.Msg
        // What a note Search found opens, in Home: a thread, an author's page, a picture...
        | FromSearch of AuthorId * Feed.Msg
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
        // Every relay answered a feed's notes' subscription (`FeedLoad.Answered`)
        | FeedNotesAnswered of subscriptionId: string
        // Ndk is attached: relays connect, and every account's session opens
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
        // An account's Articles page wants the newest articles, or those published until a time
        | ArticlesWanted of AuthorId * until: DateTime option
        // The column of a list of notes was closed
        | NotesClosed of column: int
        // A note a list of notes asked for
        | ListedNoteReceived of SubscriptionId * FeedEvent
        // Every relay answered the list of notes, or some took too long
        | NotesLoadEnded of SubscriptionId
        | ConnectToAllRelays
        // An account's secret key, and how it is saved: encrypted with a password (NIP-49), or
        // as it is. None and None: read only.
        | SetAccountKey of AuthorId * SecretKey option * EncryptedSecretKey option
        // What a key typed in an account's Settings, or a new password for its key, gave, off the
        // UI thread: the key and how it is saved, or why not
        | AccountKeyResolved of AuthorId * Result<SecretKey * EncryptedSecretKey option, string>
        // What a password opened of the locked accounts it was tried on: the unlock prompt's
        // password (None), or one account's in its Settings
        | AccountsUnlocked of fromSettingsOf: AuthorId option * (AuthorId * Result<SecretKey, string>) list
        // An account is to be removed: its columns close, then its session (`AppSessions.closeSession`)
        | RemoveAccount of AuthorId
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
        let home =
            { Home.init () with HomeFeeds = settings.HomeFeeds }
            |> Home.update (Home.FeedMsg (Feed.PicturesChanged settings.Pictures)) |> fst
            |> Home.update (Home.FeedMsg (Feed.ApplicationsChanged config.Applications)) |> fst
            |> Home.update (Home.FeedMsg (Feed.ZapAmountsChanged settings.ZapAmounts)) |> fst
        // The feed of the first account, or the welcome screen without one; the compose box
        // writes as the account it wrote as last
        let home =
            match saved.Accounts with
            | first :: _ ->
                let home = Home.withNewAccount first.PublicKey home
                { home with Compose = { home.Compose with Account = saved.Current } }
            | [] -> home
        { Store = DomainStore.empty
          Ndk = ndk
          Navigation = navigation
          Unlock = Unlock.init (saved.Accounts |> List.exists Account.isLocked)
          Home = home
          Sessions = Map.empty
          AppSettings =
            { Settings.init settings.Pictures config.SharedRelays config.Applications (SpamRulesEditor.init spamRulesFile shippedSpamRules spamRules)
                with CurrentTab = Settings.RelaysTab; ZapAmounts = settings.ZapAmounts }
          Stats = { EventsReceived = 0; EventsStored = 0; RelaysConnected = 0; ActiveSubscriptions = 0 }
          StatusMessage = status
          Feeds = Map.empty
          TagFeeds = Map.empty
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
          MessageRelaysSearches = Map.empty
          PendingMessages = Map.empty
          MessageWraps = Map.empty
          ThreadSubscriptions = Map.empty
          Counts = Counts.empty
          Traffic = TrafficPanel.init ()
          EventInfoSubscription = None
          AuthorSubscriptions = Map.empty
          NotesLoads = Map.empty
          RelayHints = Map.empty
          RelayStatuses = Map.empty },
        Cmd.none

    let init () = initWith (NdkClient.create ()) AccountStore.defaultPath

    /// The account with that key, if it is one of the accounts
    let accountOf (key: AuthorId) (model: Model) = Navigation.account key model.Navigation

    let isAccount (key: AuthorId) (model: Model) = (accountOf key model).IsSome

    /// An account's session, once it is open (`openSession`)
    let sessionOf (account: AuthorId) (model: Model) = model.Sessions |> Map.tryFind (AuthorId.toHex account)

    let withSession (session: Session) (model: Model) =
        { model with Sessions = model.Sessions |> Map.add (AuthorId.toHex session.Account) session }

    /// The model with an account's session changed, if it has one
    let mapSession (account: AuthorId) (change: Session -> Session) (model: Model) =
        match sessionOf account model with
        | Some session -> withSession (change session) model
        | None -> model

    /// The session whose search, lookup or list of articles is this subscription, if any
    let sessionWith (owns: Session -> bool) (model: Model) =
        model.Sessions |> Map.values |> Seq.tryFind owns

    /// The secret key of an account, when the app has it
    let secretOf (account: AuthorId) (model: Model) =
        accountOf account model |> Option.bind _.SecretKey

    /// Writes the settings file, and says when it could not
    let saveSettings (file: string) (saved: SettingsStore.Saved) =
        match SettingsStore.save file saved with
        | Ok () -> Cmd.none
        | Error error ->
            let status = $"The settings could not be saved: {error}"
            eprintfn "%s" status
            Cmd.ofMsg (SetStatusMessage status)

    /// What the settings file holds, as the app has it now
    let savedSettingsOf (model: Model) : SettingsStore.Saved =
        { Pictures = model.AppSettings.Pictures
          ProofOfWork = model.ProofOfWork
          WithoutClientTag = model.WithoutClientTag
          ZapAmounts = model.AppSettings.ZapAmounts
          HomeFeeds = model.Home.HomeFeeds }

    /// The profile Ndk holds for an author. Ndk does not pass on the events it stored when
    /// relays send them again, so known profiles are read from Ndk instead of waited for.
    let storedProfile (author: AuthorId) (model: Model) =
        NdkClient.tryUser author model.Ndk |> Option.bind _.Profile

    let toUserProfile (profile: Domain.Profile) (pictureData: byte[] option) : UserProfile = {
        AuthorId = profile.AuthorId
        Name = profile.Name
        DisplayName = profile.DisplayName
        About = profile.About
        Picture = profile.Picture
        PictureData = pictureData
        Nip05 = profile.Nip05
        Lightning = profile.Lightning
    }

    /// The relays an author writes to, as far as Ndk knows their relay list: where their notes are
    /// Whom the subscriptions that fill the feed's caches are for (quoted notes, profiles, link
    /// cards...): the first account, whose relays they go to besides the app's
    let cacheOwner (model: Model) =
        model.Navigation.Accounts |> List.tryHead |> Option.map _.PublicKey

    let writeRelaysOf (author: AuthorId option) (model: Model) =
        author
        |> Option.bind (fun author -> NdkClient.tryUser author model.Ndk)
        |> Option.map (fun user -> user.Relays |> List.choose (function uri, (ReadWrite | WriteOnly) -> Some uri.OriginalString | _ -> None))
        |> Option.defaultValue []

    /// The relays an author reads from, as far as Ndk knows their relay list: where what is for
    /// them reaches them
    let readRelaysOf (author: AuthorId) (model: Model) =
        NdkClient.tryUser author model.Ndk
        |> Option.map (fun user -> user.Relays |> List.choose (function uri, (ReadWrite | ReadOnly) -> Some uri.OriginalString | _ -> None))
        |> Option.defaultValue []

    /// What a feed message from an account's page of the sidebar opens: in the page's column, or
    /// right of it with `Feed.OpenRight` (after every column when it is not open; see
    /// `Home.PageFeedMsg`)
    let openFrom (account: AuthorId) (page: AppPage) (feedMsg: Feed.Msg) =
        Cmd.ofMsg (HomeMsg (Home.PageFeedMsg (account, page, feedMsg)))

    /// An account's page of the sidebar, in its column of Home's: it opens where `opening` says
    /// from the column of `from`, the account's page it was asked from (after every column when
    /// that is not open), or scrolls into view when it is open
    let showPage (account: AuthorId) (from: AppPage) (opening: Opening) (page: AppPage) (model: Model) =
        let placement =
            match Home.columnOfPage account from model.Home with
            | Some column -> Home.placementOf column opening
            | None -> Home.AtEnd
        Cmd.ofMsg (HomeMsg (Home.OpenPage (account, page, placement)))

    let isConnectedToAnyRelay (model: Model) =
        model.AppSettings.Relays.Relays
        |> List.exists (fun r -> r.Status = RelayConnected)

    /// Remembers the relays a pasted code named for a note or an author, for the page that shows it
    let withHints (key: string) (relays: string list) (model: Model) =
        if relays.IsEmpty then model
        else { model with RelayHints = model.RelayHints |> Map.add key (List.distinct relays) }

    let hintsFor (key: string) (model: Model) =
        model.RelayHints |> Map.tryFind key |> Option.defaultValue []

    /// Notes wanted for the feed's cache, which draws them, and not for the feed: those Ndk holds
    /// go there at once, and `fetch` asks the relays for the others. Those the cache has are not
    /// wanted again.
    let cacheNotes (fetch: NdkClient.NdkClient -> AuthorId option -> EventId list -> unit) (eventIds: EventId list) (model: Model) =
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
            |> fetch model.Ndk (cacheOwner model)
            if held.IsEmpty then Cmd.none
            else
                let notes = held |> List.map (fun event -> toFeedEvent (NdkClient.seenOn event.Id model.Ndk) event)
                Cmd.ofMsg (HomeMsg (Home.FeedMsg (Feed.ThreadNotesReceived notes)))

    /// The account a column of Home's acts as
    let columnAccount (column: int) (model: Model) =
        model.Home.Columns |> List.tryFind (fun shown -> shown.Id = column) |> Option.bind Home.accountOf

    /// A message for every account's Messages page: what one learns of someone's relays, any
    /// of them may be writing to
    let toAllMessages (msg: Messages.Msg) (model: Model) =
        model.Sessions.Values |> Seq.map (fun session -> Cmd.ofMsg (MessagesMsg (session.Account, msg))) |> List.ofSeq |> Cmd.batch
