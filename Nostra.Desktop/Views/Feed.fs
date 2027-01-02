namespace Nostra.Desktop

open Avalonia.Media
open Nostra
open Nostra.Desktop.Infrastructure
open Nostra.Desktop.Store
open Styles

/// The notes the columns show and what the app knows to draw them: the feeds' lists, the caches
/// of notes, profiles and link previews, the accounts the cards act as. Its messages and
/// `update`; a card's row is `FeedRows`, the card `NoteCard`, a feed's column `FeedView`.
module Feed =
    open NoteContent

    /// An account the cards can act as: what its actions, and what the cards mark, need of it.
    /// App makes one for each account (`withAccounts`).
    type AccountView = {
        Key: AuthorId
        Name: string
        Picture: string option
        // Whether it can sign here, which a reply, a repost, a quote and a reaction need, or why
        // not: it has no secret key here, or it is locked
        Signing: Signing
        // What its mute list hides (NIP-51), and the notes and articles it bookmarked
        Mutes: Mutes
        Bookmarked: Set<BookmarkList.Item>
        // Why its mute list and its bookmarks cannot change now, if they cannot: the notes' menus
        // disable their items with the reason
        MuteBlocked: string option
        BookmarksBlocked: string option
        // The authors it follows, by key bytes: a mark on their pictures says so
        Followed: Set<byte[]>
        // Its color, `Colors.accountColorAt` its place in the sidebar: what is done as it is
        // marked with it
        Color: IBrush
    }

    /// Whom a column's cards act as: the column's account, and the cards of its notes set to
    /// another account ("On behalf of"), by the hex of the note's id. None: there is no account.
    type Actor = {
        Account: AuthorId option
        OnBehalfOf: Map<string, AuthorId>
    }

    module Actor =
        let none = { Account = None; OnBehalfOf = Map.empty }

        let ofAccount (account: AuthorId option) = { Account = account; OnBehalfOf = Map.empty }

    /// The notes of a feed: of the authors an account follows, and its own; or, for a tag feed,
    /// those tagged with its hashtags
    type FeedList = {
        // Whose notes it lists, by key bytes: the follows of whose feed it is, and that author
        Authors: Set<byte[]>
        // The hashtags whose notes it lists, lowercase: a tag feed's (`FeedTags`)
        Tags: Set<string>
        // A tag feed's title, which its head shows
        Title: string option
        Events: FeedEvent list
        // Notes that arrived while the feed was scrolled down. Adding them above the notes on
        // screen would make those jump, so they wait until the feed is back at the top.
        HeldEvents: FeedEvent list
        IsAtTop: bool
        // Each increment scrolls the feed to the top
        ScrollToTopRequests: int
    }

    module FeedList =
        let empty (feed: FeedOf) =
            let authors =
                match feed with
                | Follows author -> Set.singleton (AuthorId.toBytes author)
                | Tagged _ -> Set.empty
            { Authors = authors; Tags = Set.empty; Title = None; Events = []; HeldEvents = []; IsAtTop = true; ScrollToTopRequests = 0 }

    type Model = {
        // The feeds Home's columns show, by the hex of whose feed each is (Home sets them:
        // `withFeeds`). A feed whose column closes drops its notes; the cache keeps them, for the
        // other columns that draw them.
        Lists: Map<string, FeedList>
        // The notes loaded, by their id; and each article by its address too (`addressKey`), in
        // the newest of its versions loaded (`withCached`): what an naddr names
        EventCache: Map<byte[], FeedEvent>
        // Notes asked for because shown notes quote them, by `quoteKey`: a note by its id, an
        // article quoted by its address by its address. Each is asked for once, and is drawn
        // inside the notes that quote it, not in the feed. The number is how deep it is drawn:
        // 1 for a note quoted by a shown note, 2 for a note quoted by a quoted note, up to
        // `maxQuoteDepth`; 0 for the note a shown repost shares, which its card draws as its own.
        QuotedNotes: Map<byte[], int>
        ProfileCache: Map<byte[], UserProfile>
        // Authors whose profiles were asked for because they wrote a note or a note mentions
        // them. Each is asked for once, not once by each of their notes.
        RequestedProfiles: Set<byte[]>
        UrlPreviewCache: Map<string, UrlPreview>
        // The note whose details are shown, in place of the feed or the thread
        EventInfo: FeedEvent option
        // What others did with each note, by note id bytes: replies, reposts, reactions, zaps
        Interactions: Map<byte[], NoteInteractions>
        // Which pictures are shown, and kept on disk: Settings > Content's, which App sets
        Pictures: PictureSettings
        // What every event's menu opens it with ("Open with"): Settings > Content's, which App sets
        Applications: ExternalApp list
        // The amounts a zap button offers, in sats: App settings > Zaps', which App sets
        ZapAmounts: int64 list
        // The reactions held, by id bytes: the note each is for, to take it out of Interactions
        // when its author deletes it
        ReactionsById: Map<byte[], Reaction>
        // The events their authors asked to delete (NIP-09), by id bytes, with who asked: a
        // reaction among them that arrives later does not count either
        DeletedReactions: Map<byte[], AuthorId>
        // The accounts, in the order the sidebar lists them, which cards act as: App sets them
        // (`withAccounts`)
        Accounts: AccountView list
        // Whom the cards drawn act as. The feed itself acts as no one (`Actor.none`): each column
        // draws its pages with a copy acting as its account (`actingAs`), whose cards' messages
        // name the account they act as.
        Acting: Actor
        // What a click on a link waits for (`quoteKey`), and when it was clicked: it opens as it
        // arrives, unless that took longer than `linkWait`
        LinkOpening: (byte[] * System.DateTime) option
    }

    type Msg =
        | EventReceived of FeedEvent
        | ProfileUpdated of byte[] * UserProfile
        // Notes for a thread: kept and counted, but not shown in the feed
        | ThreadNotesReceived of FeedEvent list
        | RepostReceived of NoteRepost
        | ReactionReceived of Reaction
        | ZapReceived of Zap
        // The authors a feed lists, by whose feed it is: the accounts it follows, from its
        // follow list (App sets them as it starts the feed)
        | FeedAuthors of feedOf: AuthorId * AuthorId list
        // The hashtags a tag feed lists the notes of, and its title (App sets them as it starts
        // the feed, and again when its set changes)
        | FeedTags of feed: FeedOf * title: string * hashtags: string list
        // What the message opens goes in a new column right of the column it came from (a
        // middle click, "Open right"), not in place of what that column shows (`Opening`).
        // Home reads it (`ColumnFeedMsg`); the feed does with it what it does with the message.
        | OpenRight of Msg
        // A click on a note's card, or "Open here" and "Open right" in its menu: its thread
        | ViewThread of FeedEvent
        // Also a click on a profile picture
        | ViewAuthor of AuthorId
        | ViewEventInfo of FeedEvent
        // "Info" on an event the app has to find first: a profile, a list, a reaction, a zap...
        | InspectEvent of EventId
        // A list an author published, shown as it reads: their follows, relays or media servers
        | ViewList of FeedEvent
        // "Info" on a list the app has to find first, from an author's Events: shown as it reads
        | ShowList of EventId
        // A click on a picture of a note: its pictures, and the one clicked
        | ViewImage of urls: string list * url: string
        // A click on a video of a note
        | ViewVideo of string
        // A click on a hashtag in a note
        | ViewHashtag of string
        // A list of notes is wanted: an author's, from their page in Settings > Account
        | ViewNotes of NoteSource
        // A click on a relay: its page is wanted
        | ViewRelay of string
        // A click on a mention in a note: its author, and the relays the mention names
        | ViewMention of AuthorId * relays: string list
        | CloseEventInfo
        // The relays the shown note came from, as Ndk knows them
        | EventInfoRelaysSeen of EventId * string list
        // URL preview
        | UrlPreviewReceivedFull of url: string * preview: UrlPreview
        // Scrolling of a feed, by whose feed it is
        | AtTopChanged of feed: FeedOf * atTop: bool
        | ShowNewNotes of feed: FeedOf
        // Note actions, each with the account it is done as: the card's (`FeedRow.Acting`)
        | ReplyRequested of AuthorId * FeedEvent
        | RepostRequested of AuthorId * FeedEvent
        | QuoteRequested of AuthorId * FeedEvent
        // An article of the account's: the compose box opens to edit it
        | EditRequested of AuthorId * FeedEvent
        // A link to what a NIP-19 code names (`Markdown.NostrLink`): the pointer came over it, so
        // what it names is asked for; or it was clicked, so it opens
        | LinkHovered of Content.ContentPart
        | LinkOpened of Content.ContentPart
        // What the compose box quotes (`quoteKey`'s parts: notes, articles by their address), for
        // their short cards
        | QuotesWanted of Content.ContentPart list
        // Links the compose box's preview shows as cards (see previewUrlsOf)
        | PreviewsWanted of string list
        // Settings > Content changed
        | PicturesChanged of PictureSettings
        // Settings > Content's applications changed
        | ApplicationsChanged of ExternalApp list
        // App settings > Zaps' amounts changed
        | ZapAmountsChanged of int64 list
        // The profiles of these authors are wanted, as for a note's author: once each
        | ProfilesWanted of AuthorId list
        // Their author asked to delete these events (NIP-09): the reactions among them stop counting
        | ReactionsDeleted of AuthorId * EventId list
        // The react button: a reaction to a note, "+", "-" or an emoji, or a custom emoji's
        // :shortcode: with its picture (NIP-30). The account's own emoji again takes its reaction
        // back; another replaces it.
        | ReactRequested of AuthorId * FeedEvent * content: string * emojiPicture: string option
        // "Remove" in the react button's picker: the account's reaction is taken back
        | UnreactRequested of AuthorId * FeedEvent
        // "Bookmark" or "Remove bookmark" in a note's menu
        | BookmarkRequested of AuthorId * FeedEvent * bookmarked: bool
        // "Mute author" or "Mute thread" in a note's menu: they are added to the mute list
        | MuteRequested of AuthorId * MuteList.Item
        // An amount in a zap button's picker, a note's or an author page's: the account zaps
        // the payee, paid where their profile says (`UserProfile.Lightning`), privately or not
        | ZapRequested of AuthorId * ZapTarget * lightning: string * sats: int64 * Nostra.Zap.Privacy
        // "On behalf of" in a note's menu: its card acts as that account in its column, until
        // set back to the column's (None). Home keeps it, by column (`Column.OnBehalfOf`).
        | ActAs of FeedEvent * AuthorId option

    /// The message that opens what `msg` opens where `opening` says: in place of what its column
    /// shows, or right of it (`OpenRight`)
    let placed (opening: Opening) (msg: Msg) =
        match opening with
        | Here -> msg
        | Right -> OpenRight msg

    type ExternalMsg =
        | NoOp
        | RequestProfile of AuthorId
        // Notes by their id, each with the relays and the author its code names (an nevent's;
        // none for a note1): they may be there only
        | RequestEvents of (EventId * string list * AuthorId option) list
        // Articles notes quote by their address (an naddr): their author, "d" tag and the relays
        // the naddr names
        | RequestArticles of (AuthorId * string * string list) list
        | RequestUrlPreview of string
        // A reply is to be written as the account: the compose box opens for it
        | StartReply of AuthorId * FeedEvent
        | RequestRepost of AuthorId * FeedEvent
        // An article of the account's is to be edited: App reads it as published, for the compose box
        | RequestEdit of AuthorId * FeedEvent
        // A note is to be quoted in a new note of the account: the compose box opens with it
        | StartQuote of AuthorId * FeedEvent
        // A note was clicked: it is shown alone, with its replies
        | OpenThread of FeedEvent
        // A note or an article a click on a link waited for arrived: App opens its thread over
        // the page shown then (`openInHome`)
        | OpenLinked of FeedEvent
        // "View Author": the author's page is shown in place of the feed. A mention can name
        // relays where to look for them (an nprofile's)
        | OpenAuthor of AuthorId * relays: string list
        // A note's info is shown: the relays it came from are wanted
        | EventInfoShown of FeedEvent
        // The info of an event is wanted, which App finds among those Ndk holds
        | InspectWanted of EventId
        // A list is to be shown as it reads, on a page of its own
        | OpenList of FeedEvent
        // A list is to be shown as it reads, which App finds among the events Ndk holds
        | ListWanted of EventId
        // The note's info was closed: they are not wanted anymore
        | EventInfoClosed
        // A picture of a note is to be shown larger, with the note's other pictures
        | OpenImages of urls: string list * index: int
        // A video of a note is to be played
        | OpenVideo of string
        // The notes tagged with a hashtag are to be listed
        | OpenHashtag of string
        // A list of notes is to be shown: an author's, or a hashtag's
        | OpenNotes of NoteSource
        // A relay's page is to be shown: its information (NIP-11)
        | OpenRelay of string
        // A reaction of the account to a note is to be published, once its earlier ones to it,
        // which it replaces, are deleted
        | React of AuthorId * FeedEvent * content: string * emojiPicture: string option * replacing: Reaction list
        // The account's reactions to a note are to be deleted (NIP-09)
        | Unreact of AuthorId * Reaction list
        // The account bookmarks a note (true) or takes its bookmark away: its bookmarks change
        | BookmarkChanged of AuthorId * BookmarkList.Item * bookmarked: bool
        // The account mutes an author or a thread: its mute list changes
        | MuteWanted of AuthorId * MuteList.Item
        // The account zaps a note or a profile: App asks the payee's Lightning server for the
        // invoice, which the zap dialog shows
        | Zap of AuthorId * ZapTarget * lightning: string * sats: int64 * Nostra.Zap.Privacy
        // A card is to act as another account in its column, or as the column's again (None)
        | ActingChanged of FeedEvent * AuthorId option
        | Batch of ExternalMsg list

    let init () = {
        Lists = Map.empty
        EventCache = Map.empty
        QuotedNotes = Map.empty
        ProfileCache = Map.empty
        RequestedProfiles = Set.empty
        UrlPreviewCache = Map.empty
        EventInfo = None
        Interactions = Map.empty
        Pictures = PictureSettings.defaults
        Applications = []
        ZapAmounts = ZapAmounts.defaults
        ReactionsById = Map.empty
        DeletedReactions = Map.empty
        Accounts = []
        Acting = Actor.none
        LinkOpening = None
    }

    /// An account the cards can act as, by its key
    let accountView (account: AuthorId) (model: Model) =
        let key = AuthorId.toBytes account
        model.Accounts |> List.tryFind (fun view -> AuthorId.toBytes view.Key = key)

    /// The color of an account of these (`AccountView.Color`), or one from its key
    let colorIn (accounts: AccountView list) (account: AuthorId) =
        let key = AuthorId.toBytes account
        accounts
        |> List.tryFind (fun view -> AuthorId.toBytes view.Key = key)
        |> Option.map _.Color
        |> Option.defaultWith (fun () -> Colors.accountColor key)

    /// The account the cards drawn act as, unless their menu set another (`Actor.OnBehalfOf`)
    let acting (model: Model) =
        model.Acting.Account |> Option.bind (fun account -> accountView account model)

    /// The account a note's card acts as: the one its menu set ("On behalf of"), else the column's
    let actingFor (note: FeedEvent) (model: Model) =
        match model.Acting.OnBehalfOf |> Map.tryFind (EventId.toHex note.Id) with
        | Some account -> accountView account model |> Option.orElse (acting model)
        | None -> acting model

    /// The feed as a column draws it: its cards act as `actor`
    let actingAs (actor: Actor) (model: Model) =
        if obj.ReferenceEquals(actor, model.Acting) then model else { model with Acting = actor }

    /// What the account the cards act as mutes (NIP-51): nothing without an account
    let mutes (model: Model) =
        acting model |> Option.map _.Mutes |> Option.defaultValue Mutes.none

    /// Whether the account the cards act as can sign here, or why not
    let signing (model: Model) =
        acting model |> Option.map _.Signing |> Option.defaultValue Signing.NoKey

    /// Whether an account can sign here, or why not
    let signingAs (account: AuthorId) (model: Model) =
        accountView account model |> Option.map _.Signing |> Option.defaultValue Signing.NoKey

    /// Whether the account the cards act as has its secret key here
    let canPublish (model: Model) =
        signing model |> Signing.isReady

    /// Whether an account has its secret key here
    let canPublishAs (account: AuthorId) (model: Model) =
        signingAs account model |> Signing.isReady

    /// Whether an account can edit it: it is an article of its own (NIP-23), which a new version
    /// replaces. A note cannot be changed once published.
    let acceptsEdit (account: AuthorId) (event: FeedEvent) =
        event.Article.IsSome && AuthorId.equals event.Author account

    /// The feed with what the account the cards act as mutes, but an author: their own list of
    /// notes shows their notes
    let exceptMuted (author: AuthorId) (model: Model) =
        match acting model with
        | Some view ->
            let key = AuthorId.toBytes view.Key
            let view = { view with Mutes = Mutes.except author view.Mutes }
            { model with Accounts = model.Accounts |> List.map (fun other -> if AuthorId.toBytes other.Key = key then view else other) }
        | None -> model

    // Adds a note to a list sorted newest first, replacing an earlier copy of it
    let private insertNote (event: FeedEvent) (events: FeedEvent list) =
        let eventBytes = EventId.toBytes event.Id
        event :: (events |> List.filter (fun e -> EventId.toBytes e.Id <> eventBytes))
        |> List.sortByDescending _.CreatedAt

    let private showHeldNotes (list: FeedList) =
        { list with
            Events = list.HeldEvents @ list.Events |> List.sortByDescending _.CreatedAt
            HeldEvents = [] }

    /// The feed with whose feed's list changed, if it is open
    let private withList (feed: FeedOf) (change: FeedList -> FeedList) (model: Model) =
        let key = FeedOf.key feed
        match model.Lists |> Map.tryFind key with
        | Some list -> { model with Lists = model.Lists |> Map.add key (change list) }
        | None -> model

    /// The feeds the columns show, by whose feed each is: a feed opened starts empty (App fills
    /// it), one closed drops its notes. The same model when nothing changed.
    let withFeeds (feeds: FeedOf list) (model: Model) =
        let keys = feeds |> List.map FeedOf.key |> Set.ofList
        let current = model.Lists |> Map.keys |> Set.ofSeq
        if keys = current then model
        else
            let lists =
                feeds
                |> List.distinctBy FeedOf.key
                |> List.map (fun feed ->
                    let key = FeedOf.key feed
                    key, model.Lists |> Map.tryFind key |> Option.defaultWith (fun () -> FeedList.empty feed))
                |> Map.ofList
            { model with Lists = lists }

    /// The notes a feed lists, newest first, and those held while it is scrolled down
    let feedList (feed: FeedOf) (model: Model) = model.Lists |> Map.tryFind (FeedOf.key feed)

    /// Whether a note is one a feed lists: a note or a repost by an author it lists, or a note
    /// tagged with one of its hashtags
    let private listsNote (list: FeedList) (event: FeedEvent) =
        list.Authors.Contains (AuthorId.toBytes event.Author)
        || (not list.Tags.IsEmpty && event.Hashtags |> List.exists (fun tag -> InterestSet.hashtag tag |> Option.exists list.Tags.Contains))

    /// Whether a feed a column shows lists an author's notes
    let listsAuthor (author: AuthorId) (model: Model) =
        model.Lists |> Map.exists (fun _ list -> list.Authors.Contains (AuthorId.toBytes author))

    let private batch (msgs: ExternalMsg list) =
        match msgs with
        | [] -> NoOp
        | [ single ] -> single
        | many -> Batch many

    // Asks once for the profiles of these authors, unless they are loaded
    let private askProfiles (authors: AuthorId list) (model: Model) =
        let wanted =
            authors
            |> List.distinctBy NostrService.authorIdToBytes
            |> List.filter (fun author ->
                let key = NostrService.authorIdToBytes author
                not (model.ProfileCache.ContainsKey key || model.RequestedProfiles.Contains key))
        { model with
            RequestedProfiles =
                wanted |> List.fold (fun requested author -> Set.add (NostrService.authorIdToBytes author) requested) model.RequestedProfiles },
        wanted |> List.map RequestProfile

    /// How deep quotes are drawn in full: a quoted note, and the notes it quotes. The notes one
    /// level deeper are drawn as a short card, with their author and first lines.
    let maxQuoteDepth = 2

    /// The note a repost (kind 6) shares, when `events` hold it. A repost's card draws it as its
    /// own (`noteCard`): its content, its buttons and its menu are the note's.
    let repostedNote (events: Map<byte[], FeedEvent>) (event: FeedEvent) =
        if not (Repost.isKind event.Kind) then None
        else
            match contentParts event.Content with
            | [ Content.EventPart (reposted, _, _) ] -> events |> Map.tryFind (EventId.toBytes reposted)
            | _ -> None

    /// How much deeper than an event the notes it quotes are drawn: one level, except the note a
    /// repost shares, which its card draws as its own, at the repost's depth
    let private quotesBelow (event: FeedEvent) = if Repost.isKind event.Kind then 0 else 1

    /// Whether a quote is asked for, to draw it: a note by its id, an article by its address. An
    /// naddr of another kind (a list, a live event...) names what no card draws: its short card
    /// says what it is.
    let private drawsQuote (part: Content.ContentPart) =
        match part with
        | Content.EventPart _ -> true
        | Content.AddressPart (kind, _, _, _) -> kind = Kind.Article
        | _ -> false

    /// Asks once for what `parts` quote that the cache does not hold, to draw at `depth`: notes
    /// by their id, articles by their address. Recorded in QuotedNotes, which keeps them out of
    /// the feed.
    let private wantQuotes (depth: int) (parts: Content.ContentPart list) (model: Model) =
        let wanted =
            parts
            |> List.filter drawsQuote
            |> List.choose (fun part -> quoteKey part |> Option.map (fun key -> key, part))
            |> List.distinctBy (fst >> System.Convert.ToHexString)
            |> List.filter (fun (key, _) -> not (model.EventCache.ContainsKey key || model.QuotedNotes.ContainsKey key))
        let notes = wanted |> List.choose (function _, Content.EventPart (eventId, relays, author) -> Some (eventId, relays, author) | _ -> None)
        let articles =
            wanted |> List.choose (function _, Content.AddressPart (_, author, identifier, relays) -> Some (author, identifier, relays) | _ -> None)
        { model with QuotedNotes = wanted |> List.fold (fun quoted (key, _) -> Map.add key depth quoted) model.QuotedNotes },
        [ if not notes.IsEmpty then RequestEvents notes
          if not articles.IsEmpty then RequestArticles articles ]

    /// Asks for what a note shows, each the first time it is seen unless already loaded: the
    /// names of its author and of the people it mentions, previews of its links, and the notes
    /// it quotes, to draw at `quoteDepth`, down to the short cards below maxQuoteDepth. None asks
    /// for no quotes. Notes asked for as quotes are not shown in the feed.
    let private askForWhatItShows (quoteDepth: int option) (event: FeedEvent) (model: Model) =
        let parts = contentParts event.Content
        let model, quoteRequests =
            match quoteDepth with
            | Some depth when depth <= maxQuoteDepth + 1 -> wantQuotes depth parts model
            | _ -> model, []
        let newPreviewUrls =
            previewCardUrls parts
            |> List.filter (fun url -> not (model.UrlPreviewCache.ContainsKey url))
        let model, profileRequests =
            askProfiles
                (event.Author :: (parts |> List.choose (function Content.MentionPart (author, _) -> Some author | _ -> None)))
                { model with
                    UrlPreviewCache = newPreviewUrls |> List.fold (fun cache url -> Map.add url PreviewPending cache) model.UrlPreviewCache }
        model,
        profileRequests
        @ [ for url in newPreviewUrls -> RequestUrlPreview url ]
        @ quoteRequests

    /// The cache with a note, by its id; and an article by its address too (`addressKey`), where
    /// the newest of its versions stays, the one an naddr names: of two in the same second, the
    /// lower id, as NIP-01 says
    let private withCached (note: FeedEvent) (cache: Map<byte[], FeedEvent>) =
        let cache = cache |> Map.add (EventId.toBytes note.Id) note
        match FeedEvent.address note with
        | None -> cache
        | Some address ->
            let key = addressKey address
            let isNewer (newest: FeedEvent) =
                note.CreatedAt > newest.CreatedAt
                || (note.CreatedAt = newest.CreatedAt && EventId.toHex note.Id <= EventId.toHex newest.Id)
            match cache |> Map.tryFind key with
            | Some newest when not (isNewer newest) -> cache
            | _ -> cache |> Map.add key note

    // A note as the cache keeps it: with its author's name, and the relays of an earlier copy
    let private toCache (event: FeedEvent) (model: Model) =
        let authorName =
            model.ProfileCache
            |> Map.tryFind (NostrService.authorIdToBytes event.Author)
            |> Option.bind (fun p -> p.DisplayName |> Option.orElse p.Name)
        let relays =
            match model.EventCache |> Map.tryFind (EventId.toBytes event.Id) with
            | Some existing -> (existing.Relays @ event.Relays) |> List.distinct
            | None -> event.Relays
        { event with AuthorName = authorName; Relays = relays }

    // A reply counts for the note it replies to, and a comment on an article for every version of it
    let private countReply (event: FeedEvent) (interactions: Map<byte[], NoteInteractions>) =
        NoteInteractions.addReply event interactions

    /// What a bookmark of it saves (NIP-51): an article in all its versions, by its address, or a
    /// note, by its id
    let bookmarkItem (event: FeedEvent) =
        match event.Article with
        | Some article -> BookmarkList.article event.Author article.Identifier
        | None -> BookmarkList.note event.Id

    // How long a click on a link waits for what it names
    let private linkWait = System.TimeSpan.FromSeconds 20.0

    /// What opens now that a note is cached, when a click on a link waits for it (`LinkOpening`):
    /// its thread, in the newest version the cache holds
    let private openedOnArrival (note: FeedEvent) (model: Model) =
        let keys = EventId.toBytes note.Id :: (FeedEvent.address note |> Option.map addressKey |> Option.toList)
        match model.LinkOpening with
        | Some (key, clickedAt) when keys |> List.exists ((=) key) ->
            let opened = model.EventCache |> Map.tryFind key |> Option.defaultValue note
            { model with LinkOpening = None },
            (if System.DateTime.UtcNow - clickedAt <= linkWait then [ OpenLinked opened ] else [])
        | _ -> model, []

    /// The note a repost holds in its content (NIP-18), cached as if a relay had sent it, when the
    /// cache lacks it: the repost's card then needs no relay. A kind 6 holds its note as a rule,
    /// and some notes are on no relay the app asks: a post a bridge brought from the fediverse is
    /// on the bridge's relays. `quoteDepth` is where the repost's quotes are drawn, so its note.
    let private withHeldNote (quoteDepth: int option) (repost: FeedEvent) (model: Model) =
        if not (Repost.isKind repost.Kind) || (repostedNote model.EventCache repost).IsSome then model, []
        else
            match NostrService.heldByRepost repost with
            | None -> model, []
            | Some note ->
                let key = EventId.toBytes note.Id
                let cached = toCache note model
                // Recorded as a quote, as asking for it would have: it stays out of the feed
                let quoted =
                    match quoteDepth with
                    | Some depth when depth <= maxQuoteDepth + 1 && not (model.QuotedNotes.ContainsKey key) ->
                        model.QuotedNotes |> Map.add key depth
                    | _ -> model.QuotedNotes
                let model, requests =
                    askForWhatItShows (quoteDepth |> Option.map (fun depth -> depth + quotesBelow note)) cached
                        { model with
                            EventCache = model.EventCache |> withCached cached
                            QuotedNotes = quoted
                            Interactions = countReply note model.Interactions }
                let model, opened = openedOnArrival cached model
                model, requests @ opened

    let rec update (msg: Msg) (model: Model) : Model * ExternalMsg =
        match msg with
        | OpenRight msg -> update msg model
        | EventReceived event ->
            let eventBytes = EventId.toBytes event.Id
            let eventWithAuthor = toCache event model

            // Replies and quoted notes are not shown, only cached for the notes that quote them.
            // Each feed lists the notes of its authors (whom its account follows, and itself): a
            // note already shown is updated in place, others are held while the feed is scrolled
            // down, and shown once it is back at the top. Without a feed that lists it, a note is
            // only cached.
            // Quoted by its id, or an article by its address
            let quotedAt =
                model.QuotedNotes
                |> Map.tryFind eventBytes
                |> Option.orElse (FeedEvent.address event |> Option.bind (fun address -> model.QuotedNotes |> Map.tryFind (addressKey address)))
            let isNote = event.ReplyTo.IsNone && event.ReplyToAddress.IsNone && quotedAt.IsNone
            let lists =
                model.Lists
                |> Map.map (fun _ list ->
                    let isShown = list.Events |> List.exists (fun e -> EventId.toBytes e.Id = eventBytes)
                    let isFeedNote = isNote && listsNote list event
                    if isShown || (isFeedNote && list.IsAtTop) then { list with Events = insertNote eventWithAuthor list.Events }
                    elif isFeedNote then { list with HeldEvents = insertNote eventWithAuthor list.HeldEvents }
                    else list)
            let isFeedNote = isNote && model.Lists |> Map.exists (fun _ list -> listsNote list event)

            // The notes a feed note quotes are asked for the first time it is seen, and so are
            // the notes a quoted note quotes, to be drawn one level deeper (a repost's note, at
            // the repost's level)
            let quoteDepth =
                (if isFeedNote then Some 0 else quotedAt)
                |> Option.map (fun depth -> depth + quotesBelow event)
            // A repost's note, when it holds it: cached first, so it is not asked for
            let model, held = withHeldNote quoteDepth eventWithAuthor model
            let model, requests =
                askForWhatItShows quoteDepth eventWithAuthor
                    { model with
                        Lists = lists
                        EventCache = model.EventCache |> withCached eventWithAuthor
                        Interactions = countReply event model.Interactions }
            let model, opened = openedOnArrival eventWithAuthor model
            model, batch (held @ requests @ opened)

        | ThreadNotesReceived notes ->
            notes
            |> List.fold (fun (model, requests) note ->
                let cached = toCache note model
                let model, held = withHeldNote (Some (quotesBelow note)) cached model
                let model, more =
                    askForWhatItShows (Some (quotesBelow note)) cached
                        { model with
                            EventCache = model.EventCache |> withCached cached
                            Interactions = countReply note model.Interactions }
                let model, opened = openedOnArrival cached model
                model, requests @ held @ more @ opened) (model, [])
            |> fun (model, requests) -> model, batch requests

        | RepostReceived repost ->
            let model, requests = askProfiles [ repost.Author ] model
            { model with Interactions = model.Interactions |> NoteInteractions.addRepost repost }, batch requests

        | ReactionReceived reaction ->
            match model.DeletedReactions |> Map.tryFind (EventId.toBytes reaction.Id) with
            // Its deletion came first: relays send events in any order
            | Some deletedBy when AuthorId.equals deletedBy reaction.Author -> model, NoOp
            | _ ->
                let model, requests = askProfiles [ reaction.Author ] model
                { model with
                    Interactions = model.Interactions |> NoteInteractions.addReaction reaction
                    ReactionsById = model.ReactionsById |> Map.add (EventId.toBytes reaction.Id) reaction },
                batch requests

        // Only an event's author can delete it
        | ReactionsDeleted (author, eventIds) ->
            let deleted =
                eventIds
                |> List.fold (fun (model: Model) eventId ->
                    let key = EventId.toBytes eventId
                    let model = { model with DeletedReactions = model.DeletedReactions |> Map.add key author }
                    match model.ReactionsById |> Map.tryFind key with
                    | Some reaction when AuthorId.equals reaction.Author author ->
                        { model with
                            Interactions = model.Interactions |> NoteInteractions.removeReaction reaction
                            ReactionsById = model.ReactionsById |> Map.remove key }
                    | _ -> model) model
            deleted, NoOp

        | ZapReceived zap ->
            let model, requests = askProfiles (Option.toList zap.Sender) model
            { model with Interactions = model.Interactions |> NoteInteractions.addZap zap }, batch requests

        | ProfileUpdated (authorBytes, profile) ->
            let authorHex = NostrService.formatAuthorId profile.AuthorId
            // Preserve existing PictureData if the incoming profile doesn't have any
            let existingPictureData =
                model.ProfileCache
                |> Map.tryFind authorBytes
                |> Option.bind (fun p -> p.PictureData)
            let profileWithData =
                match profile.PictureData, existingPictureData with
                | None, Some existingBytes -> { profile with PictureData = Some existingBytes }
                | _ -> profile
            printfn "[TRACE-FEED] ProfileUpdated %s: PictureData=%s, Picture=%s"
                (authorHex.[..15])
                (if profileWithData.PictureData.IsSome then $"{profileWithData.PictureData.Value.Length} bytes" else "None")
                (if profileWithData.Picture.IsSome then "yes" else "no")
            let updatedCache = model.ProfileCache |> Map.add authorBytes profileWithData
            let withAuthorName =
                List.map (fun (e: FeedEvent) ->
                    if NostrService.authorIdToBytes e.Author = authorBytes then
                        { e with AuthorName = profile.DisplayName |> Option.orElse profile.Name }
                    else e)
            { model with
                ProfileCache = updatedCache
                Lists = model.Lists |> Map.map (fun _ list -> { list with Events = withAuthorName list.Events; HeldEvents = withAuthorName list.HeldEvents }) }, NoOp

        // Its notes of authors it no longer lists go; those of the authors it lists now come as
        // App sends them
        | FeedAuthors (feedOf, authors) ->
            let listed = (feedOf :: authors) |> List.map AuthorId.toBytes |> Set.ofList
            let keep (events: FeedEvent list) = events |> List.filter (fun event -> listed.Contains (AuthorId.toBytes event.Author))
            withList (Follows feedOf) (fun list -> { list with Authors = listed; Events = keep list.Events; HeldEvents = keep list.HeldEvents }) model, NoOp

        // A tag feed's notes of hashtags it no longer lists go; those of its hashtags now come
        // as App sends them
        | FeedTags (feed, title, hashtags) ->
            withList feed (fun list ->
                let list = { list with Tags = Set.ofList hashtags; Title = Some title }
                let keep (events: FeedEvent list) = events |> List.filter (listsNote list)
                { list with Events = keep list.Events; HeldEvents = keep list.HeldEvents }) model, NoOp

        // A note's info stays: it is a column of its own, beside the thread
        | ViewThread event ->
            model, OpenThread event

        | ViewAuthor author ->
            model, OpenAuthor (author, [])

        // Asked for as the pointer comes over the link, with the profile of whom it names: a
        // click then opens it at once, and its tip says what it is
        | LinkHovered target ->
            let authors =
                match target with
                | Content.MentionPart (author, _) | Content.EventPart (_, _, Some author) | Content.AddressPart (_, author, _, _) -> [ author ]
                | _ -> []
            let model, quoteRequests = wantQuotes (maxQuoteDepth + 1) [ target ] model
            let model, profileRequests = askProfiles authors model
            model, batch (profileRequests @ quoteRequests)

        // A profile opens its page, as a mention does, and so does an event no card draws (a
        // relay list, a live event...) open its author's. A note or an article opens its thread,
        // at once when loaded, else as it arrives.
        | LinkOpened target ->
            match target with
            | Content.MentionPart (author, relays) -> model, OpenAuthor (author, relays)
            | Content.AddressPart (kind, author, _, relays) when kind <> Kind.Article -> model, OpenAuthor (author, relays)
            | _ ->
                match quoteKey target with
                | None -> model, NoOp
                | Some key ->
                    match model.EventCache |> Map.tryFind key with
                    | Some note -> { model with LinkOpening = None }, OpenThread note
                    | None ->
                        let model, requests = wantQuotes (maxQuoteDepth + 1) [ target ] model
                        { model with LinkOpening = Some (key, System.DateTime.UtcNow) }, batch requests

        | ViewMention (author, relays) ->
            model, OpenAuthor (author, relays)

        | InspectEvent eventId ->
            model, InspectWanted eventId

        | ViewEventInfo event ->
            { model with EventInfo = Some event }, EventInfoShown event

        | ViewImage (urls, url) ->
            model, OpenImages (urls, urls |> List.tryFindIndex ((=) url) |> Option.defaultValue 0)

        | ViewVideo url ->
            model, OpenVideo url

        | ViewRelay relay ->
            model, OpenRelay relay

        | ViewHashtag tag ->
            model, OpenHashtag tag

        | ViewNotes source ->
            model, OpenNotes source

        | ViewList event ->
            model, OpenList event

        | ShowList eventId ->
            model, ListWanted eventId

        | EventInfoRelaysSeen (eventId, relays) ->
            match model.EventInfo with
            | Some event when EventId.toBytes event.Id = EventId.toBytes eventId ->
                let relays =
                    event.Relays @ relays
                    |> List.filter (System.String.IsNullOrWhiteSpace >> not)
                    |> List.distinct
                    |> List.sort
                { model with EventInfo = Some { event with Relays = relays } }, NoOp
            | _ -> model, NoOp

        | CloseEventInfo ->
            { model with EventInfo = None }, EventInfoClosed

        | UrlPreviewReceivedFull (url, preview) ->
            let updatedCache = model.UrlPreviewCache |> Map.add url preview
            { model with UrlPreviewCache = updatedCache }, NoOp

        | AtTopChanged (feed, true) ->
            withList feed (fun list -> showHeldNotes { list with IsAtTop = true }) model, NoOp

        | AtTopChanged (feed, false) ->
            withList feed (fun list -> { list with IsAtTop = false }) model, NoOp

        | ShowNewNotes feed ->
            // Shown at once; the scroll to the top that comes with them keeps them in view
            withList feed (fun list -> showHeldNotes { list with IsAtTop = true; ScrollToTopRequests = list.ScrollToTopRequests + 1 }) model, NoOp

        // Replies, reposts and quotes are signed with the account's secret key: their buttons
        // are disabled without it
        | ReplyRequested (account, event) ->
            if canPublishAs account model then model, StartReply (account, event) else model, NoOp

        // Asked for once, as quoted notes, which keeps them out of the feed. Drawn as short cards,
        // so the notes they quote are not asked for.
        | QuotesWanted parts ->
            let model, requests = wantQuotes (maxQuoteDepth + 1) parts model
            model, batch requests

        // Asked for once, as for a note that arrives
        | PreviewsWanted urls ->
            let wanted = urls |> List.distinct |> List.filter (fun url -> not (model.UrlPreviewCache.ContainsKey url))
            if wanted.IsEmpty then model, NoOp
            else
                { model with UrlPreviewCache = wanted |> List.fold (fun cache url -> Map.add url PreviewPending cache) model.UrlPreviewCache },
                Batch [ for url in wanted -> RequestUrlPreview url ]

        | PicturesChanged pictures ->
            { model with Pictures = pictures }, NoOp

        | ApplicationsChanged apps ->
            { model with Applications = apps }, NoOp

        | ZapAmountsChanged amounts ->
            { model with ZapAmounts = amounts }, NoOp

        | ProfilesWanted authors ->
            let model, requests = askProfiles authors model
            model, batch requests

        | QuoteRequested (account, event) ->
            if canPublishAs account model then model, StartQuote (account, event) else model, NoOp

        | EditRequested (account, event) ->
            if acceptsEdit account event && canPublishAs account model then model, RequestEdit (account, event) else model, NoOp

        | RepostRequested (account, event) ->
            if canPublishAs account model then model, RequestRepost (account, event) else model, NoOp

        | ReactRequested (account, note, content, picture) ->
            if canPublishAs account model then
                let yours = NoteInteractions.ofEvent note model.Interactions |> NoteInteractions.reactionsBy account
                match yours with
                | newest :: _ when NoteInteractions.emoji newest = NoteInteractions.emojiOf content && newest.EmojiPicture = picture ->
                    model, Unreact (account, yours)
                | _ -> model, React (account, note, content, picture, yours)
            else model, NoOp

        | UnreactRequested (account, note) ->
            if canPublishAs account model then
                match NoteInteractions.ofEvent note model.Interactions |> NoteInteractions.reactionsBy account with
                | [] -> model, NoOp
                | yours -> model, Unreact (account, yours)
            else model, NoOp

        | BookmarkRequested (account, note, bookmarked) ->
            match accountView account model with
            | Some view when view.BookmarksBlocked.IsNone -> model, BookmarkChanged (account, bookmarkItem note, bookmarked)
            | _ -> model, NoOp

        | MuteRequested (account, item) ->
            match accountView account model with
            | Some view when view.MuteBlocked.IsNone -> model, MuteWanted (account, item)
            | _ -> model, NoOp

        // A zap request is signed with the account's secret key: the zap button is disabled
        // without it
        | ZapRequested (account, target, lightning, sats, privacy) ->
            // The picker's box takes any amount `ZapAmounts.parse` reads
            if canPublishAs account model && sats >= 1L && sats <= ZapAmounts.maxSats then model, Zap (account, target, lightning, sats, privacy)
            else model, NoOp

        | ActAs (note, account) ->
            model, ActingChanged (note, account)

    /// The feed with the accounts its cards can act as, in the sidebar's order: App sets them
    /// after every update. The same model when nothing changed.
    let withAccounts (accounts: AccountView list) (model: Model) =
        let same (a: AccountView) (b: AccountView) =
            obj.ReferenceEquals(a, b)
            || (AuthorId.toBytes a.Key = AuthorId.toBytes b.Key
                && a.Name = b.Name && a.Picture = b.Picture && a.Signing = b.Signing
                && obj.ReferenceEquals(a.Mutes, b.Mutes) && obj.ReferenceEquals(a.Bookmarked, b.Bookmarked)
                && a.MuteBlocked = b.MuteBlocked && a.BookmarksBlocked = b.BookmarksBlocked
                && obj.ReferenceEquals(a.Followed, b.Followed) && obj.ReferenceEquals(a.Color, b.Color))
        if accounts.Length = model.Accounts.Length && List.forall2 same accounts model.Accounts then model
        else { model with Accounts = accounts }

    /// Whether an account's mute list hides an event: a repost too when it hides the note
    /// reposted. The account's own events are never hidden.
    let isMutedFor (view: AccountView option) (model: Model) (event: FeedEvent) =
        match view with
        | Some view when view.Mutes <> Mutes.none ->
            let own (author: AuthorId) = AuthorId.equals view.Key author
            not (own event.Author)
            && (Mutes.hides view.Mutes event
                || repostedNote model.EventCache event
                   |> Option.exists (fun note -> not (own note.Author) && Mutes.hides view.Mutes note))
        | _ -> false

    /// Whether the mute list of the account the cards act as hides an event (`isMutedFor`)
    let isMuted (model: Model) (event: FeedEvent) = isMutedFor (acting model) model event

    /// Whether it can be replied to and reacted to: a text note, a comment or an article. A reply
    /// to a note is a note (NIP-10), to the others a comment (NIP-22).
    let acceptsActions (event: FeedEvent) =
        event.Kind = Kind.Text || event.Kind = Kind.Comment || event.Kind = Kind.Article

    /// Whether it can be reposted and quoted too: a text note, or an article, whose repost is a
    /// generic one (NIP-18, kind 16: `Repost.create`) and whose quote names its address
    /// (`quoteReference`). Not a comment: it reads as part of the thread it is in.
    let acceptsReposts (event: FeedEvent) = event.Kind = Kind.Text || event.Kind = Kind.Article

    /// Whether it can be bookmarked (NIP-51): a text note, or an article
    let acceptsBookmark (event: FeedEvent) = event.Kind = Kind.Text || event.Kind = Kind.Article

    /// What replying to it is called: an article is commented on
    let replyName (event: FeedEvent) = if event.Kind = Kind.Article then "Comment" else "Reply"

    /// How a new note quotes a note in its text (NIP-21): an nevent with its author, its kind
    /// and two of the relays it came from, which publishing turns into "q" and "p" tags (NIP-18).
    /// An article by its address (an naddr), so that the quote shows it as it is when it is read,
    /// edited or not, and its "q" tag names the address.
    let quoteReference (model: Model) (note: FeedEvent) =
        // The cached copy has every relay it came from
        let note = model.EventCache |> Map.tryFind (EventId.toBytes note.Id) |> Option.defaultValue note
        let relays = List.truncate 2 note.Relays
        match note.Article with
        | Some article -> "nostr:" + Shareable.encodeNaddr (note.Kind, note.Author, article.Identifier, relays)
        | None -> "nostr:" + Shareable.encodeNevent (note.Id, relays, Some note.Author, Some note.Kind)

    /// A profile with the picture it is shown with: none when profile pictures are not shown, and
    /// not the copy Ndk saved on disk when they are not cached (the picture loads from its URL)
    let withPictureShown (choice: PictureChoice) (profile: UserProfile) =
        match choice with
        | DisplayAndCache -> profile
        | Display when profile.PictureData.IsNone -> profile
        | Display -> { profile with PictureData = None }
        | DoNotDisplay -> { profile with Picture = None; PictureData = None }

    /// Whether an account follows an author, whose pictures then have the badge
    /// (`Common.followBadge`). Never the account itself, even when it follows itself.
    let followedBy (view: AccountView option) (author: AuthorId) =
        match view with
        | Some view ->
            let key = AuthorId.toBytes author
            view.Followed.Contains key && AuthorId.toBytes view.Key <> key
        | None -> false

    /// Whether the account the cards act as follows an author (`followedBy`)
    let follows (model: Model) (author: AuthorId) = followedBy (acting model) author

    /// An author's profile: the store's, or else the feed's. Its picture is the one shown
    /// (`withPictureShown`): every profile picture is drawn from a profile this gives.
    let profileOf (store: DomainStore) (model: Model) (author: AuthorId) =
        DomainStore.getCachedProfile author store
        |> Option.map (fun cached ->
            // Convert CachedProfile to UserProfile for legacy view code
            { UserProfile.AuthorId = cached.Profile.AuthorId
              Name = cached.Profile.Name
              DisplayName = cached.Profile.DisplayName
              About = cached.Profile.About
              Picture = cached.Profile.Picture
              PictureData = cached.PictureData
              Nip05 = cached.Profile.Nip05
              Lightning = cached.Profile.Lightning })
        |> Option.orElse (model.ProfileCache |> Map.tryFind (NostrService.authorIdToBytes author))
        |> Option.map (withPictureShown model.Pictures.ProfilePictures)

    /// The replies under a note, depth first, each reply's own replies under it, oldest first,
    /// with their depth. Event ids are hashes of their content, so replies cannot form a cycle;
    /// the depth is bounded all the same. An article's replies are the comments on any of its
    /// versions. A muted reply is left out, and the replies under it with it.
    let rec replyTree (model: Model) (depth: int) (note: FeedEvent) : (int * FeedEvent) list =
        if depth > 64 then []
        else
            (NoteInteractions.ofEvent note model.Interactions).Replies
            |> Set.toList
            |> List.choose (fun key -> model.EventCache |> Map.tryFind key)
            |> List.filter (isMuted model >> not)
            |> List.sortBy _.CreatedAt
            |> List.collect (fun reply -> (depth, reply) :: replyTree model (depth + 1) reply)

    /// Every author whose profile the app has: the store's, and the feed's it lacks
    let knownProfiles (store: DomainStore) (model: Model) : UserProfile seq =
        let fromStore =
            store.ProfileCache
            |> Map.toSeq
            |> Seq.map (fun (_, cached) ->
                { UserProfile.AuthorId = cached.Profile.AuthorId
                  Name = cached.Profile.Name
                  DisplayName = cached.Profile.DisplayName
                  About = cached.Profile.About
                  Picture = cached.Profile.Picture
                  PictureData = cached.PictureData
                  Nip05 = cached.Profile.Nip05
                  Lightning = cached.Profile.Lightning })
        let fromFeed =
            model.ProfileCache
            |> Map.toSeq
            |> Seq.filter (fun (key, _) -> not (store.ProfileCache.ContainsKey key))
            |> Seq.map snd
        Seq.append fromStore fromFeed

    /// What contents drawn with `contentView` need that the feed may not have yet: the profiles
    /// they mention, the notes they quote and the previews of their first links, each asked for
    /// once, as for a note that arrives
    let wantedBy (contents: string list) : Msg list =
        let parts = contents |> List.collect contentParts
        let mentioned = parts |> List.choose (function Content.MentionPart (author, _) -> Some author | _ -> None)
        let quoted = parts |> List.filter (quoteKey >> Option.isSome)
        let urls = contents |> List.collect previewUrlsOf
        [ if not mentioned.IsEmpty then ProfilesWanted mentioned
          if not quoted.IsEmpty then QuotesWanted quoted
          if not urls.IsEmpty then PreviewsWanted urls ]
