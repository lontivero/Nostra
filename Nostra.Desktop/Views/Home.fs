namespace Nostra.Desktop

open Nostra
open Nostra.Desktop.Infrastructure

/// Home: its columns (`Column`, each a `Page` and its Back), what covers them (`Viewer`) and the
/// compose box (`Compose`, which has its own messages); its messages and `update`. `HomeView`
/// draws it all, `ComposeBox` the compose box.
module Home =
    /// What a column of Home's shows
    type Page =
        /// A feed (`FeedOf`): of an author, the notes of the authors they follow and their own, or
        /// one of an account's tag feeds. An account's own Home, from the sidebar, acts as it; another
        /// author's feed ("Feed" on their page) acts as the account of the column it was opened from.
        | FeedPage of feed: FeedOf
        /// The welcome screen, with the form to add an account: Home's column while there is no
        /// account, which turns into the account's feed once one is added (`withNewAccount`)
        | WelcomePage
        /// A note shown alone with its replies
        | ThreadPage of Thread.Model
        /// An author's page
        | AuthorPage of Author.Model
        /// A list of notes: those an author posted, or those tagged with a hashtag
        | NotesPage of NoteList.Model
        /// A relay's page: its information (NIP-11)
        | RelayPage of RelayPage.Model
        /// A list an author published, shown as it reads: their follows, relays or media servers
        | ListPage of ListPage.Model
        /// A note's info. The note is the feed's `EventInfo`, so there is one at most.
        | InfoPage
        /// A page of an account's in the sidebar other than its feed (Articles, Notifications,
        /// Messages, Bookmarks, Search, Settings), one column each at most for each account. Its
        /// model is the account's session, App's, which draws it (`view`'s `menuPage`).
        | MenuPage of AuthorId * AppPage
        /// The app's settings, the same for every account: its shared relays, spam rules,
        /// pictures and applications. One column at most; App draws it too.
        | AppSettingsPage

    /// A column of Home's: the page it shows, and those it showed before, which its Back shows
    /// again (a page opened in it, in place of what it showed: `Opening.Here`). Its id stays the
    /// same while it is open, wherever it is dragged: it keys the column's controls, and what App
    /// asks the relays for the page it shows. A page it showed before is closed as a column is:
    /// App asks nothing for it, until Back shows it again.
    type Column = {
        Id: int
        Page: Page
        /// The pages it showed before, the last first
        Back: Page list
        /// Whom what is done in it is done as (`Feed.Actor`): its `Account`, as an account's feed
        /// and pages act as it, and a page opened from a column acts as that column's (None only
        /// while there is no account); and `OnBehalfOf`, the cards set to act as another account,
        /// kept while the column is open, whatever it shows. The same instance while it does not
        /// change: the feed compares it by reference.
        Acting: Feed.Actor
    }

    /// Where a page opens (`Opening`), from the column it was asked from
    type Placement =
        /// In that column, in place of what it shows, which its Back shows again
        | InColumn of int
        /// In a new column right of it
        | RightOf of int
        /// After every column: it was asked from none (from App, the relay traffic panel)
        | AtEnd

    /// What covers the columns, as it needs the room
    type Viewer =
        /// A picture of a note, larger, to zoom and move
        | PictureViewer of ImageViewer.Model
        /// A video of a note, playing
        | VideoViewer of VideoPlayer.Model

    type Model = {
        Feed: Feed.Model
        // The compose box, above the columns while it is open
        Compose: Compose.Model
        // The columns, the feed's among them, from left to right
        Columns: Column list
        // The id of the next column opened
        NextColumnId: int
        // What covers the columns: a picture or a video of a note
        Viewer: Viewer option
        // Where a link was clicked, while the note it names is on its way: its thread opens there
        // (in the link's column, or right of it)
        LinkPlacement: Placement option
        // How many times a column was opened, or found open already, and the last one: the
        // columns scroll to show it each time
        Revealed: int * int
        // The column shown alone, in the whole width, the others hidden: its button left of
        // its ✕ (`Common.ColumnFrame`). Opening or showing another column shows them all again.
        Maximized: int option
        // A zap of a note's being paid, over the columns: its invoice, and then that it was paid
        Zap: ZapDialog.Model option
        // The id of the next zap, which its invoice's answer names
        NextZapId: int
        // The tag feed each account's Home shows, by the hex of its key: the "d" tag of its set (see
        // Tag feeds). An account without one shows the accounts it follows.
        HomeFeeds: Map<string, string>
    }

    type Msg =
        // A message of the feed's from App: what it opens goes after every column
        | FeedMsg of Feed.Msg
        // A message of a column's cards (the feed's too): what it opens goes in that column, in
        // place of what it shows, or right of it (`Feed.OpenRight`)
        | ColumnFeedMsg of column: int * Feed.Msg
        // A message of the cards of an account's page of the sidebar's menu, from App: what it
        // opens goes in the page's column or right of it, as `ColumnFeedMsg`'s (after every
        // column when it is not open)
        | PageFeedMsg of account: AuthorId * page: AppPage * Feed.Msg
        // A page of an account's in the sidebar is wanted: it opens where `Placement` says, or
        // its column scrolls into view when it is open. Its Home is its feed.
        | OpenPage of account: AuthorId * page: AppPage * Placement
        // What an account's Home shows was chosen (its right click in the sidebar, or "Show" in its
        // Settings > Feeds): the accounts it follows (None), or one of its tag feeds. Its column shows
        // it in place of the feed it showed, or opens on it at the end.
        | ChooseFeed of account: AuthorId * identifier: string option
        // The app's settings are wanted, as a page of the sidebar is
        | OpenAppSettings of Placement
        // The ✕ of a column
        | CloseColumn of int
        // An account is removed, and these are left, in the sidebar's order: the columns that
        // act as it close, and what else acts as it acts as another
        | AccountRemoved of AuthorId * left: AuthorId list
        // The Back of a column: it shows the page it showed before again
        | GoBack of column: int
        // The button left of a column's ✕: it is shown alone, in the whole width, or no longer
        | ToggleMaximized of column: int
        // A column was dragged to another place: its index there, among all the columns
        | MoveColumn of column: int * index: int
        | ThreadMsg of column: int * Thread.Msg
        | AuthorMsg of column: int * Author.Msg
        | NotesMsg of column: int * NoteList.Msg
        | RelayMsg of column: int * RelayPage.Msg
        | ListMsg of column: int * ListPage.Msg
        | ImageMsg of ImageViewer.Msg
        | VideoMsg of VideoPlayer.Msg
        | ProfileUpdated of byte[] * UserProfile
        | ComposeMsg of Compose.Msg
        | ZapMsg of ZapDialog.Msg
        // A new version of an article was published from here: the threads of the article and the
        // lists that show it, in every column and in their Back, show it in its place. App caches it.
        | ArticleEdited of FeedEvent

    type ExternalMsg =
        | NoOp
        // What follows, the account's first: what is done is done as it

        /// The account follows an author (true) or no longer: its follow list changes
        | ChangeFollow of account: AuthorId * AuthorId * follow: bool
        /// What the account's Home shows changed (`ChooseFeed`): App saves it in settings.json
        | HomeFeedChosen of account: AuthorId * identifier: string option
        /// The account adds a relay to its relay list (true) or takes it out
        | ChangeAccountRelay of account: AuthorId * string * add: bool
        /// The account mutes an author or a thread (true) or no longer: its mute list changes
        | ChangeMute of account: AuthorId * MuteList.Item * mute: bool
        /// The account bookmarks a note (true) or no longer: its bookmarks change
        | ChangeBookmark of account: AuthorId * BookmarkList.Item * bookmarked: bool
        | RequestProfile of AuthorId
        // Notes by their id, with the relays and the author their code names (`Feed.RequestEvents`)
        | RequestEvents of (EventId * string list * AuthorId option) list
        // Articles notes quote by their address: their author, "d" tag and the relays the naddr names
        | RequestArticles of (AuthorId * string * string list) list
        // With the proof of work the compose box gave it, if it changed it
        | PublishNote of account: AuthorId * string * media: Blossom.BlobDescriptor list * proofOfWork: int option
        | PublishReply of account: AuthorId * parent: FeedEvent * content: string * media: Blossom.BlobDescriptor list * proofOfWork: int option
        // The new version of an article the compose box edits
        | PublishArticleEdit of account: AuthorId * Compose.ArticleEdit * content: string * media: Blossom.BlobDescriptor list * proofOfWork: int option
        // Stops computing the proof of work of an event (see `Mining`)
        | StopMining of id: int
        // A file pasted in the compose box is to be uploaded to the account's media servers
        | UploadMedia of account: AuthorId * id: int * ClipboardMedia.Media
        | Repost of account: AuthorId * FeedEvent
        // An article of the account's is to be edited: App reads it as published (its newest
        // version) and gives it to the compose box (`Compose.EditArticle`)
        | EditArticle of account: AuthorId * FeedEvent
        // A reaction to a note is to be published (NIP-25), once the account's earlier ones to it
        // are deleted (NIP-09)
        | React of account: AuthorId * FeedEvent * content: string * emojiPicture: string option * replacing: Reaction list
        // The account's reactions to a note are to be deleted (NIP-09)
        | Unreact of account: AuthorId * Reaction list
        // A reply was started: what it takes to deliver it can be fetched while it is written
        | PrepareReply of account: AuthorId * FeedEvent
        | RequestUrlPreview of string
        // A column shows this thread: its note's replies, reposts, reactions and zaps are wanted
        | WatchThread of column: int * FeedEvent
        // The column of a thread was closed
        | UnwatchThread of column: int
        // A note's info is shown: the relays it came from are wanted
        | WatchEventInfo of FeedEvent
        // The info of an event Ndk holds is wanted: App finds it and shows it where it was asked
        // for (`feedMsgAt`)
        | InspectEvent of Placement * EventId
        // A list Ndk holds is to be shown as it reads: App finds it and shows it as `InspectEvent` does
        | ShowList of Placement * EventId
        // The note's info was closed
        | UnwatchEventInfo
        // The relays where to look for an author, named by a mention of them. Sent before their
        // page's WatchAuthor, which looks there too.
        | AuthorRelayHints of AuthorId * relays: string list
        // A column shows this author's page: their banner, follows and relay list are wanted
        | WatchAuthor of column: int * AuthorId
        // A relay's page shows this relay: its information (NIP-11) and its owner's profile are wanted
        | WatchRelay of string
        // The column of an author's page was closed
        | UnwatchAuthor of column: int
        // A private message of the account's to an author: its Messages, opened from their
        // page, shows their room
        | MessageTo of account: AuthorId * AuthorId
        // A column's notes are wanted: the newest, or those posted until a time
        | LoadNotes of column: int * NoteSource * until: System.DateTime option
        // A picture is wanted at its full size, for the image viewer
        | LoadPicture of string
        // The column of a list of notes was closed
        | UnwatchNotes of column: int
        // The invoice of the zap dialog's zap is wanted: App asks the payee's Lightning server,
        // answers `ZapDialog.InvoiceReceived` with the dialog's id, and waits for the receipt
        | AskZapInvoice of ZapDialog.Model
        // The zap dialog with this id closed, or another replaced it: App no longer waits for
        // its receipt
        | ZapClosed of id: int
        | Batch of ExternalMsg list

    /// Where a page asked for from a column opens (`Opening`): in it, or right of it
    let placementOf (column: int) (opening: Opening) =
        match opening with
        | Here -> InColumn column
        | Right -> RightOf column

    /// The message of the feed's that opens what `feedMsg` opens at `placement`: a column's
    /// cards' (`ColumnFeedMsg`), or App's (`FeedMsg`)
    let feedMsgAt (placement: Placement) (feedMsg: Feed.Msg) =
        match placement with
        | InColumn column -> ColumnFeedMsg (column, feedMsg)
        | RightOf column -> ColumnFeedMsg (column, Feed.OpenRight feedMsg)
        | AtEnd -> FeedMsg feedMsg

    /// What App must do for what the feed asks, from where what it opens goes. What opens a
    /// column or a viewer, or the compose box, Home does itself (see `afterFeed`).
    let rec private fromFeed (placement: Placement) (feedMsg: Feed.ExternalMsg) =
        match feedMsg with
        | Feed.NoOp -> NoOp
        | Feed.RequestProfile author -> RequestProfile author
        | Feed.RequestEvents notes -> RequestEvents notes
        | Feed.RequestArticles articles -> RequestArticles articles
        | Feed.RequestUrlPreview url -> RequestUrlPreview url
        | Feed.StartReply (account, parent) -> PrepareReply (account, parent)
        | Feed.RequestRepost (account, note) -> Repost (account, note)
        | Feed.RequestEdit (account, note) -> EditArticle (account, note)
        | Feed.React (account, note, content, picture, replacing) -> React (account, note, content, picture, replacing)
        | Feed.Unreact (account, reactions) -> Unreact (account, reactions)
        | Feed.BookmarkChanged (account, note, bookmarked) -> ChangeBookmark (account, note, bookmarked)
        | Feed.MuteWanted (account, item) -> ChangeMute (account, item, true)
        | Feed.EventInfoShown note -> WatchEventInfo note
        | Feed.InspectWanted eventId -> InspectEvent (placement, eventId)
        | Feed.ListWanted eventId -> ShowList (placement, eventId)
        | Feed.EventInfoClosed -> UnwatchEventInfo
        | Feed.StartQuote _ | Feed.ActingChanged _ | Feed.OpenLinked _ | Feed.OpenThread _ | Feed.OpenAuthor _ | Feed.OpenImages _
        | Feed.OpenVideo _ | Feed.OpenHashtag _ | Feed.OpenNotes _ | Feed.OpenRelay _ | Feed.OpenList _ | Feed.Zap _ -> NoOp
        | Feed.Batch feedMsgs -> Batch (List.map (fromFeed placement) feedMsgs)

    /// Home with the welcome screen alone: App gives it the accounts, the first of which then
    /// has its feed there (`withNewAccount`)
    let init () = {
        Feed = Feed.init ()
        Compose = Compose.init ()
        Columns = [ { Id = 0; Page = WelcomePage; Back = []; Acting = Feed.Actor.none } ]
        NextColumnId = 1
        Viewer = None
        LinkPlacement = None
        Revealed = 0, 0
        Maximized = None
        Zap = None
        NextZapId = 0
        HomeFeeds = Map.empty
    }

    /// The threads the columns show, each with its column's id: App keeps them up to date
    let threads (model: Model) =
        model.Columns |> List.choose (fun column -> match column.Page with ThreadPage thread -> Some (column.Id, thread) | _ -> None)

    /// The authors' pages the columns show, each with its column's id: App keeps them up to date
    let authors (model: Model) =
        model.Columns |> List.choose (fun column -> match column.Page with AuthorPage page -> Some (column.Id, page) | _ -> None)

    /// The column shown alone, in the whole width, if one is (`Maximized`)
    let maximized (model: Model) =
        model.Maximized |> Option.filter (fun column -> model.Columns |> List.exists (fun shown -> shown.Id = column))

    /// Whether Home wants the sidebar's room for its columns: more than two shown
    let wantsRoom (model: Model) = (maximized model).IsNone && model.Columns.Length > 2

    /// The account a column acts as, if any
    let accountOf (column: Column) = column.Acting.Account

    let isAccount (account: AuthorId) (column: Column) =
        column.Acting.Account |> Option.exists (AuthorId.equals account)

    /// The page a column shows, then the pages of its Back, the latest first
    let pagesIn (column: Column) = column.Page :: column.Back

    /// The tag feed an account's Home shows, by the "d" tag of its set: None for the accounts it follows
    let homeFeedOf (account: AuthorId) (model: Model) = model.HomeFeeds |> Map.tryFind (AuthorId.toHex account)

    /// What an account's Home shows: the accounts it follows, or one of its tag feeds
    let homeFeed (account: AuthorId) (model: Model) =
        match homeFeedOf account model with
        | Some identifier -> Tagged (account, identifier)
        | None -> Follows account

    /// Whether a column shows an account's page of the sidebar: its own feed, acting as it, or
    /// one of its pages of the menu
    let private showsAccountPage (account: AuthorId) (page: AppPage) (column: Column) =
        match column.Page, page with
        | FeedPage feed, HomePage -> AuthorId.equals (FeedOf.owner feed) account && isAccount account column
        | MenuPage (shown, shownPage), _ -> shownPage = page && AuthorId.equals shown account
        | _ -> false

    /// The column of an account's page of the sidebar, if it is open (its Home is its feed)
    let columnOfPage (account: AuthorId) (page: AppPage) (model: Model) =
        model.Columns |> List.tryPick (fun column -> if showsAccountPage account page column then Some column.Id else None)

    /// Whether an account's page of the sidebar has its column
    let showsPage (account: AuthorId) (page: AppPage) (model: Model) = (columnOfPage account page model).IsSome

    /// The column of the app's settings, if it is open
    let columnOfAppSettings (model: Model) =
        model.Columns |> List.tryPick (fun column -> match column.Page with AppSettingsPage -> Some column.Id | _ -> None)

    /// The pages of the sidebar whose columns are open: each account's (by the hex of its key),
    /// its Home when its own feed is, and the welcome screen as no account's Home
    let pagesShown (model: Model) =
        model.Columns
        |> List.choose (fun column ->
            match column.Page with
            | MenuPage (account, page) -> Some (AuthorId.toHex account, page)
            | FeedPage feed when isAccount (FeedOf.owner feed) column -> Some (AuthorId.toHex (FeedOf.owner feed), HomePage)
            | WelcomePage -> Some ("", HomePage)
            | _ -> None)
        |> Set.ofList

    /// Whose feeds are open, each once, in the columns' order: those the columns show, and those
    /// they keep in their Back. A page shown in place of a feed covers it, and the feed waits
    /// there with its notes and its subscriptions, to be shown again as it was.
    let feedsShown (model: Model) =
        model.Columns
        |> List.collect (pagesIn >> List.choose (function FeedPage feed -> Some feed | _ -> None))
        |> List.distinctBy FeedOf.key

    /// Home with the feed told which feeds are open, shown or in a column's Back: a feed closed drops its notes
    let private withFeedShown (model: Model) =
        let feed = Feed.withFeeds (feedsShown model) model.Feed
        if obj.ReferenceEquals(feed, model.Feed) then model else { model with Feed = feed }

    /// Whether a column shows a relay's page
    let showsRelay (relay: string) (model: Model) =
        model.Columns |> List.exists (fun column -> match column.Page with RelayPage page -> RelayPage.isShowing relay page | _ -> false)

    /// The relays the columns show, in a list or on their own page: App asks them for their
    /// information documents (NIP-11), for their icons and names
    let relaysShown (model: Model) =
        [ for column in model.Columns do
              match column.Page with
              | AuthorPage page -> yield! page.Details |> Option.map (_.Relays >> List.map fst) |> Option.defaultValue []
              | ThreadPage thread when thread.Tab = Thread.RelaysTab -> yield! Thread.relaysOf model.Feed thread
              | RelayPage page -> page.Url
              | InfoPage -> yield! model.Feed.EventInfo |> Option.map _.Relays |> Option.defaultValue []
              // A relay list's, drawn as its rows
              | ListPage page -> yield! ListPage.relaysOf page.Event |> List.map _.Url
              | NotesPage { Source = OnRelay relay } -> relay
              // App asks for the relays of Settings itself
              | FeedPage _ | WelcomePage | ThreadPage _ | NotesPage _ | MenuPage _ | AppSettingsPage -> () ]

    let private batchOf = function
        | [] -> NoOp
        | [ msg ] -> msg
        | msgs -> Batch msgs

    let private batched (model: Model, msgs: ExternalMsg list) = model, batchOf msgs

    /// What a page shows, as a text: two pages that show the same have the same. A column's
    /// controls are made anew when its page shows something else (`pageView`), and App asks for
    /// what the new page shows (`watchChanges`).
    let pageKey (page: Page) =
        match page with
        | FeedPage feed -> "feed:" + FeedOf.key feed
        | WelcomePage -> "welcome"
        | ThreadPage thread -> "thread:" + EventId.toHex thread.Note.Id
        | AuthorPage page -> "author:" + AuthorId.toHex page.Author
        | NotesPage page ->
            match page.Source with
            | ByAuthor author -> "notes-by:" + AuthorId.toHex author
            | ArticlesBy author -> "articles-by:" + AuthorId.toHex author
            | WithHashtag tag -> "hashtag:" + tag.ToLowerInvariant()
            | OnRelay relay -> "notes-on:" + RelayInformation.normalizeUrl relay
            | FollowedArticles -> "followed-articles"
        | RelayPage page -> "relay:" + RelayInformation.normalizeUrl page.Url
        | ListPage page -> "list:" + EventId.toHex page.Event.Id
        | InfoPage -> "info"
        | MenuPage (account, page) -> $"menu:{AuthorId.toHex account}:{page}"
        | AppSettingsPage -> "app-settings"

    /// What App must ask for, or stop asking for, once the columns changed: for each thread,
    /// author's page and list of notes a column shows, or no longer shows (closed, or in its Back)
    let private watchChanges (before: Column list) (after: Column list) =
        let pagesOf (columns: Column list) = columns |> List.map (fun column -> column.Id, column.Page) |> Map.ofList
        let shownBefore, shownAfter = pagesOf before, pagesOf after
        // Whether a column shows another page than it did, or did not show one
        let changed (column: Column) (others: Map<int, Page>) =
            match others.TryFind column.Id with
            | Some other -> pageKey other <> pageKey column.Page
            | None -> true
        [ for column in before do
              if changed column shownAfter then
                  match column.Page with
                  | ThreadPage _ -> UnwatchThread column.Id
                  | AuthorPage _ -> UnwatchAuthor column.Id
                  | NotesPage _ -> UnwatchNotes column.Id
                  // Nothing to stop: a relay's information is asked for once, the feed closes a
                  // note's info (`Feed.CloseEventInfo`), and App follows the feed's column and the
                  // menu's pages as they open and close (`pagesShown`)
                  | FeedPage _ | WelcomePage | RelayPage _ | ListPage _ | InfoPage | MenuPage _ | AppSettingsPage -> ()
          for column in after do
              if changed column shownBefore then
                  match column.Page with
                  | ThreadPage thread -> WatchThread (column.Id, thread.Note)
                  | AuthorPage page -> WatchAuthor (column.Id, page.Author)
                  | NotesPage page -> LoadNotes (column.Id, page.Source, page.AskedUntil)
                  | RelayPage page -> WatchRelay page.Url
                  | FeedPage _ | WelcomePage | ListPage _ | InfoPage | MenuPage _ | AppSettingsPage -> () ]

    /// The pages that are shown in one place at most: each feed, the welcome screen, each of
    /// the accounts' pages of the menu, the app's settings and Event Info
    let private singleKey (page: Page) =
        match page with
        | FeedPage _ | WelcomePage | MenuPage _ | AppSettingsPage | InfoPage -> Some (pageKey page)
        | ThreadPage _ | AuthorPage _ | NotesPage _ | RelayPage _ | ListPage _ -> None

    /// How many pages a column's Back keeps
    let private backLimit = 50

    /// Home with these columns, and what App must ask for them. A page shown in one place at most
    /// that a column shows leaves the others' Back, which would show it twice.
    let private withColumns (columns: Column list) (model: Model) =
        let shown = columns |> List.choose (_.Page >> singleKey) |> Set.ofList
        let columns =
            columns
            |> List.map (fun column ->
                let back = column.Back |> List.filter (fun page -> singleKey page |> Option.forall (shown.Contains >> not)) |> List.truncate backLimit
                if back.Length = column.Back.Length then column else { column with Back = back })
        { model with Columns = columns }, watchChanges model.Columns columns

    /// The columns scroll to show this one. When another is shown alone, they are all shown again.
    let private reveal (column: int) (model: Model) =
        { model with
            Revealed = fst model.Revealed + 1, column
            Maximized = model.Maximized |> Option.filter ((=) column) }

    /// Where a column opened from `origin` goes among the columns: right after it, or after every
    /// column when it was opened from none (None) or its column closed meanwhile
    let private placeFor (origin: int option) (columns: Column list) =
        match origin with
        | Some column ->
            match columns |> List.tryFindIndex (fun shown -> shown.Id = column) with
            | Some index -> index + 1
            | None -> columns.Length
        | None -> columns.Length

    /// The account a page opened at `placement` acts as: the column's it was asked from, or
    /// (from none, or one closed meanwhile) the first account's
    let private accountAt (placement: Placement) (model: Model) =
        let origin =
            match placement with
            | InColumn column | RightOf column -> model.Columns |> List.tryFind (fun shown -> shown.Id = column)
            | AtEnd -> None
        match origin with
        | Some column -> accountOf column
        | None -> model.Feed.Accounts |> List.tryHead |> Option.map _.Key

    let private sameAccount (a: AuthorId option) (b: AuthorId option) =
        match a, b with
        | Some a, Some b -> AuthorId.equals a b
        | None, None -> true
        | _ -> false

    /// Whether a column shows a page as an account: a column is not opened beside one that
    /// shows it already
    let private showsAs (account: AuthorId option) (page: Page) (column: Column) =
        pageKey column.Page = pageKey page && sameAccount (accountOf column) account

    /// Home with `page` opened where `placement` says, acting as `account`, and what App must
    /// ask for it: in place of what a column shows, which its Back keeps (the column then acts
    /// as `account`, and keeps its cards set to act as another), or in a new column right of
    /// one, or after every column (see `placeFor`; also when the column it was asked from
    /// closed meanwhile). When the column it was opened from, or the one right of where it would
    /// go, shows the same already, that one scrolls into view instead.
    let private openColumnAs (account: AuthorId option) (placement: Placement) (page: Page) (model: Model) =
        let inColumn =
            match placement with
            | InColumn column -> model.Columns |> List.tryFind (fun shown -> shown.Id = column)
            | RightOf _ | AtEnd -> None
        match inColumn with
        | Some column when showsAs account page column -> reveal column.Id model, []
        | Some column ->
            let acting =
                if sameAccount column.Acting.Account account then column.Acting
                else { column.Acting with Account = account }
            let replaced = { column with Page = page; Back = column.Page :: column.Back; Acting = acting }
            withColumns (model.Columns |> List.map (fun shown -> if shown.Id = column.Id then replaced else shown)) (reveal column.Id model)
        | None ->
            let origin =
                match placement with
                | InColumn column | RightOf column -> Some column
                | AtEnd -> None
            let index = placeFor origin model.Columns
            let beside = [ if index > 0 then model.Columns[index - 1]
                           if index < model.Columns.Length then model.Columns[index] ]
            match beside |> List.tryFind (showsAs account page) with
            | Some shown -> reveal shown.Id model, []
            | None ->
                let column = { Id = model.NextColumnId; Page = page; Back = []; Acting = Feed.Actor.ofAccount account }
                withColumns (List.insertAt index column model.Columns) (reveal column.Id { model with NextColumnId = column.Id + 1 })

    /// `openColumnAs` the account of the column it was asked from (`accountAt`)
    let private openColumn (placement: Placement) (page: Page) (model: Model) =
        openColumnAs (accountAt placement model) placement page model

    let private isInfo = function InfoPage -> true | _ -> false

    /// The page of a column, if it is open
    let private pageOf (column: int) (model: Model) =
        model.Columns |> List.tryFind (fun shown -> shown.Id = column) |> Option.map _.Page

    /// Home with a column's page changed, as it shows the same (see `openColumn` for another)
    let private withPage (column: int) (page: Page) (model: Model) =
        { model with Columns = model.Columns |> List.map (fun shown -> if shown.Id = column then { shown with Page = page } else shown) }

    /// Home with a note's thread shown where `placement` says (`openColumn`), and what App must ask for it
    let private openThread (placement: Placement) (note: FeedEvent) (model: Model) =
        openColumn placement (ThreadPage (Thread.init note)) model

    /// Home with the column of an account's page of the sidebar, acting as it: it scrolls into
    /// view when it is open, else it opens where `placement` says. Its Home is its feed.
    let private openPage (account: AuthorId) (page: AppPage) (placement: Placement) (model: Model) =
        match columnOfPage account page model with
        | Some column -> reveal column model, []
        | None when page = HomePage -> openColumnAs (Some account) placement (FeedPage (homeFeed account model)) model
        | None -> openColumnAs (Some account) placement (MenuPage (account, page)) model

    /// Home with the column of the app's settings, as `openPage` does
    let private openAppSettings (placement: Placement) (model: Model) =
        match columnOfAppSettings model with
        | Some column -> reveal column model, []
        | None -> openColumnAs (accountAt placement model) placement AppSettingsPage model

    /// Home with an account added: the welcome screen (a column's Back too) becomes its feed,
    /// and the columns that act as no account, as there was none, act as it
    let withNewAccount (account: AuthorId) (model: Model) =
        let ofAccount (page: Page) = match page with WelcomePage -> FeedPage (homeFeed account model) | page -> page
        let columns =
            model.Columns
            |> List.map (fun column ->
                let column =
                    if column.Page :: column.Back |> List.exists (function WelcomePage -> true | _ -> false) then
                        { column with Page = ofAccount column.Page; Back = List.map ofAccount column.Back }
                    else column
                if column.Acting.Account.IsNone then { column with Acting = { column.Acting with Account = Some account } }
                else column)
        { model with Columns = columns } |> withFeedShown

    /// What Home does with what the feed asks, from where what it opens goes: it opens pages,
    /// the viewers and the compose box, and passes the rest on to App
    let rec private afterFeed (placement: Placement) (extMsg: Feed.ExternalMsg) (model: Model) : Model * ExternalMsg list =
        match extMsg with
        | Feed.Batch extMsgs ->
            extMsgs
            |> List.fold (fun (model, msgs) extMsg ->
                let model, more = afterFeed placement extMsg model
                model, msgs @ more) (model, [])
        // The compose box writes as the account the card acts as
        | Feed.StartReply (account, parent) ->
            { model with Compose = Compose.startReply account parent model.Compose }, [ fromFeed placement extMsg ]
        | Feed.StartQuote (account, note) ->
            { model with Compose = Compose.startQuote account (Feed.quoteReference model.Feed note) model.Compose }, []
        // A card of a column set to act as another account, or as the column's again
        | Feed.ActingChanged (note, account) ->
            match placement with
            | InColumn id ->
                let key = EventId.toHex note.Id
                let columns =
                    model.Columns
                    |> List.map (fun column ->
                        if column.Id <> id then column
                        else
                            let onBehalfOf =
                                match account with
                                | Some account when not (isAccount account column) -> Map.add key account column.Acting.OnBehalfOf
                                | _ -> Map.remove key column.Acting.OnBehalfOf
                            { column with Acting = { column.Acting with OnBehalfOf = onBehalfOf } })
                { model with Columns = columns }, []
            | RightOf _ | AtEnd -> model, []
        | Feed.OpenThread note -> openThread placement note model
        // A link waited for its note: its thread opens where the link was clicked
        | Feed.OpenLinked note ->
            let model, msgs = openThread (model.LinkPlacement |> Option.defaultValue AtEnd) note model
            { model with LinkPlacement = None }, msgs
        | Feed.OpenAuthor (author, relays) ->
            let model, msgs = openColumn placement (AuthorPage (Author.init author)) model
            // The relays a mention named go first: WatchAuthor looks for the author there
            model, (if relays.IsEmpty then msgs else AuthorRelayHints (author, relays) :: msgs)
        | Feed.OpenHashtag tag -> openColumn placement (NotesPage (NoteList.init (WithHashtag tag))) model
        | Feed.OpenNotes source -> openColumn placement (NotesPage (NoteList.init source)) model
        | Feed.OpenRelay relay -> openColumn placement (RelayPage (RelayPage.init relay)) model
        | Feed.OpenList event ->
            // A follow list's rows show the names and pictures of its newest follows
            let feed, wanted = Feed.update (Feed.ProfilesWanted (ListPage.followsWanted event)) model.Feed
            let model, msgs = openColumn placement (ListPage (ListPage.init event)) { model with Feed = feed }
            model, msgs @ [ fromFeed placement wanted ]
        | Feed.OpenImages (urls, index) ->
            let page, extMsg = ImageViewer.start urls index
            { model with Viewer = Some (PictureViewer page) },
            (match extMsg with ImageViewer.Load url -> [ LoadPicture url ] | _ -> [])
        | Feed.OpenVideo url -> { model with Viewer = Some (VideoViewer (VideoPlayer.init url)) }, []
        // The zap dialog opens, in place of one open before, while App asks for the invoice
        | Feed.Zap (account, target, lightning, sats, privacy) ->
            let zap = ZapDialog.init model.NextZapId account target lightning sats privacy
            { model with Zap = Some zap; NextZapId = model.NextZapId + 1 },
            [ yield! model.Zap |> Option.map (fun replaced -> ZapClosed replaced.Id) |> Option.toList
              AskZapInvoice zap ]
        // One at most: a column that shows another note's info goes back to what it showed
        // before, or closes, unless the new one shows in it
        | Feed.EventInfoShown _ ->
            let here =
                match placement with
                | InColumn column -> Some column
                | RightOf _ | AtEnd -> None
            let columns =
                model.Columns
                |> List.choose (fun column ->
                    if not (isInfo column.Page) || here = Some column.Id then Some column
                    else
                        match column.Back with
                        | previous :: earlier -> Some { column with Page = previous; Back = earlier }
                        | [] -> None)
            let model, closed = withColumns columns model
            let model, opened = openColumn placement InfoPage model
            model, closed @ opened @ [ fromFeed placement extMsg ]
        // The info shown goes, wherever it is: a column that shows it goes back to what it
        // showed before, or closes
        | Feed.EventInfoClosed ->
            let columns =
                model.Columns
                |> List.choose (fun column ->
                    let back = column.Back |> List.filter (isInfo >> not)
                    match column.Page, back with
                    | InfoPage, previous :: earlier -> Some { column with Page = previous; Back = earlier }
                    | InfoPage, [] -> None
                    | _ -> Some (if back.Length = column.Back.Length then column else { column with Back = back }))
            let model, msgs = withColumns columns model
            model, msgs @ [ fromFeed placement extMsg ]
        | _ -> model, [ fromFeed placement extMsg ]

    /// The feed's message, and where what it opens goes. `Feed.OpenRight` opens it right of the
    /// column it came from.
    let rec private updateFeed (placement: Placement) (feedMsg: Feed.Msg) (model: Model) =
        match feedMsg with
        | Feed.OpenRight feedMsg ->
            let placement =
                match placement with
                | InColumn column | RightOf column -> RightOf column
                | AtEnd -> AtEnd
            updateFeed placement feedMsg model
        | _ ->
            let feed, extMsg = Feed.update feedMsg model.Feed
            let model =
                match feedMsg with
                // The note a link names opens where the link was clicked, once it arrives
                | Feed.LinkOpened _ -> { model with Feed = feed; LinkPlacement = Some placement }
                // It may be the receipt of the zap being paid
                | Feed.ZapReceived zap ->
                    { model with Feed = feed; Zap = model.Zap |> Option.map (ZapDialog.update (ZapDialog.ReceiptReceived zap) >> fst) }
                | _ -> { model with Feed = feed }
            afterFeed placement extMsg model |> batched

    /// What Home does with what the compose box asks: the feed fetches what its text quotes and
    /// the preview's links, and App does the rest
    let rec private afterCompose (extMsg: Compose.ExternalMsg) (model: Model) : Model * ExternalMsg =
        match extMsg with
        | Compose.NoOp -> model, NoOp
        | Compose.PublishNote (account, text, media, proofOfWork) -> model, PublishNote (account, text, media, proofOfWork)
        | Compose.PublishReply (account, parent, text, media, proofOfWork) -> model, PublishReply (account, parent, text, media, proofOfWork)
        | Compose.PublishArticleEdit (account, edit, text, media, proofOfWork) -> model, PublishArticleEdit (account, edit, text, media, proofOfWork)
        | Compose.StopMining id -> model, StopMining id
        | Compose.UploadMedia (account, id, media) -> model, UploadMedia (account, id, media)
        | Compose.QuotesWanted quotes ->
            let feed, wanted = Feed.update (Feed.QuotesWanted quotes) model.Feed
            { model with Feed = feed }, fromFeed AtEnd wanted
        | Compose.PreviewsWanted urls ->
            let feed, wanted = Feed.update (Feed.PreviewsWanted urls) model.Feed
            { model with Feed = feed }, fromFeed AtEnd wanted
        | Compose.Batch extMsgs ->
            extMsgs
            |> List.fold (fun (model, msgs) extMsg ->
                let model, msg = afterCompose extMsg model
                model, msgs @ [ msg ]) (model, [])
            |> batched

    let private updateHome (msg: Msg) (model: Model) : Model * ExternalMsg =
        match msg with
        | FeedMsg feedMsg -> updateFeed AtEnd feedMsg model
        | ColumnFeedMsg (column, feedMsg) -> updateFeed (InColumn column) feedMsg model
        | PageFeedMsg (account, page, feedMsg) ->
            let placement =
                match columnOfPage account page model with
                | Some column -> InColumn column
                | None -> AtEnd
            updateFeed placement feedMsg model
        | OpenPage (account, page, placement) -> openPage account page placement model |> batched
        | ChooseFeed (account, identifier) ->
            let hex = AuthorId.toHex account
            let model =
                { model with
                    HomeFeeds =
                        match identifier with
                        | Some identifier -> model.HomeFeeds |> Map.add hex identifier
                        | None -> model.HomeFeeds |> Map.remove hex }
            let page = FeedPage (homeFeed account model)
            let model, msgs =
                match columnOfPage account HomePage model with
                // In place of the feed it showed, which goes in no Back: the Home is what it shows
                | Some column ->
                    let model, watched =
                        withColumns (model.Columns |> List.map (fun shown -> if shown.Id = column then { shown with Page = page } else shown)) model
                    reveal column model, watched
                | None -> openColumnAs (Some account) AtEnd page model
            model, batchOf (msgs @ [ HomeFeedChosen (account, identifier) ])
        | OpenAppSettings placement -> openAppSettings placement model |> batched

        | CloseColumn column ->
            match model.Columns |> List.tryFind (fun shown -> shown.Id = column) with
            | Some closing ->
                let closed, msgs = withColumns (model.Columns |> List.filter (fun shown -> shown.Id <> column)) model
                // A note's info it showed is the feed's: the feed forgets it
                let closed, infoMsg =
                    if closing.Page :: closing.Back |> List.exists isInfo then updateFeed AtEnd Feed.CloseEventInfo closed
                    else closed, NoOp
                // The column shown alone closed: the others show again
                { closed with Maximized = maximized closed }, batchOf (msgs @ [ infoMsg ])
            | None -> model, NoOp

        // The columns that act as the account close: its feed and pages, and what was opened
        // from them. App settings stays, acting as the first account left. The other columns
        // forget its pages in their Back and the cards set to act as it, the compose box writes
        // as the first account left that can publish, and a zap it was paying closes. Without
        // an account left, the welcome screen shows.
        | AccountRemoved (account, left) ->
            let model = { model with HomeFeeds = model.HomeFeeds |> Map.remove (AuthorId.toHex account) }
            let isRemoved = AuthorId.equals account
            let isItsPage (page: Page) = match page with MenuPage (shown, _) -> isRemoved shown | _ -> false
            let isAppSettings (page: Page) = match page with AppSettingsPage -> true | _ -> false
            let closes (column: Column) = isItsPage column.Page || (isAccount account column && not (isAppSettings column.Page))
            let closing, kept = model.Columns |> List.partition closes
            let kept =
                kept
                |> List.map (fun column ->
                    let back = column.Back |> List.filter (isItsPage >> not)
                    let onBehalfOf = column.Acting.OnBehalfOf |> Map.filter (fun _ other -> not (isRemoved other))
                    // The same instance while it does not change: the feed compares it by reference
                    let acting =
                        if isAccount account column then { column.Acting with Account = List.tryHead left; OnBehalfOf = onBehalfOf }
                        elif onBehalfOf.Count = column.Acting.OnBehalfOf.Count then column.Acting
                        else { column.Acting with OnBehalfOf = onBehalfOf }
                    if back.Length = column.Back.Length && obj.ReferenceEquals(acting, column.Acting) then column
                    else { column with Back = back; Acting = acting })
            let kept, nextColumnId =
                if left.IsEmpty then
                    { Id = model.NextColumnId; Page = WelcomePage; Back = []; Acting = Feed.Actor.none } :: kept, model.NextColumnId + 1
                else kept, model.NextColumnId
            let writer = left |> List.tryFind (fun other -> Feed.canPublishAs other model.Feed)
            let zap, zapMsgs =
                match model.Zap with
                | Some zap when isRemoved zap.Account -> None, [ ZapClosed zap.Id ]
                | zap -> zap, []
            let removed, msgs =
                withColumns kept
                    { model with NextColumnId = nextColumnId; Compose = Compose.withoutAccount account writer model.Compose; Zap = zap }
            // A note's info a closed column showed is the feed's: the feed forgets it
            let removed, infoMsg =
                if closing |> List.exists (pagesIn >> List.exists isInfo) then updateFeed AtEnd Feed.CloseEventInfo removed
                else removed, NoOp
            { removed with Maximized = maximized removed }, batchOf (msgs @ zapMsgs @ [ infoMsg ])

        | ArticleEdited article ->
            let key = FeedEvent.listKey article
            let edited (page: Page) =
                match page with
                // Its thread shows the new version, which App then watches in place of the old one
                | ThreadPage thread when thread.Note.Article.IsSome && FeedEvent.listKey thread.Note = key ->
                    ThreadPage { thread with Note = article; SeenOn = [] }
                | NotesPage list ->
                    let updated, _ = NoteList.update (NoteList.ArticleEdited article) list
                    if obj.ReferenceEquals(updated, list) then page else NotesPage updated
                | page -> page
            // A column that shows it nowhere stays as it is, and is not drawn again
            let columns =
                model.Columns
                |> List.map (fun column ->
                    let page, back = edited column.Page, List.map edited column.Back
                    if obj.ReferenceEquals(page, column.Page) && List.forall2 (fun a b -> obj.ReferenceEquals(a, b)) back column.Back then column
                    else { column with Page = page; Back = back })
            withColumns columns model |> batched

        | GoBack column ->
            match model.Columns |> List.tryFind (fun shown -> shown.Id = column) with
            | Some ({ Back = previous :: earlier } as shown) ->
                let back = { shown with Page = previous; Back = earlier }
                withColumns (model.Columns |> List.map (fun other -> if other.Id = column then back else other)) model |> batched
            | _ -> model, NoOp

        | ToggleMaximized column ->
            match maximized model with
            // The others show again, around it
            | Some shown when shown = column -> { reveal column model with Maximized = None }, NoOp
            | _ when (pageOf column model).IsSome && model.Columns.Length > 1 ->
                { model with Maximized = Some column }, NoOp
            | _ -> model, NoOp

        | MoveColumn (column, index) ->
            match model.Columns |> List.tryFindIndex (fun shown -> shown.Id = column) with
            | Some from when from <> index ->
                let others = List.removeAt from model.Columns
                { model with Columns = List.insertAt (min index others.Length |> max 0) model.Columns[from] others }, NoOp
            | _ -> model, NoOp

        | ThreadMsg (column, subMsg) ->
            match pageOf column model with
            | Some (ThreadPage thread) ->
                let thread, Thread.NoOp = Thread.update subMsg thread
                withPage column (ThreadPage thread) model, NoOp
            | _ -> model, NoOp

        | AuthorMsg (column, subMsg) ->
            match pageOf column model with
            | Some (AuthorPage page) ->
                let page, extMsg = Author.update subMsg page
                let model = withPage column (AuthorPage page) model
                // What the page changes is the account's of its column
                let account = model.Columns |> List.tryFind (fun shown -> shown.Id = column) |> Option.bind accountOf
                match extMsg, account with
                | Author.NoOp, _ -> model, NoOp
                | Author.OpenAuthor (author, opening), _ ->
                    openColumn (placementOf column opening) (AuthorPage (Author.init author)) model |> batched
                | Author.ShowNotes (source, opening), _ ->
                    openColumn (placementOf column opening) (NotesPage (NoteList.init source)) model |> batched
                // Their feed, as the column's account
                | Author.ShowFeedOf (author, opening), _ ->
                    openColumn (placementOf column opening) (FeedPage (Follows author)) model |> batched
                | Author.FollowChanged (author, follow), Some account -> model, ChangeFollow (account, author, follow)
                | Author.MuteChanged (author, mute), Some account -> model, ChangeMute (account, MuteList.author author, mute)
                // The account's Messages opens from the page, on its room with them
                | Author.MessageTo (author, opening), Some account ->
                    let model, msgs = openPage account MessagesPage (placementOf column opening) model
                    model, batchOf (msgs @ [ MessageTo (account, author) ])
                | (Author.FollowChanged _ | Author.MuteChanged _ | Author.MessageTo _), None -> model, NoOp
            | _ -> model, NoOp

        | NotesMsg (column, subMsg) ->
            match pageOf column model with
            | Some (NotesPage page) ->
                let page, extMsg = NoteList.update subMsg page
                let model = withPage column (NotesPage page) model
                match extMsg with
                | NoteList.Load (source, until) -> model, LoadNotes (column, source, until)
                | NoteList.NoOp -> model, NoOp
            | _ -> model, NoOp

        | RelayMsg (column, subMsg) ->
            match pageOf column model with
            | Some (RelayPage page) ->
                let page, extMsg = RelayPage.update subMsg page
                let model = withPage column (RelayPage page) model
                match extMsg with
                | RelayPage.ShowNotesOn (relay, opening) ->
                    openColumn (placementOf column opening) (NotesPage (NoteList.init (OnRelay relay))) model |> batched
                | RelayPage.ChangeAccountRelay (url, add) ->
                    match model.Columns |> List.tryFind (fun shown -> shown.Id = column) |> Option.bind accountOf with
                    | Some account -> model, ChangeAccountRelay (account, url, add)
                    | None -> model, NoOp
                | RelayPage.NoOp -> model, NoOp
            | _ -> model, NoOp

        | ListMsg (column, subMsg) ->
            match pageOf column model with
            | Some (ListPage page) ->
                let page, ListPage.NoOp = ListPage.update subMsg page
                withPage column (ListPage page) model, NoOp
            | _ -> model, NoOp

        | ImageMsg subMsg ->
            match model.Viewer with
            | Some (PictureViewer page) ->
                let page, extMsg = ImageViewer.update subMsg page
                match extMsg with
                | ImageViewer.Close -> { model with Viewer = None }, NoOp
                | ImageViewer.Load url -> { model with Viewer = Some (PictureViewer page) }, LoadPicture url
                | ImageViewer.NoOp -> { model with Viewer = Some (PictureViewer page) }, NoOp
            | _ -> model, NoOp

        | VideoMsg subMsg ->
            match model.Viewer with
            | Some (VideoViewer page) ->
                let _, extMsg = VideoPlayer.update subMsg page
                match extMsg with
                | VideoPlayer.Close -> { model with Viewer = None }, NoOp
            | _ -> model, NoOp

        | ProfileUpdated (authorBytes, profile) ->
            // Forward to Feed's profile cache
            let newFeed, _ = Feed.update (Feed.ProfileUpdated (authorBytes, profile)) model.Feed
            { model with Feed = newFeed }, NoOp

        | ZapMsg subMsg ->
            match model.Zap with
            | Some zap ->
                match ZapDialog.update subMsg zap with
                | zap, ZapDialog.Closed -> { model with Zap = None }, ZapClosed zap.Id
                | zap, ZapDialog.AskInvoice -> { model with Zap = Some zap }, AskZapInvoice zap
                | zap, ZapDialog.NoOp -> { model with Zap = Some zap }, NoOp
            | None -> model, NoOp

        | ComposeMsg composeMsg ->
            let compose, extMsg = Compose.update (fun account -> Feed.canPublishAs account model.Feed) composeMsg model.Compose
            let model = if obj.ReferenceEquals(compose, model.Compose) then model else { model with Compose = compose }
            afterCompose extMsg model

    /// `updateHome`, after which the feed knows whether its column is open: one that closed drops
    /// its notes
    let update (msg: Msg) (model: Model) : Model * ExternalMsg =
        let model, extMsg = updateHome msg model
        withFeedShown model, extMsg
