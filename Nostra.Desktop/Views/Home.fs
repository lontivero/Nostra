namespace Nostra.Desktop

open Avalonia
open Avalonia.Controls
open Avalonia.Controls.Primitives
open Avalonia.Controls.Primitives.PopupPositioning
open Avalonia.Controls.Shapes
open Avalonia.FuncUI.Builder
open Avalonia.FuncUI.DSL
open Avalonia.FuncUI.Types
open Avalonia.Input
open Avalonia.Layout
open Avalonia.Media
open Avalonia.VisualTree
open Nostra
open Nostra.Desktop.Infrastructure
open Nostra.Desktop.Store
open Styles

module Home =

    /// What a column of Home's shows
    type Page =
        /// The feed of an account: the notes of the authors it follows. It is the account shown,
        /// the one Ndk gives the app the notes of, and it changes with it (`withAccount`).
        | FeedPage of account: AuthorId
        /// The welcome screen, with the form to add an account: Home's column while there is no
        /// account, which turns into the account's feed once one is added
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
        /// A page of the sidebar's menu other than Home (Articles, Notifications, Messages,
        /// Bookmarks, Search, Settings), one column each at most. Its model is App's, which
        /// draws it (`view`'s `menuPage`).
        | MenuPage of AppPage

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

    /// A picture or video pasted in the compose box, dropped on it or chosen, on its way to the
    /// account's media servers
    type Upload = {
        Id: int
        /// What it is: its file's name, or "a picture", and its size
        Label: string
        /// Why it was not uploaded; None while it is uploading
        Failure: string option
    }

    type Model = {
        Feed: Feed.Model
        /// Whom the account shown follows, by public key bytes: its follow list, which App sets
        FollowedAuthors: Set<byte[]>
        ComposeText: string
        // What was pasted in the compose box, dropped on it or chosen, and is being uploaded, or
        // could not be
        Uploads: Upload list
        NextUploadId: int
        // Files are dragged over the compose box: it shows they can be dropped
        DraggingFiles: bool
        // The files uploaded for the compose box: the note says what each it links to is (imeta)
        Uploaded: Blossom.BlobDescriptor list
        // The note the compose box answers, when it is writing a reply
        ReplyingTo: FeedEvent option
        // Whether the compose box is shown above the feed, in place of the button that opens it
        ComposerOpen: bool
        // The height of the compose box's text, which the user can drag
        ComposerHeight: float
        // The "@name" being typed in the compose box, and the authors listed for it
        Mention: Mentions.State option
        // Whether the compose box shows how the note will look, as it is typed. Kept for the
        // next note.
        ComposerPreview: bool
        // The bits of proof of work (NIP-13) of the note being written, when they were changed in
        // the compose box. None: the account's, from Settings > Content.
        ComposerProofOfWork: int option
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
    }

    type Msg =
        // A message of the feed's from App: what it opens goes after every column
        | FeedMsg of Feed.Msg
        // A message of a column's cards (the feed's too): what it opens goes in that column, in
        // place of what it shows, or right of it (`Feed.OpenRight`)
        | ColumnFeedMsg of column: int * Feed.Msg
        // A message of the cards of a page of the sidebar's menu, from App: what it opens goes
        // in the page's column or right of it, as `ColumnFeedMsg`'s (after every column when it
        // is not open)
        | PageFeedMsg of page: AppPage * Feed.Msg
        // A page of the sidebar's menu is wanted: it opens where `Placement` says, or its column
        // scrolls into view when it is open. Home's is the feed's, or the welcome screen's while
        // there is no account.
        | OpenPage of page: AppPage * Placement
        // The ✕ of a column
        | CloseColumn of int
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
        /// The accounts the account shown follows, from its follow list
        | SetFollowed of AuthorId list
        | ProfileUpdated of byte[] * UserProfile
        | OpenComposer
        | ResizeComposer of height: float
        | UpdateComposeText of string
        // Publishes the note or reply and closes the compose box
        | SendNote
        // Clears and closes the compose box
        | CancelCompose
        // Takes a quoted note (or an article quoted by its address) out of the text
        | RemoveQuote of Content.ContentPart
        // Turns the reply back into a note, keeping its text
        | CancelReply
        // A note or reply that could not be published goes back into the compose box, which opens
        | RestoreDraft of string * FeedEvent option * Blossom.BlobDescriptor list * proofOfWork: int option
        // A picture or video pasted in the compose box, dropped on it or chosen in the file dialog,
        // or why it cannot be uploaded, with what it is called then (see ClipboardMedia)
        | MediaAdded of what: string * Result<ClipboardMedia.Media, string>
        // Files are dragged over the compose box (true), or were taken away or dropped (false)
        | FilesDragged of bool
        // The app's answer: what the server that took the file says of it, or why none did
        | MediaUploaded of id: int * Result<Blossom.BlobDescriptor, string>
        // Takes away the message of an upload that failed
        | DismissUpload of int
        // The "@name" at the compose box's caret, being typed; None: the caret is at none
        | MentionTyped of Mentions.Typed option
        // The arrow keys move the author picked in the list by that many places
        | MoveMentionChoice of int
        // Escape closes the list until another "@" is typed
        | DismissMention
        // Shows or hides how the note will look
        | ToggleComposerPreview
        // The bits of proof of work the note being written gets
        | SetComposerProofOfWork of bits: int
        // Stops computing the proof of work of an event, which is then not published
        | CancelMining of id: int

    type ExternalMsg =
        | NoOp
        /// The account follows an author (true) or no longer: its follow list changes
        | ChangeFollow of AuthorId * follow: bool
        /// The account adds a relay to its relay list (true) or takes it out
        | ChangeAccountRelay of string * add: bool
        /// The account mutes an author or a thread (true) or no longer: its mute list changes
        | ChangeMute of MuteList.Item * mute: bool
        /// The account bookmarks a note (true) or no longer: its bookmarks change
        | ChangeBookmark of BookmarkList.Item * bookmarked: bool
        | RequestProfile of AuthorId
        | RequestEvents of EventId list
        // Articles notes quote by their address: their author, "d" tag and the relays the naddr names
        | RequestArticles of (AuthorId * string * string list) list
        // With the proof of work the compose box gave it, if it changed it
        | PublishNote of string * media: Blossom.BlobDescriptor list * proofOfWork: int option
        | PublishReply of parent: FeedEvent * content: string * media: Blossom.BlobDescriptor list * proofOfWork: int option
        // Stops computing the proof of work of an event (see `Mining`)
        | StopMining of id: int
        // A file pasted in the compose box is to be uploaded to the account's media servers
        | UploadMedia of id: int * ClipboardMedia.Media
        | Repost of FeedEvent
        // A reaction to a note is to be published (NIP-25), once the account's earlier ones to it
        // are deleted (NIP-09)
        | React of FeedEvent * content: string * emojiPicture: string option * replacing: Reaction list
        // The account's reactions to a note are to be deleted (NIP-09)
        | Unreact of Reaction list
        // A reply was started: what it takes to deliver it can be fetched while it is written
        | PrepareReply of FeedEvent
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
        // An author's feed is wanted, as if their account were added, without adding it: Home's
        // column, when it is closed, opens where `Placement` says
        | ViewFeedOf of AuthorId * Placement
        // A private message to an author: Messages, opened from their page, shows their room
        | MessageTo of AuthorId
        // A column's notes are wanted: the newest, or those posted until a time
        | LoadNotes of column: int * NoteSource * until: System.DateTime option
        // A picture is wanted at its full size, for the image viewer
        | LoadPicture of string
        // The column of a list of notes was closed
        | UnwatchNotes of column: int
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
        | Feed.RequestEvents eventIds -> RequestEvents eventIds
        | Feed.RequestArticles articles -> RequestArticles articles
        | Feed.RequestUrlPreview url -> RequestUrlPreview url
        | Feed.StartReply parent -> PrepareReply parent
        | Feed.RequestRepost note -> Repost note
        | Feed.React (note, content, picture, replacing) -> React (note, content, picture, replacing)
        | Feed.Unreact reactions -> Unreact reactions
        | Feed.BookmarkChanged (note, bookmarked) -> ChangeBookmark (note, bookmarked)
        | Feed.MuteWanted item -> ChangeMute (item, true)
        | Feed.EventInfoShown note -> WatchEventInfo note
        | Feed.InspectWanted eventId -> InspectEvent (placement, eventId)
        | Feed.ListWanted eventId -> ShowList (placement, eventId)
        | Feed.EventInfoClosed -> UnwatchEventInfo
        | Feed.StartQuote _ | Feed.OpenLinked _ | Feed.OpenThread _ | Feed.OpenAuthor _ | Feed.OpenImages _
        | Feed.OpenVideo _ | Feed.OpenHashtag _ | Feed.OpenNotes _ | Feed.OpenRelay _ | Feed.OpenList _ -> NoOp
        | Feed.Batch feedMsgs -> Batch (List.map (fromFeed placement) feedMsgs)

    /// Home with the welcome screen alone: App gives it the account shown, if any, whose feed
    /// then takes its place (`withAccount`)
    let init () = {
        Feed = Feed.init ()
        FollowedAuthors = Set.empty
        ComposeText = ""
        Uploads = []
        NextUploadId = 0
        DraggingFiles = false
        Uploaded = []
        ReplyingTo = None
        ComposerOpen = false
        ComposerHeight = 130.0
        Mention = None
        ComposerPreview = false
        ComposerProofOfWork = None
        Columns = [ { Id = 0; Page = WelcomePage; Back = [] } ]
        NextColumnId = 1
        Viewer = None
        LinkPlacement = None
        Revealed = 0, 0
        Maximized = None
    }

    /// The threads the columns show, each with its column's id: App keeps them up to date
    let threads (model: Model) =
        model.Columns |> List.choose (fun column -> match column.Page with ThreadPage thread -> Some (column.Id, thread) | _ -> None)

    /// The authors' pages the columns show, each with its column's id: App keeps them up to date
    let authors (model: Model) =
        model.Columns |> List.choose (fun column -> match column.Page with AuthorPage page -> Some (column.Id, page) | _ -> None)

    /// The column shown alone, in the whole width, if one is (`Maximized`)
    let private maximized (model: Model) =
        model.Maximized |> Option.filter (fun column -> model.Columns |> List.exists (fun shown -> shown.Id = column))

    /// Whether Home wants the sidebar's room for its columns: more than two shown
    let wantsRoom (model: Model) = (maximized model).IsNone && model.Columns.Length > 2

    /// Whether a page is Home's, the sidebar's first: the feed of the account shown, or the
    /// welcome screen while there is none
    let private isHome = function FeedPage _ | WelcomePage -> true | _ -> false

    /// Home's page for the account shown: its feed, or the welcome screen without one
    let private homeOf (account: AuthorId option) =
        match account with
        | Some account -> FeedPage account
        | None -> WelcomePage

    /// The page a column shows, then the pages of its Back, the latest first
    let private pagesIn (column: Column) = column.Page :: column.Back

    /// The account whose feed a column shows, or keeps in its Back: a page shown in place of the
    /// feed covers it, and the feed waits there with its notes and its subscription, to be shown
    /// again as it was
    let feedAccount (model: Model) =
        model.Columns |> List.tryPick (pagesIn >> List.tryPick (function FeedPage account -> Some account | _ -> None))

    /// The column of a page of the sidebar's menu, if it is open: Home's is the feed's, or the
    /// welcome screen's
    let columnOfPage (page: AppPage) (model: Model) =
        match page with
        | HomePage -> model.Columns |> List.tryPick (fun column -> if isHome column.Page then Some column.Id else None)
        | _ -> model.Columns |> List.tryPick (fun column -> match column.Page with MenuPage shown when shown = page -> Some column.Id | _ -> None)

    /// Whether a page of the sidebar's menu has its column
    let showsPage (page: AppPage) (model: Model) = (columnOfPage page model).IsSome

    /// The pages of the sidebar's menu that are open: those whose columns show them, and Home's
    /// while a column keeps the feed in its Back too (see `feedAccount`)
    let pagesShown (model: Model) =
        let home = model.Columns |> List.exists (pagesIn >> List.exists isHome)
        model.Columns
        |> List.choose (fun column -> match column.Page with MenuPage page -> Some page | _ -> None)
        |> List.append (if home then [ HomePage ] else [])
        |> Set.ofList

    /// Home with the feed told whether it is open, shown or in a column's Back: closed, it lists no notes
    let private withFeedShown (model: Model) =
        let feed = Feed.withShown (feedAccount model).IsSome model.Feed
        if obj.ReferenceEquals(feed, model.Feed) then model else { model with Feed = feed }

    /// Whether a file pasted in the compose box is still uploading
    let isUploading (model: Model) = model.Uploads |> List.exists (fun upload -> upload.Failure.IsNone)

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
              | FeedPage _ | WelcomePage | ThreadPage _ | NotesPage _ | MenuPage _ -> () ]

    let private batchOf = function
        | [] -> NoOp
        | [ msg ] -> msg
        | msgs -> Batch msgs

    let private batched (model: Model, msgs: ExternalMsg list) = model, batchOf msgs

    /// What a page shows, as a text: two pages that show the same have the same. A column's
    /// controls are made anew when its page shows something else (`pageView`), and App asks for
    /// what the new page shows (`watchChanges`).
    let private pageKey (page: Page) =
        match page with
        | FeedPage _ -> "feed"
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
        | MenuPage page -> $"menu:{page}"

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
                  | FeedPage _ | WelcomePage | RelayPage _ | ListPage _ | InfoPage | MenuPage _ -> ()
          for column in after do
              if changed column shownBefore then
                  match column.Page with
                  | ThreadPage thread -> WatchThread (column.Id, thread.Note)
                  | AuthorPage page -> WatchAuthor (column.Id, page.Author)
                  | NotesPage page -> LoadNotes (column.Id, page.Source, page.AskedUntil)
                  | RelayPage page -> WatchRelay page.Url
                  | FeedPage _ | WelcomePage | ListPage _ | InfoPage | MenuPage _ -> () ]

    /// The pages that are shown in one place at most: Home's, each of the menu's and Event Info
    let private singleKey (page: Page) =
        match page with
        | FeedPage _ | WelcomePage -> Some "home"
        | MenuPage page -> Some $"menu:{page}"
        | InfoPage -> Some "info"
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

    /// Whether two pages show the same: a column is not opened beside one that shows it already
    let private showSame (a: Page) (b: Page) = pageKey a = pageKey b

    /// Home with `page` opened where `placement` says, and what App must ask for it: in place of
    /// what a column shows, which its Back keeps, or in a new column right of one, or after every
    /// column (see `placeFor`; also when the column it was asked from closed meanwhile). When the
    /// column it was opened from, or the one right of where it would go, shows the same already,
    /// that one scrolls into view instead.
    let private openColumn (placement: Placement) (page: Page) (model: Model) =
        let inColumn =
            match placement with
            | InColumn column -> model.Columns |> List.tryFind (fun shown -> shown.Id = column)
            | RightOf _ | AtEnd -> None
        match inColumn with
        | Some column when showSame column.Page page -> reveal column.Id model, []
        | Some column ->
            let replaced = { column with Page = page; Back = column.Page :: column.Back }
            withColumns (model.Columns |> List.map (fun shown -> if shown.Id = column.Id then replaced else shown)) (reveal column.Id model)
        | None ->
            let origin =
                match placement with
                | InColumn column | RightOf column -> Some column
                | AtEnd -> None
            let index = placeFor origin model.Columns
            let beside = [ if index > 0 then model.Columns[index - 1]
                           if index < model.Columns.Length then model.Columns[index] ]
            match beside |> List.tryFind (fun column -> showSame column.Page page) with
            | Some shown -> reveal shown.Id model, []
            | None ->
                let column = { Id = model.NextColumnId; Page = page; Back = [] }
                withColumns (List.insertAt index column model.Columns) (reveal column.Id { model with NextColumnId = column.Id + 1 })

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

    /// Home with the column of a page of the sidebar's menu: it scrolls into view when it is
    /// open, else it opens where `placement` says. Home's is the feed of the account shown, or
    /// the welcome screen without one.
    let private openPage (page: AppPage) (placement: Placement) (model: Model) =
        match columnOfPage page model with
        | Some column -> reveal column model, []
        | None when page = HomePage -> openColumn placement (homeOf model.Feed.Account) model
        | None -> openColumn placement (MenuPage page) model

    /// Whether a page stays for another account: Home's and the menu's pages, which show the
    /// account shown, whichever it is
    let private staysForAnotherAccount (page: Page) =
        match page with
        | FeedPage _ | WelcomePage | MenuPage _ -> true
        | ThreadPage _ | AuthorPage _ | NotesPage _ | RelayPage _ | ListPage _ | InfoPage -> false

    /// Home for another account: its feed and follows are dropped, and so is the draft, which
    /// must not be published as the other account. Its columns keep only Home's and the menu's
    /// pages, in their order: a column shows the last it showed of them, and closes without
    /// one. App closed what it asked for the others. The feed's column, if open, shows the next
    /// account's once App gives it (`withAccount`).
    let forAnotherAccount (model: Model) =
        let columns =
            model.Columns
            |> List.choose (fun column ->
                match column.Page :: column.Back |> List.filter staysForAnotherAccount with
                | page :: back -> Some { column with Page = page; Back = back }
                | [] -> None)
        { init () with
            Feed = Feed.forAnotherAccount model.Feed
            ComposerPreview = model.ComposerPreview
            Columns = columns
            NextColumnId = model.NextColumnId
            Revealed = model.Revealed
            Maximized = model.Maximized |> Option.filter (fun column -> columns |> List.exists (fun kept -> kept.Id = column)) }
        |> withFeedShown

    /// Home for the account shown (None: there is none): Home's column, if open, shows its feed,
    /// or the welcome screen, where it is (a column's Back too). Closed, it stays closed.
    let withAccount (account: AuthorId option) (model: Model) =
        let home = homeOf account
        let samePage (page: Page) =
            match page, home with
            | FeedPage shown, FeedPage account -> AuthorId.equals shown account
            | WelcomePage, WelcomePage -> true
            | _ -> false
        let forAccount (page: Page) = if isHome page && not (samePage page) then home else page
        let columns =
            model.Columns
            |> List.map (fun column ->
                if List.forall samePage (List.filter isHome (column.Page :: column.Back)) then column
                else { column with Page = forAccount column.Page; Back = List.map forAccount column.Back })
        { model with Columns = columns } |> withFeedShown

    /// What a text quotes, each once, in the order it quotes them: notes, and events by their
    /// address (naddr). Read as a note is, as Markdown: a link to a note cites it, and quotes nothing.
    let private quotedIn (text: string) =
        Markdown.parts (Markdown.parse text)
        |> List.choose (fun part -> Feed.quoteKey part |> Option.map (fun key -> key, part))
        |> List.distinctBy (fst >> System.Convert.ToHexString)
        |> List.map snd

    /// The links of a text that get a preview card and are typed to their end: something
    /// follows them, a space or a new line. A link being typed is not fetched at each letter.
    let private finishedPreviewUrls (text: string) =
        Feed.previewUrlsOf text
        |> List.filter (fun url -> System.Text.RegularExpressions.Regex.IsMatch(text, System.Text.RegularExpressions.Regex.Escape url + @"\s"))

    let private quotes (eventId: EventId) (text: string) =
        let key = EventId.toBytes eventId
        quotedIn text |> List.exists (fun quoted -> Feed.quoteKey quoted = Some key)

    // A reference to a note in a text (NIP-21), with the blank lines or the spaces before it. Not
    // where a link goes ("[↗](nostr:...)"): the link stays.
    let private noteReference =
        System.Text.RegularExpressions.Regex(@"(?:(?:\r?\n)+|[ \t]+)?(?<!\]\()\bnostr:(?:note|nevent|naddr)1\w+\b", System.Text.RegularExpressions.RegexOptions.Compiled)

    /// The text without its references to what it quotes (`quotedIn`'s part)
    let private withoutQuote (quote: Content.ContentPart) (text: string) =
        let key = Feed.quoteKey quote
        noteReference.Replace(text, fun reference ->
            let written = Content.parseContent (reference.Value.Trim())
            match written with
            | [ part ] when key.IsSome && Feed.quoteKey part = key -> ""
            | _ -> reference.Value)

    /// What Home does with what the feed asks, from where what it opens goes: it opens pages,
    /// the viewers and the compose box, and passes the rest on to App
    let rec private afterFeed (placement: Placement) (extMsg: Feed.ExternalMsg) (model: Model) : Model * ExternalMsg list =
        match extMsg with
        | Feed.Batch extMsgs ->
            extMsgs
            |> List.fold (fun (model, msgs) extMsg ->
                let model, more = afterFeed placement extMsg model
                model, msgs @ more) (model, [])
        | Feed.StartReply parent -> { model with ReplyingTo = Some parent; ComposerOpen = true }, [ fromFeed placement extMsg ]
        // Added under what was written, unless quoted already, with an empty line above it
        // to write in: the caret starts there
        | Feed.StartQuote note when quotes note.Id model.ComposeText -> { model with ComposerOpen = true }, []
        | Feed.StartQuote note ->
            let text = model.ComposeText.TrimEnd() + "\n\n" + Feed.quoteReference model.Feed note
            { model with ComposeText = text; ComposerOpen = true }, []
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
                | _ -> { model with Feed = feed }
            afterFeed placement extMsg model |> batched

    let private updateHome (msg: Msg) (model: Model) : Model * ExternalMsg =
        match msg with
        | FeedMsg feedMsg -> updateFeed AtEnd feedMsg model
        | ColumnFeedMsg (column, feedMsg) -> updateFeed (InColumn column) feedMsg model
        | PageFeedMsg (page, feedMsg) ->
            let placement =
                match columnOfPage page model with
                | Some column -> InColumn column
                | None -> AtEnd
            updateFeed placement feedMsg model
        | OpenPage (page, placement) -> openPage page placement model |> batched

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
                match extMsg with
                | Author.NoOp -> model, NoOp
                | Author.OpenAuthor (author, opening) ->
                    openColumn (placementOf column opening) (AuthorPage (Author.init author)) model |> batched
                | Author.ShowNotes (source, opening) ->
                    openColumn (placementOf column opening) (NotesPage (NoteList.init source)) model |> batched
                | Author.FollowChanged (author, follow) -> model, ChangeFollow (author, follow)
                | Author.MuteChanged (author, mute) -> model, ChangeMute (MuteList.author author, mute)
                | Author.ShowFeedOf (author, opening) -> model, ViewFeedOf (author, placementOf column opening)
                // Messages opens from the page, on the room with them
                | Author.MessageTo (author, opening) ->
                    let model, msgs = openPage MessagesPage (placementOf column opening) model
                    model, batchOf (msgs @ [ MessageTo author ])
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
                | RelayPage.ChangeAccountRelay (url, add) -> model, ChangeAccountRelay (url, add)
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

        | SetFollowed authors ->
            let followed = authors |> List.map NostrService.authorIdToBytes |> Set.ofList
            // The feed's cards mark the pictures of the authors followed
            { model with FollowedAuthors = followed; Feed = { model.Feed with Followed = followed } }, NoOp

        | ProfileUpdated (authorBytes, profile) ->
            // Forward to Feed's profile cache
            let newFeed, _ = Feed.update (Feed.ProfileUpdated (authorBytes, profile)) model.Feed
            { model with Feed = newFeed }, NoOp

        // A note is signed with the account's secret key: the button is disabled without it
        | OpenComposer when not model.Feed.CanPublish -> model, NoOp
        | OpenComposer ->
            { model with ComposerOpen = true }, NoOp

        | ResizeComposer height ->
            { model with ComposerHeight = height }, NoOp

        | UpdateComposeText text ->
            // The notes it quotes that are not loaded are asked for, for their cards
            let feed, quotesMsg = Feed.update (Feed.QuotesWanted (quotedIn text)) model.Feed
            // And the preview's link cards, of the links typed to their end
            let feed, previewsMsg =
                if model.ComposerPreview then Feed.update (Feed.PreviewsWanted (finishedPreviewUrls text)) feed
                else feed, Feed.NoOp
            { model with ComposeText = text; Feed = feed }, fromFeed AtEnd (Feed.Batch [ quotesMsg; previewsMsg ])

        | ToggleComposerPreview ->
            let shown = not model.ComposerPreview
            // Opened: its link cards are fetched, the last link's too
            let feed, extMsg =
                if shown then Feed.update (Feed.PreviewsWanted (Feed.previewUrlsOf model.ComposeText)) model.Feed
                else model.Feed, Feed.NoOp
            { model with ComposerPreview = shown; Feed = feed }, fromFeed AtEnd extMsg

        | RemoveQuote quote ->
            { model with ComposeText = withoutQuote quote model.ComposeText }, NoOp

        | SendNote ->
            // Without the blank lines around it, as a quote leaves above itself
            let text = model.ComposeText.Trim()
            // A file still uploading would be missing from the note
            if text.Length > 0 && not (isUploading model) then
                let media = model.Uploaded |> List.filter (fun file -> text.Contains file.Url)
                let publication =
                    match model.ReplyingTo with
                    | Some parent -> PublishReply (parent, text, media, model.ComposerProofOfWork)
                    | None -> PublishNote (text, media, model.ComposerProofOfWork)
                { model with
                    ComposeText = ""; ReplyingTo = None; ComposerOpen = false; Uploads = []; Uploaded = []; Mention = None
                    ComposerProofOfWork = None },
                publication
            else
                model, NoOp

        | CancelCompose ->
            // An upload still going on is forgotten: its answer finds no upload to finish
            { model with
                ComposeText = ""; ReplyingTo = None; ComposerOpen = false; Uploads = []; Uploaded = []; Mention = None
                ComposerProofOfWork = None },
            NoOp

        | CancelReply ->
            { model with ReplyingTo = None }, NoOp

        | RestoreDraft (text, replyingTo, media, proofOfWork) ->
            { model with
                ComposeText = text; ReplyingTo = replyingTo; ComposerOpen = true; Uploaded = media
                ComposerProofOfWork = proofOfWork },
            NoOp

        | SetComposerProofOfWork bits ->
            { model with ComposerProofOfWork = Some (ProofOfWork.clamp bits) }, NoOp

        | CancelMining id ->
            model, StopMining id

        | MentionTyped None ->
            { model with Mention = None }, NoOp

        | MentionTyped (Some typed) ->
            let mention =
                match model.Mention with
                // The same "@" typed further: the list starts again from the best match, and
                // stays closed if Escape closed it
                | Some mention when mention.Typed.Start = typed.Start ->
                    { mention with Typed = typed; Selected = (if typed.Query = mention.Typed.Query then mention.Selected else 0) }
                | _ -> { Mentions.Typed = typed; Selected = 0; Dismissed = false }
            { model with Mention = Some mention }, NoOp

        | MoveMentionChoice delta ->
            { model with Mention = model.Mention |> Option.map (fun mention -> { mention with Selected = mention.Selected + delta }) }, NoOp

        | DismissMention ->
            { model with Mention = model.Mention |> Option.map (fun mention -> { mention with Dismissed = true }) }, NoOp

        | MediaAdded (what, media) ->
            let id = model.NextUploadId
            let upload, extMsg =
                match media with
                | Ok media -> { Id = id; Label = ClipboardMedia.describe media; Failure = None }, UploadMedia (id, media)
                | Error reason -> { Id = id; Label = what; Failure = Some reason }, NoOp
            { model with Uploads = model.Uploads @ [ upload ]; NextUploadId = id + 1 }, extMsg

        | FilesDragged dragging ->
            { model with DraggingFiles = dragging }, NoOp

        | MediaUploaded (id, result) ->
            match model.Uploads |> List.tryFind (fun upload -> upload.Id = id), result with
            | None, _ -> model, NoOp
            // Its address goes at the end of the text, on a line of its own
            | Some _, Ok file ->
                let text = model.ComposeText.TrimEnd()
                { model with
                    ComposeText = (if text = "" then file.Url else text + "\n" + file.Url)
                    Uploads = model.Uploads |> List.filter (fun upload -> upload.Id <> id)
                    Uploaded = model.Uploaded @ [ file ] },
                NoOp
            | Some _, Error reason ->
                { model with
                    Uploads = model.Uploads |> List.map (fun upload -> if upload.Id = id then { upload with Failure = Some reason } else upload) },
                NoOp

        | DismissUpload id ->
            { model with Uploads = model.Uploads |> List.filter (fun upload -> upload.Id <> id) }, NoOp

    /// `updateHome`, after which the feed knows whether its column is open: one that closed drops
    /// its notes
    let update (msg: Msg) (model: Model) : Model * ExternalMsg =
        let model, extMsg = updateHome msg model
        withFeedShown model, extMsg

    /// What the compose box writes in answer to an event: a reply to a note or a comment (NIP-10,
    /// NIP-22), a comment on an article (NIP-22)
    let private answerName (parent: FeedEvent option) =
        parent |> Option.map (Feed.replyName >> _.ToLowerInvariant()) |> Option.defaultValue "note"

    /// Above the compose box while it writes a reply: the note it answers, or the article's title
    let private replyBanner (parent: FeedEvent) dispatch =
        let name =
            parent.AuthorName
            |> Option.defaultValue ((NostrService.formatAuthorId parent.Author)[..15] + "...")
        let excerpt =
            let oneLine =
                parent.Article
                |> Option.bind _.Title
                |> Option.defaultValue parent.Content
                |> _.ReplaceLineEndings(" ")
            if oneLine.Length > 100 then oneLine.Substring(0, 97) + "..." else oneLine
        let answering = if parent.Kind = Kind.Article then $"Commenting on {name}'s article" else $"Replying to {name}"
        DockPanel.create [
            DockPanel.dock Dock.Top
            DockPanel.margin (Spacing.bottom 8.0)
            DockPanel.children [
                Button.create [
                    Button.dock Dock.Right
                    Button.content "x"
                    Button.padding (Thickness(6.0, 0.0))
                    Button.onClick (fun _ -> dispatch CancelReply)
                ]
                TextBlock.create (Attrs.caption @ Attrs.ellipsisText @ [
                    TextBlock.verticalAlignment VerticalAlignment.Center
                    TextBlock.text $"↩ {answering}: {excerpt}"
                ])
            ]
        ]

    /// The button that opens the compose box floats in the bottom left corner of the feed
    let private composeButtonMargin = Thickness 20.0
    let private composeButtonShadow = BoxShadows(BoxShadow.Parse "0 4 16 0 #A0000000")
    let private composeButtonSize = 56.0

    // The theme gives a hovered or pressed button its own background: these keep the button's
    // color. Each button gets them in its own resources, which cannot be shared with another control.
    let private keepColor (button: Button) =
        button.Resources["ButtonBackgroundPointerOver"] <- Colors.composeButtonHover
        button.Resources["ButtonBackgroundPressed"] <- Colors.composeButtonPressed
        button.Resources["ButtonForegroundPointerOver"] <- Colors.buttonText
        button.Resources["ButtonForegroundPressed"] <- Colors.buttonText

    let private plusSign = lazy (Geometry.Parse "M 0,9 L 18,9 M 9,0 L 9,18")

    /// Disabled, with the reason, without the account's secret key, as every action that needs it
    let private composeButton (canPublish: bool) dispatch =
        Border.create [
            Border.horizontalAlignment HorizontalAlignment.Left
            Border.verticalAlignment VerticalAlignment.Bottom
            Border.margin composeButtonMargin
            Border.cornerRadius (CornerRadius (composeButtonSize / 2.0))
            Border.boxShadows composeButtonShadow
            Border.child (
                Button.create [
                    Button.width composeButtonSize
                    Button.height composeButtonSize
                    Button.padding Spacing.none
                    Button.cornerRadius (CornerRadius (composeButtonSize / 2.0))
                    Button.background Colors.composeButton
                    Button.init keepColor
                    Button.horizontalContentAlignment HorizontalAlignment.Center
                    Button.verticalContentAlignment VerticalAlignment.Center
                    yield! Common.blockedBy (Common.needsSecretKey canPublish "publish notes") "New note"
                    Button.onClick (fun _ -> dispatch OpenComposer)
                    Button.content (
                        Path.create [
                            Path.data plusSign.Value
                            Path.stroke Colors.buttonText
                            Path.strokeThickness 3.0
                            Path.strokeLineCap PenLineCap.Round
                        ]
                    )
                ]
            )
        ]

    // The compose box's text is as tall as the model says, and the box grows around it with what
    // it shows besides: the note it answers, the notes it quotes. The bar along its bottom edge
    // resizes the text:
    // while it is dragged the text follows the pointer, and the height it ends at goes to the model.
    let private composerName = "composer"
    let private composerTextName = "composer-text"
    let private minComposerHeight = 60.0
    // Of the window's height, so the feed stays in view
    let private maxComposerShare = 0.7

    /// A drag of the resize bar: where the pointer and the text's height started
    type private Resize = { StartY: float; StartHeight: float }

    let private resizeCursor = lazy (new Cursor(StandardCursorType.SizeNorthSouth))

    let private named (name: string) (controls: seq<Visual>) =
        controls |> Seq.tryPick (function :? Border as border when border.Name = name -> Some border | _ -> None)

    /// The text the bar resizes, in the compose box the bar is in
    let private composerOf (bar: Border) =
        bar.GetVisualAncestors () |> named composerName
        |> Option.bind (fun composer -> composer.GetVisualDescendants () |> named composerTextName)

    // In the window, so the bar moving with the box does not change it
    let private pointerY (e: PointerEventArgs) (bar: Border) =
        (e.GetPosition (TopLevel.GetTopLevel bar)).Y

    let private resizeBar dispatch =
        let finish (bar: Border) =
            match bar.Tag, composerOf bar with
            | :? Resize, Some composer ->
                bar.Tag <- null
                dispatch (ResizeComposer composer.Height)
            | _ -> bar.Tag <- null
        Border.create [
            Border.dock Dock.Bottom
            Border.height 14.0
            // Transparent rather than none, so the whole bar takes the pointer
            Border.background Brushes.Transparent
            Border.cursor resizeCursor.Value
            ToolTip.tip "Drag to resize"
            Border.onPointerPressed (fun e ->
                match e.Source with
                | :? Border as bar when e.GetCurrentPoint(bar).Properties.IsLeftButtonPressed ->
                    composerOf bar
                    |> Option.iter (fun composer ->
                        bar.Tag <- box { StartY = pointerY e bar; StartHeight = composer.Bounds.Height }
                        e.Pointer.Capture bar
                        e.Handled <- true)
                | _ -> ())
            Border.onPointerMoved (fun e ->
                match e.Source with
                | :? Border as bar ->
                    match bar.Tag, composerOf bar with
                    | :? Resize as resize, Some composer ->
                        let maxHeight = max minComposerHeight ((TopLevel.GetTopLevel bar).Bounds.Height * maxComposerShare)
                        let height = resize.StartHeight + pointerY e bar - resize.StartY
                        composer.Height <- height |> max minComposerHeight |> min maxHeight
                    | _ -> ()
                | _ -> ())
            Border.onPointerReleased (fun e ->
                match e.Source with
                | :? Border as bar ->
                    finish bar
                    e.Pointer.Capture null
                | _ -> ())
            Border.onPointerCaptureLost (fun e ->
                match e.Source with
                | :? Border as bar -> finish bar
                | _ -> ())
            Border.child (
                // The handle, drawn only: the bar takes the pointer
                Border.create [
                    Border.width 40.0
                    Border.height 4.0
                    Border.cornerRadius (CornerRadius 2.0)
                    Border.background Colors.mutedText
                    Border.horizontalAlignment HorizontalAlignment.Center
                    Border.verticalAlignment VerticalAlignment.Center
                    Border.isHitTestVisible false
                ]
            )
        ]

    /// A note the compose box's text quotes (or an event, by its address): its short card, and a
    /// button that takes it out of the text
    let private quotePreview (store: DomainStore) (model: Model) dispatch (quote: Content.ContentPart) : IView =
        let quoted = Feed.quoteKey quote |> Option.bind (fun key -> model.Feed.EventCache |> Map.tryFind key)
        DockPanel.create [
            DockPanel.children [
                Button.create [
                    Button.dock Dock.Right
                    Button.verticalAlignment VerticalAlignment.Top
                    Button.margin (Thickness(6.0, 2.0, 0.0, 0.0))
                    Button.padding (Thickness(6.0, 0.0))
                    Button.content "x"
                    ToolTip.tip "Do not quote it"
                    // The cards shift as one is taken out: the handler follows the quote
                    Button.onClick (
                        (fun _ -> dispatch (RemoveQuote quote)),
                        SubPatchOptions.OnChangeOf (Feed.quoteKey quote |> Option.map System.Convert.ToHexString))
                ]
                Feed.shortQuoteCard (Feed.profileOf store model.Feed) quoted quote 2
            ]
        ]

    // Text that starts a sentence
    let private capitalized (text: string) =
        if text = "" then text else string (System.Char.ToUpperInvariant text[0]) + text.Substring 1

    /// A file pasted in the compose box: uploading, or why it was not uploaded, with an × that
    /// takes the message away
    let private uploadLine (upload: Upload) dispatch : IView =
        match upload.Failure with
        | None ->
            TextBlock.create (Attrs.caption @ Attrs.wrappedText @ [ TextBlock.text $"Uploading: {upload.Label}…" ])
        | Some reason ->
            DockPanel.create [
                DockPanel.children [
                    Button.create [
                        Button.dock Dock.Right
                        Button.content "✕"
                        Button.padding (Thickness(6.0, 0.0))
                        Button.verticalAlignment VerticalAlignment.Top
                        Button.background Brushes.Transparent
                        ToolTip.tip "Dismiss"
                        Button.onClick (fun _ -> dispatch (DismissUpload upload.Id))
                    ]
                    // Not Attrs.caption, which has a foreground: of two, a patch keeps the first
                    TextBlock.create (Attrs.wrappedText @ [
                        TextBlock.fontSize FontSizes.small
                        TextBlock.foreground Colors.error
                        TextBlock.text $"Not uploaded: {upload.Label}. {capitalized (reason.TrimEnd '.')}."
                    ])
                ]
            ]

    /// The authors listed for the "@name" being typed, each with the reference choosing them puts
    /// in the text, and the one picked. None listed once Escape closed the list.
    let private mentionChoices (store: DomainStore) (model: Model) (writeRelaysOf: AuthorId -> string list) =
        match model.Mention with
        | Some mention when not mention.Dismissed ->
            let isFollowed author = model.FollowedAuthors.Contains (AuthorId.toBytes author)
            let shown =
                Feed.knownProfiles store model.Feed
                |> Mentions.suggestions isFollowed mention.Typed.Query
                |> List.map (fun profile ->
                    // With the picture the settings show
                    Feed.profileOf store model.Feed profile.AuthorId |> Option.defaultValue profile,
                    Mentions.reference (writeRelaysOf profile.AuthorId) profile.AuthorId)
            // The arrows go round the list
            let count = max 1 shown.Length
            shown, ((mention.Selected % count) + count) % count
        | _ -> [], 0

    // A preview taller than this scrolls: the feed under the compose box stays in view
    let private maxPreviewHeight = 360.0

    /// The note as it will look, drawn by the feed's own card from the text as it is typed, as
    /// `account` (the account shown) would publish it. It is not a note yet, and takes no clicks:
    /// a click on a card opens its thread.
    let private composePreview (store: DomainStore) (model: Model) (account: AuthorId option) dispatch : IView =
        // Sent trimmed
        let text = model.ComposeText.Trim()
        let card : IView option =
            match account with
            | Some author when model.ComposerPreview && text <> "" ->
                let draft : FeedEvent = {
                    Id = EventId (Array.zeroCreate 32)
                    Author = author
                    AuthorName = None
                    Content = text
                    CreatedAt = System.DateTime.UtcNow
                    Kind = Kind.Text
                    ReplyTo = model.ReplyingTo |> Option.map _.Id
                    Relays = []
                    RawJson = ""
                    ProofOfWork = None
                    // What the note will say of the files uploaded for it
                    Media = model.Uploaded |> List.map Blossom.imetaTag |> Content.mediaOf
                    // The app writes no custom emoji yet
                    Emoji = Map.empty
                    Hashtags = []
                    Root = None
                    Article = None
                    ReplyToAddress = None
                    RootAddress = None
                    RepostedAddress = None }
                let row = Feed.feedRow store model.Feed draft
                // The authors it mentions by name: the row has only those of the feed's cache,
                // and a mention can be chosen among the store's
                let profiles =
                    Content.parseContent text
                    |> List.choose (function Content.MentionPart (mentioned, _) -> Some mentioned | _ -> None)
                    |> List.fold (fun profiles mentioned ->
                        match Feed.profileOf store model.Feed mentioned with
                        | Some profile -> Map.add (AuthorId.toBytes mentioned) profile profiles
                        | None -> profiles) row.Profiles
                // In place of the note's buttons
                let bar =
                    TextBlock.create (Attrs.tinyText @ [
                        TextBlock.text $"Preview of your {answerName model.ReplyingTo}"
                    ])
                Some (Feed.noteCard (FeedMsg >> dispatch) { row with Profiles = profiles } 0 row.Author (Some bar) draft)
            | _ -> None
        Border.create [
            Border.dock Dock.Bottom
            Border.margin (Thickness(0.0, 8.0, 0.0, 0.0))
            Border.isVisible model.ComposerPreview
            Border.child (
                ScrollViewer.create [
                    ScrollViewer.maxHeight maxPreviewHeight
                    // So the wheel scrolls it over the card, which takes no pointer
                    ScrollViewer.background Brushes.Transparent
                    ScrollViewer.verticalScrollBarVisibility ScrollBarVisibility.Auto
                    ScrollViewer.content (
                        match card with
                        | Some card -> Border.create [ Border.isHitTestVisible false; Border.child card ] :> IView
                        | None ->
                            TextBlock.create (Attrs.caption @ [
                                TextBlock.margin (Thickness(0.0, 4.0))
                                TextBlock.text "The note shows here as you type it."
                            ]))
                ])
        ]

    /// Files dropped on the compose box are uploaded as if pasted (`ClipboardMedia.attach`), and
    /// while files are dragged over it, it says they can be dropped (`FilesDragged`). Other things
    /// dragged, such as text, are refused. The drag events start at the control under the
    /// pointer, the text box's too, and bubble up to the compose box: it hears them even when a
    /// control under the pointer handled them.
    let private acceptFileDrops (composer: Border) dispatch =
        DragDrop.SetAllowDrop(composer, true)
        let hasFiles (e: DragEventArgs) = e.DataTransfer.Contains DataFormat.File
        let effectFor (e: DragEventArgs) = if hasFiles e then DragDropEffects.Copy else DragDropEffects.None
        let handle (routedEvent: Interactivity.RoutedEvent<DragEventArgs>) (react: DragEventArgs -> unit) =
            composer.AddHandler(routedEvent, System.EventHandler<DragEventArgs>(fun _ e -> react e), Interactivity.RoutingStrategies.Bubble, true)
        handle DragDrop.DragEnterEvent (fun e ->
            e.DragEffects <- effectFor e
            if hasFiles e then dispatch (FilesDragged true))
        handle DragDrop.DragOverEvent (fun e -> e.DragEffects <- effectFor e)
        // Also when the pointer goes from one control of the compose box to another: the next
        // control's DragEnter follows at once
        handle DragDrop.DragLeaveEvent (fun _ -> dispatch (FilesDragged false))
        handle DragDrop.DropEvent (fun e ->
            dispatch (FilesDragged false)
            e.DragEffects <- effectFor e
            if hasFiles e then
                e.Handled <- true
                match e.DataTransfer.TryGetFiles() with
                | NonNull files -> ClipboardMedia.attach files (MediaAdded >> dispatch) |> ignore
                | Null -> ())

    /// Over the compose box while files are dragged over it. It takes no pointer: the controls
    /// under it still receive the drop, and hand it to the compose box.
    let private dropHint (model: Model) : IView =
        Border.create [
            Border.isVisible model.DraggingFiles
            Border.isHitTestVisible false
            Border.cornerRadius Radius.medium
            Border.borderThickness (Thickness 2.0)
            Border.borderBrush Colors.primaryButton
            Border.background Colors.dropHintBackground
            Border.child (
                TextBlock.create [
                    TextBlock.text "Drop pictures or videos to upload them"
                    TextBlock.fontSize FontSizes.medium
                    TextBlock.horizontalAlignment HorizontalAlignment.Center
                    TextBlock.verticalAlignment VerticalAlignment.Center
                ])
        ]

    /// The button that chooses pictures or videos to upload in a file dialog (the desktop's own,
    /// through its file chooser portal on Linux). Uploads are signed with the account's secret key.
    let private attachButton (canPublish: bool) dispatch : IView =
        Button.create [
            Button.dock Dock.Left
            Button.margin (Thickness(0.0, 0.0, 8.0, 0.0))
            Button.content "Attach"
            yield! Common.blockedBy (Common.needsSecretKey canPublish "upload files")
                "Upload pictures or videos from your disk. You can also paste them, or drop them on the compose box."
            Button.onClick (fun e ->
                match e.Source with
                | :? Visual as button ->
                    match TopLevel.GetTopLevel button with
                    | NonNull window -> ClipboardMedia.pick window.StorageProvider (MediaAdded >> dispatch) |> ignore
                    | Null -> ()
                | _ -> ())
        ]

    /// The bits of proof of work (NIP-13) the note being written gets: the account's, from
    /// Settings > Content, unless changed here for this note
    let private proofOfWorkChoice (model: Model) (defaultBits: int) (canPublish: bool) dispatch : IView =
        StackPanel.create [
            StackPanel.dock Dock.Left
            StackPanel.orientation Orientation.Horizontal
            StackPanel.spacing 6.0
            StackPanel.margin (Thickness(8.0, 0.0, 0.0, 0.0))
            StackPanel.verticalAlignment VerticalAlignment.Center
            // The tooltip shows over the gap between the label and the box too
            StackPanel.background Brushes.Transparent
            ToolTip.tip $"Proof of work (NIP-13): the note's id starts with this many zero bits. Each bit doubles the time it takes to compute. 0 gives none. The account's is {defaultBits}, in Settings > Content."
            StackPanel.children [
                TextBlock.create (Attrs.caption @ [
                    TextBlock.verticalAlignment VerticalAlignment.Center
                    TextBlock.text "PoW"
                ])
                Common.proofOfWorkInput
                    (model.ComposerProofOfWork |> Option.defaultValue defaultBits)
                    canPublish
                    (SetComposerProofOfWork >> dispatch)
            ]
        ]

    /// The events whose proof of work is being computed before they are published, each with
    /// a button that stops it
    let private miningView (mining: Mining list) dispatch : IView =
        StackPanel.create [
            Grid.row 1
            StackPanel.spacing 6.0
            StackPanel.margin (Spacing.bottom 10.0)
            StackPanel.children [
                for work in mining ->
                    Border.create (Attrs.card @ [
                        Border.child (
                            DockPanel.create [
                                DockPanel.children [
                                    Button.create [
                                        Button.dock Dock.Right
                                        Button.margin (Thickness(10.0, 0.0, 0.0, 0.0))
                                        Button.content "Cancel"
                                        ToolTip.tip "Stops computing it: it is not published"
                                        Button.onClick (fun _ -> dispatch (CancelMining work.Id))
                                    ]
                                    StackPanel.create [
                                        StackPanel.spacing 6.0
                                        StackPanel.verticalAlignment VerticalAlignment.Center
                                        StackPanel.children [
                                            TextBlock.create (Attrs.caption @ Attrs.wrappedText @ [
                                                TextBlock.text $"{work.What}: computing its proof of work ({work.Bits} bits) before publishing it…"
                                            ])
                                            ProgressBar.create [ ProgressBar.isIndeterminate true ]
                                        ]
                                    ]
                                ]
                            ]
                        )
                    ])
            ]
        ]

    let private composeAreaView (store: DomainStore) (model: Model) (canPublish: bool) (defaultProofOfWork: int) (account: AuthorId option) (writeRelaysOf: AuthorId -> string list) dispatch =
        let answer = answerName model.ReplyingTo
        let mentioned, picked = mentionChoices store model writeRelaysOf
        Border.create [
            Grid.row 0
            Border.name composerName
            Border.margin (Spacing.bottom 10.0)
            // No bottom padding: the resize bar is the bottom edge
            Border.padding (Thickness(10.0, 10.0, 10.0, 0.0))
            Border.cornerRadius Radius.medium
            Border.background Colors.cardBackground
            Border.init (fun composer -> acceptFileDrops composer dispatch)
            Border.child (
                // The compose box, and over it, while files are dragged over it, what they will do
                Panel.create [
                    Panel.children [
                        DockPanel.create [
                            DockPanel.children [
                                resizeBar dispatch
                                DockPanel.create [
                                    DockPanel.dock Dock.Bottom
                                    DockPanel.margin (Thickness(0.0, 10.0, 0.0, 0.0))
                                    DockPanel.children [
                                        attachButton canPublish dispatch
                                        Button.create [
                                            Button.dock Dock.Left
                                            Button.content (if model.ComposerPreview then "Hide preview" else "Preview")
                                            ToolTip.tip "How the note will look, as you type it"
                                            Button.onClick (fun _ -> dispatch ToggleComposerPreview)
                                        ]
                                        proofOfWorkChoice model defaultProofOfWork canPublish dispatch
                                        StackPanel.create [
                                            StackPanel.orientation Orientation.Horizontal
                                            StackPanel.horizontalAlignment HorizontalAlignment.Right
                                            StackPanel.children [
                                                Button.create [
                                                    Button.content "Cancel"
                                                    Button.margin (Thickness(0.0, 0.0, 10.0, 0.0))
                                                    Button.onClick (fun _ -> dispatch CancelCompose)
                                                ]
                                                Button.create (Attrs.primaryButton @ [
                                                    Button.content $"Send {answer}"
                                                    // A file still uploading would be missing from the note
                                                    yield! Common.blockedUntil (Common.needsSecretKey canPublish "publish notes")
                                                        (model.ComposeText.Trim().Length > 0 && not (isUploading model))
                                                        "Sign it and publish it on your relays"
                                                    Button.onClick (fun _ -> dispatch SendNote)
                                                ])
                                            ]
                                        ]
                                    ]
                                ]
                                // Over the buttons, the note as it will look. Always there, hidden unless
                                // asked for: the text box after it keeps its place, and its caret.
                                composePreview store model account dispatch
                                // Under the text, the notes it quotes. Always there, hidden without any:
                                // the text box after it keeps its place, and its caret.
                                let quoted = quotedIn model.ComposeText
                                StackPanel.create [
                                    StackPanel.dock Dock.Bottom
                                    StackPanel.spacing 4.0
                                    StackPanel.margin (Thickness(0.0, 6.0, 0.0, 0.0))
                                    StackPanel.isVisible (not quoted.IsEmpty)
                                    StackPanel.children [ for quote in quoted -> quotePreview store model dispatch quote ]
                                ]
                                // The files pasted that are uploading, or were not uploaded. Always there too.
                                StackPanel.create [
                                    StackPanel.dock Dock.Bottom
                                    StackPanel.spacing 4.0
                                    StackPanel.margin (Thickness(0.0, 6.0, 0.0, 0.0))
                                    StackPanel.isVisible (not model.Uploads.IsEmpty)
                                    StackPanel.children [ for upload in model.Uploads -> uploadLine upload dispatch ]
                                ]
                                match model.ReplyingTo with
                                | Some parent -> replyBanner parent dispatch
                                | None -> ()
                                // As tall as the model says: the bar resizes it
                                Border.create [
                                    Border.name composerTextName
                                    Border.height model.ComposerHeight
                                    Border.child (
                                        // The text, and the list of authors for the "@name" being typed (see
                                        // Mentions), which the popup shows under the "@"
                                        Panel.create [
                                            Panel.children [
                                                TextBox.create [
                                                    TextBox.acceptsReturn true
                                                    TextBox.textWrapping TextWrapping.Wrap
                                                    TextBox.verticalContentAlignment VerticalAlignment.Top
                                                    TextBox.placeHolderText (if model.ReplyingTo.IsSome then $"Write your {answer}..." else "Type your message here...")
                                                    TextBox.text model.ComposeText
                                                    TextBox.onTextChanged (UpdateComposeText >> dispatch)
                                                    // What the keys act on while the list is shown
                                                    TextBox.tag (nonNull (box ({ Choices = List.map snd mentioned; Selected = picked } : Mentions.Menu)))
                                                    TextBox.init (fun textBox ->
                                                        // The compose box is created each time it opens: typing can start at once
                                                        textBox.Loaded.Add (fun _ -> textBox.Focus () |> ignore)
                                                        // The box pastes text only: a picture or video is uploaded, and its
                                                        // address added to the text
                                                        textBox.PastingFromClipboard.Add (fun e ->
                                                            match TopLevel.GetTopLevel textBox |> Option.ofObj |> Option.bind (fun top -> Option.ofObj top.Clipboard) with
                                                            | Some clipboard ->
                                                                e.Handled <- true
                                                                ClipboardMedia.paste clipboard textBox (MediaAdded >> dispatch) |> ignore
                                                            | None -> ())
                                                        Mentions.watch textBox (MentionTyped >> dispatch) (MoveMentionChoice >> dispatch) (fun () -> dispatch DismissMention))
                                                ]
                                                Popup.create [
                                                    Popup.isOpen (not mentioned.IsEmpty)
                                                    // Drawn in the window: a popup window of its own is placed by
                                                    // screen coordinates, which XWayland reports wrong, and was
                                                    // squeezed to a few pixels to fit the screen it thought it was in
                                                    Popup.shouldUseOverlayLayer true
                                                    // By the "@": Mentions.watch places its rectangle, and puts the
                                                    // list under or above it, as tall as the room there
                                                    Popup.placement PlacementMode.AnchorAndGravity
                                                    Popup.placementAnchor PopupAnchor.BottomLeft
                                                    Popup.placementGravity PopupGravity.BottomRight
                                                    // Kept in the window from side to side
                                                    Popup.placementConstraintAdjustment PopupPositionerConstraintAdjustment.SlideX
                                                    Popup.child (Mentions.listView (Feed.follows model.Feed) mentioned picked)
                                                ]
                                            ]
                                        ])
                                ]
                            ]
                        ]
                        dropHint model
                    ]
                ]
            )
        ]

    /// The feed's head: a column's, without a ✕ (`frame`)
    let private feedHeaderView (model: Model) (frame: Common.ColumnFrame) : IView =
        Common.columnHeader $"Feed ({model.Feed.Events.Length})" [] frame

    /// What an author's or a relay's page shows of the account's lists, and whether they can change
    type AccountLists = {
        /// Why the follow list cannot change now, if it cannot: an author's page disables Follow
        FollowBlocked: string option
        /// The account's relay list
        Relays: RelayList.Relay list
        /// Why the relay list cannot change now, if it cannot: a relay's page disables its button
        RelaysBlocked: string option
        /// Why the mute list cannot change now, if it cannot: an author's page disables Mute
        MuteBlocked: string option
    }

    /// The columns share Home's width, each no narrower than this share of it: more than fit so
    /// scroll sideways
    let private columnMinShare = 0.3

    // The room between two columns, with a line down its middle: wide enough that a column's ✕
    // reads as its own, not as the next column's, whose title starts right after the line
    let private columnGap = 28.0

    let private stripLayout : VirtualList.StripLayout = {
        Gap = columnGap
        Line = Colors.borderColor
        MinShare = columnMinShare
        // A column is dragged by its header
        Handle = Common.columnHandle
        Background = Colors.contentBackground
    }

    /// Scrolls the columns to show this one, once it is laid out
    let private bringIntoView (column: Control) =
        let bring () =
            Avalonia.Threading.Dispatcher.UIThread.Post((fun () -> column.BringIntoView() |> ignore), Avalonia.Threading.DispatcherPriority.Background)
        if column.IsLoaded then bring ()
        else
            let loaded : System.IDisposable option ref = ref None
            loaded.Value <- Some (column.Loaded.Subscribe(fun _ ->
                loaded.Value |> Option.iter _.Dispose()
                bring ()))

    /// A column scrolls into view when this number grows past what it was, and when it is made
    /// with a number above 0: the last column opened, or found open already (`Revealed`)
    let private revealed (request: int) : IAttr<Border> =
        AttrBuilder<Border>.CreateProperty<int>(
            "Home.revealed",
            request,
            ValueNone,
            ValueSome (fun (column: Border, request: int) -> if request > 0 then bringIntoView column),
            ValueNone,
            fun () -> 0)

    /// A column of the strip: its controls are kept by its key, whatever opens, closes or moves
    /// beside it, and wherever it is dragged
    type private ColumnRow = { Key: string; View: IView<Border> }

    /// A column's frame: whether it scrolls into view now. The strip gives it its width and the
    /// line that parts it from the next.
    let private columnFrame (key: string) (reveal: int) (content: IView) : ColumnRow =
        { Key = key
          View =
            Border.create [
                // Under the column only while it is dragged over the others
                Border.background Colors.contentBackground
                revealed reveal
                Border.child content
            ] }

    /// What a column's head has besides its title (`Common.ColumnFrame`): its ✕, and the button
    /// that shows it alone, while there are others
    let private frameOf (model: Model) dispatch (column: Column) : Common.ColumnFrame =
        { OnClose = fun () -> dispatch (CloseColumn column.Id)
          CanMaximize = model.Columns.Length > 1
          Maximized = maximized model = Some column.Id
          OnMaximize = fun () -> dispatch (ToggleMaximized column.Id)
          CanGoBack = not column.Back.IsEmpty
          OnBack = fun () -> dispatch (GoBack column.Id) }

    let private pageView (store: DomainStore) (model: Model) (account: AuthorId option) (appRelays: RelayConfig list) (lists: AccountLists) (welcome: IView option) (menuPage: AppPage -> Common.ColumnFrame -> IView) dispatch (column: Column) : IView =
        let feedDispatch feedMsg = dispatch (ColumnFeedMsg (column.Id, feedMsg))
        let frame = frameOf model dispatch column
        match column.Page with
        | FeedPage _ ->
            DockPanel.create [
                DockPanel.children [
                    feedHeaderView model frame
                    Feed.view store model.Feed feedDispatch
                ]
            ]
        | WelcomePage ->
            DockPanel.create [
                DockPanel.children [
                    Common.columnHeader "Welcome" [] frame
                    match welcome with
                    | Some welcome -> welcome
                    | None -> ()
                ]
            ]
        | ThreadPage thread -> Thread.view store model.Feed thread frame feedDispatch (fun msg -> dispatch (ThreadMsg (column.Id, msg)))
        | AuthorPage page -> Author.view store model.Feed model.FollowedAuthors lists.FollowBlocked lists.MuteBlocked page frame feedDispatch (fun msg -> dispatch (AuthorMsg (column.Id, msg)))
        | RelayPage page -> RelayPage.view store model.Feed appRelays lists.Relays lists.RelaysBlocked page frame feedDispatch (fun msg -> dispatch (RelayMsg (column.Id, msg)))
        | NotesPage page -> NoteList.view store model.Feed page frame feedDispatch (fun msg -> dispatch (NotesMsg (column.Id, msg)))
        | ListPage page -> ListPage.view store model.Feed model.FollowedAuthors account page frame feedDispatch (fun msg -> dispatch (ListMsg (column.Id, msg)))
        | InfoPage ->
            EventInfo.view store model.Feed frame feedDispatch
            |> Option.defaultWith (fun () -> TextBlock.create [] :> IView)
        | MenuPage page -> menuPage page frame

    /// The columns, side by side, the feed's among them when it is open (the welcome screen takes
    /// its place while there is no account). They share the width, and each moves when dragged
    /// by its header. The column shown alone (`Maximized`) takes all of it, the others hidden.
    /// Without any, a line says how to open one.
    let private columnsView (store: DomainStore) (model: Model) (account: AuthorId option) (appRelays: RelayConfig list) (lists: AccountLists) (welcome: IView option) menuPage dispatch : IView =
        let revealOf (column: int) = if snd model.Revealed = column then fst model.Revealed else 0
        // A column's page on the pages of its Back, which keep their controls, hidden, so that
        // Back shows them as they were, scrolled where they were. Each page has controls of its
        // own: another page shown in place of one gets new ones.
        let layersOf (column: Column) =
            let pages = List.rev (pagesIn column)
            let keys =
                pages
                |> List.mapFold (fun (seen: Map<string, int>) page ->
                    let key = pageKey page
                    let count = seen.TryFind key |> Option.defaultValue 0
                    $"{key}#{count}", seen.Add(key, count + 1)) Map.empty
                |> fst
            List.zip pages keys
            |> List.mapi (fun index (page, key) ->
                let shown = index = pages.Length - 1
                let draw () =
                    let drawn = if shown then column else { column with Page = page }
                    pageView store model account appRelays lists welcome menuPage dispatch drawn
                ({ Key = key; Shown = shown; View = draw }: VirtualList.Layer))
        let rows =
            [ for column in model.Columns ->
                  columnFrame (string column.Id) (revealOf column.Id) (VirtualList.stack (layersOf column) :> IView) ]
        let moved (key: string) (index: int) = dispatch (MoveColumn (int key, index))
        Panel.create [
            Panel.children [
                ScrollViewer.create [
                    ScrollViewer.horizontalScrollBarVisibility ScrollBarVisibility.Auto
                    // Each column scrolls its own
                    ScrollViewer.verticalScrollBarVisibility ScrollBarVisibility.Disabled
                    // Every render draws each column again: what it shows comes from the whole model
                    ScrollViewer.content (VirtualList.strip stripLayout (maximized model |> Option.map string) moved _.Key (fun _ _ -> false) _.View rows)
                ]
                TextBlock.create (Attrs.caption @ Attrs.wrappedText @ [
                    TextBlock.isVisible model.Columns.IsEmpty
                    TextBlock.horizontalAlignment HorizontalAlignment.Center
                    TextBlock.verticalAlignment VerticalAlignment.Center
                    TextBlock.textAlignment TextAlignment.Center
                    TextBlock.text "No column is open. Choose a page in the sidebar: Home opens the feed."
                ])
            ]
        ]

    /// Home. `appRelays` are the shared relays, from Settings, which a relay's page tells about.
    /// `account` is the account shown, which notes are published as. `writeRelaysOf` gives the
    /// relays an author writes to, which a mention of them names. `defaultProofOfWork` is the
    /// account's (Settings > Content), which a note gets unless the compose box changes it, and
    /// `mining` the events whose proof of work is being computed. `lists` is what the author and
    /// relay pages show of the account's follow list and relay list. `welcome` is shown in the
    /// welcome column (`WelcomePage`) while there is no account. `menuPage` draws a page of the
    /// sidebar's menu in its column, with what its head has besides its title.
    let view (store: DomainStore) (model: Model) (canPublish: bool) (defaultProofOfWork: int) (mining: Mining list) (account: AuthorId option) (appRelays: RelayConfig list) (writeRelaysOf: AuthorId -> string list) (lists: AccountLists) (welcome: IView option) (menuPage: AppPage -> Common.ColumnFrame -> IView) dispatch : IView =
        Panel.create [
            Panel.children [
                Grid.create [
                    Grid.margin Spacing.small
                    // The compose box, when it is open, the events being given their proof of
                    // work, then the columns
                    Grid.rowDefinitions "Auto,Auto,*"
                    Grid.children [
                        // The columns come first among the children, so opening the compose box
                        // does not recreate them and lose their scroll positions. Hidden, not
                        // left out, under a picture or a video.
                        Border.create [
                            Grid.row 2
                            Border.isVisible model.Viewer.IsNone
                            Border.child (columnsView store model account appRelays lists welcome menuPage dispatch)
                        ]
                        // A picture or a video, over the columns. Always there, so the compose box
                        // after it keeps its place among the children.
                        Border.create [
                            Grid.row 2
                            Border.isVisible model.Viewer.IsSome
                            Border.child (
                                match model.Viewer with
                                | Some (PictureViewer page) -> Some (ImageViewer.view page (ImageMsg >> dispatch))
                                | Some (VideoViewer page) -> Some (VideoPlayer.view page (VideoMsg >> dispatch))
                                | None -> None)
                        ]
                        if model.ComposerOpen then
                            composeAreaView store model canPublish defaultProofOfWork account writeRelaysOf dispatch
                        if not mining.IsEmpty then
                            miningView mining dispatch
                    ]
                ]

                // Over the feed, unless the compose box is open, a picture or a video covers it,
                // or there is no account to write as
                if not model.ComposerOpen && model.Viewer.IsNone && welcome.IsNone then
                    composeButton canPublish dispatch
            ]
        ]
