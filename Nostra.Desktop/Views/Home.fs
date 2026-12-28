namespace Nostra.Desktop

open Avalonia
open Avalonia.Controls
open Avalonia.Controls.Primitives
open Avalonia.Controls.Primitives.PopupPositioning
open Avalonia.Controls.Shapes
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

    /// What Home shows in place of the feed. Each page covers the ones opened before it, which
    /// stay where they were, and Back takes it away.
    type Page =
        /// A note shown alone with its replies
        | ThreadPage of Thread.Model
        /// An author's page
        | AuthorPage of Author.Model
        /// A list of notes: those an author posted, or those tagged with a hashtag
        | NotesPage of NoteList.Model
        /// A picture of a note, larger, to zoom and move
        | ImagePage of ImageViewer.Model
        /// A video of a note, playing
        | VideoPage of VideoPlayer.Model
        /// A relay's page: its information (NIP-11)
        | RelayPage of RelayPage.Model
        /// A list an author published, shown as it reads: their follows, relays or media servers
        | ListPage of ListPage.Model
        /// A note's info. The note is the feed's `EventInfo`, so there is one at most.
        | InfoPage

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
        // The pages shown in place of the feed, the one on top first
        Pages: Page list
        // The pages opened for another of the app's pages (Notifications, Search, Settings), the
        // latest first: how many pages were under each, and the page to go back to when it closes
        Returns: (int * AppPage) list
    }

    type Msg =
        | FeedMsg of Feed.Msg
        // What a feed message sent from another of the app's pages opens, as a page over Home's
        // own: closing it goes back to that page
        | OpenFrom of AppPage * Feed.Msg
        | ThreadMsg of Thread.Msg
        | AuthorMsg of Author.Msg
        | NotesMsg of NoteList.Msg
        | ImageMsg of ImageViewer.Msg
        | VideoMsg of VideoPlayer.Msg
        | RelayMsg of RelayPage.Msg
        | ListMsg of ListPage.Msg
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
        // A note or an article a click on a link waited for arrived: its thread opens over the
        // page shown
        | OpenLinked of FeedEvent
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
        // The thread shows this note: its replies, reposts, reactions and zaps are wanted
        | WatchThread of FeedEvent
        // The thread was closed
        | UnwatchThread
        // A note's info is shown: the relays it came from are wanted
        | WatchEventInfo of FeedEvent
        // The info of an event Ndk holds is wanted: App finds it and shows it
        | InspectEvent of EventId
        // A list Ndk holds is to be shown as it reads: App finds it and shows it
        | ShowList of EventId
        // The note's info was closed
        | UnwatchEventInfo
        // The relays where to look for an author, named by a mention of them. Sent before their
        // page's WatchAuthor, which looks there too.
        | AuthorRelayHints of AuthorId * relays: string list
        // An author's page shows this author: their banner, follows and relay list are wanted
        | WatchAuthor of AuthorId
        // A relay's page shows this relay: its information (NIP-11) and its owner's profile are wanted
        | WatchRelay of string
        // The author's page was closed
        | UnwatchAuthor
        // An author's feed is wanted, as if their account were added, without adding it
        | ViewFeedOf of AuthorId
        // A private message to an author: the Messages page, on their room with the account
        | MessageTo of AuthorId
        // A list's notes are wanted: the newest, or those posted until a time
        | LoadNotes of NoteSource * until: System.DateTime option
        // A picture is wanted at its full size, for the image viewer
        | LoadPicture of string
        // No page shows an author's notes anymore
        | UnwatchNotes
        // Home opened what another page asked for: the app shows Home
        | ShowHome
        // The page opened for another of the app's pages closed: the app goes back to that page
        | ReturnTo of AppPage
        | Batch of ExternalMsg list

    let rec private fromFeed (feedMsg: Feed.ExternalMsg) =
        match feedMsg with
        | Feed.NoOp -> NoOp
        | Feed.RequestProfile author -> RequestProfile author
        | Feed.RequestEvents eventIds -> RequestEvents eventIds
        | Feed.RequestArticles articles -> RequestArticles articles
        | Feed.OpenLinked note -> OpenLinked note
        | Feed.RequestUrlPreview url -> RequestUrlPreview url
        | Feed.StartReply parent -> PrepareReply parent
        | Feed.StartQuote _ -> NoOp
        | Feed.RequestRepost note -> Repost note
        | Feed.React (note, content, picture, replacing) -> React (note, content, picture, replacing)
        | Feed.Unreact reactions -> Unreact reactions
        | Feed.BookmarkChanged (note, bookmarked) -> ChangeBookmark (note, bookmarked)
        | Feed.MuteWanted item -> ChangeMute (item, true)
        | Feed.OpenThread note -> WatchThread note
        | Feed.OpenAuthor (author, _) -> WatchAuthor author
        | Feed.EventInfoShown note -> WatchEventInfo note
        | Feed.InspectWanted eventId -> InspectEvent eventId
        | Feed.ListWanted eventId -> ShowList eventId
        | Feed.EventInfoClosed -> UnwatchEventInfo
        // Home opens the viewer itself (see update)
        | Feed.OpenImages _ | Feed.OpenVideo _ | Feed.OpenHashtag _ | Feed.OpenNotes _ | Feed.OpenRelay _ | Feed.OpenList _ -> NoOp
        | Feed.Batch feedMsgs -> Batch (List.map fromFeed feedMsgs)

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
        Pages = []
        Returns = []
    }

    let private asThread = function ThreadPage thread -> Some thread | _ -> None
    let private asAuthor = function AuthorPage page -> Some page | _ -> None
    let private asNotes = function NotesPage page -> Some page | _ -> None
    let private asImage = function ImagePage page -> Some page | _ -> None
    let private asVideo = function VideoPage page -> Some page | _ -> None
    let private asRelay = function RelayPage page -> Some page | _ -> None
    let private asList = function ListPage page -> Some page | _ -> None

    /// The thread App keeps up to date: the topmost
    let thread (model: Model) = model.Pages |> List.tryPick asThread

    /// The author page App keeps up to date: the topmost
    let author (model: Model) = model.Pages |> List.tryPick asAuthor

    /// The list of notes App asks for notes for: the topmost
    let notes (model: Model) = model.Pages |> List.tryPick asNotes

    /// Whether a page covers the feed
    let showsPage (model: Model) = not model.Pages.IsEmpty

    /// Whether a file pasted in the compose box is still uploading
    let isUploading (model: Model) = model.Uploads |> List.exists (fun upload -> upload.Failure.IsNone)

    /// Whether a relay's page is open, on top or under others
    let showsRelay (relay: string) (model: Model) =
        model.Pages |> List.exists (asRelay >> Option.exists (RelayPage.isShowing relay))

    /// The relays the pages show, in a list or on their own page: App asks them for their
    /// information documents (NIP-11), for their icons and names
    let relaysShown (model: Model) =
        [ for page in model.Pages do
              match page with
              | AuthorPage page -> yield! page.Details |> Option.map (_.Relays >> List.map fst) |> Option.defaultValue []
              | ThreadPage thread when thread.Tab = Thread.RelaysTab -> yield! Thread.relaysOf model.Feed thread
              | RelayPage page -> page.Url
              | InfoPage -> yield! model.Feed.EventInfo |> Option.map _.Relays |> Option.defaultValue []
              // A relay list's, drawn as its rows
              | ListPage page -> yield! ListPage.relaysOf page.Event |> List.map _.Url
              | NotesPage { Source = OnRelay relay } -> relay
              | ThreadPage _ | NotesPage _ | ImagePage _ | VideoPage _ -> () ]

    let private batchOf = function
        | [] -> NoOp
        | [ msg ] -> msg
        | msgs -> Batch msgs

    /// What App must ask for once the pages changed: for the topmost thread, author page and
    /// page of notes, as each is shown anew or taken away
    let private watchChanges (before: Page list) (after: Page list) =
        let changed (pick: Page -> 'a option) (same: 'a -> 'a -> bool) =
            match List.tryPick pick before, List.tryPick pick after with
            | Some previous, Some current when same previous current -> None
            | _, Some current -> Some (Some current)
            | Some _, None -> Some None
            | None, None -> None
        [ match changed asThread (fun a b -> Thread.isShowing a.Note.Id b) with
          | Some (Some thread) -> WatchThread thread.Note
          | Some None -> UnwatchThread
          | None -> ()
          match changed asAuthor (fun a b -> Author.isShowing a.Author b) with
          | Some (Some page) -> WatchAuthor page.Author
          | Some None -> UnwatchAuthor
          | None -> ()
          // A page of notes asks for them when it opens. Covered by another author's notes, it
          // lost the answer it waited for: it asks again when it is shown again.
          match changed asNotes (fun a b -> NoteList.isShowing a.Source b) with
          | Some (Some page) when page.Loading -> LoadNotes (page.Source, page.AskedUntil)
          | Some (Some _) -> ()
          | Some None -> UnwatchNotes
          | None -> ()
          // Nothing to stop when it closes: a relay's information is asked for once
          match changed asRelay (fun a b -> RelayPage.isShowing a.Url b) with
          | Some (Some page) -> WatchRelay page.Url
          | Some None | None -> () ]

    /// Home with these pages, and what App must ask for them, before `more`. When the page opened
    /// for another of the app's pages closes, the app goes back to that page.
    let private withPages (pages: Page list) (more: ExternalMsg list) (model: Model) =
        let returns, back =
            match model.Returns with
            | (under, page) :: returns when pages.Length < model.Pages.Length && pages.Length <= under -> returns, [ ReturnTo page ]
            | returns -> returns, []
        { model with Pages = pages; Returns = returns }, batchOf (watchChanges model.Pages pages @ more @ back)

    /// How many pages are under the latest page opened for another of the app's pages: nothing
    /// opened in Home may show in their place, as Back on that page goes back to the other one
    let private underReturn (model: Model) =
        match model.Returns with
        | (under, _) :: _ -> under
        | [] -> 0

    /// Whether the page on top may show something else in its place, as a thread shows another
    /// note: not when it lies under a page opened for another of the app's pages
    let private onTopMayChange (model: Model) = model.Pages.Length > underReturn model

    /// The topmost page `pick` finds, changed: `change` gives what takes its place, or None to
    /// take it away
    let rec private changeTopmost (pick: Page -> 'a option) (change: 'a -> Page option) (pages: Page list) =
        match pages with
        | [] -> []
        | page :: below ->
            match pick page with
            | Some found -> Option.toList (change found) @ below
            | None -> page :: changeTopmost pick change below

    let private isInfo = function InfoPage -> true | _ -> false

    /// Home without the note's info page, wherever it is: the pages opened for another of the
    /// app's pages above it have one page fewer under them
    let private withoutInfo (model: Model) =
        match List.tryFindIndex isInfo model.Pages with
        | Some index ->
            let fromBottom = model.Pages.Length - 1 - index
            { model with
                Pages = List.removeAt index model.Pages
                Returns = model.Returns |> List.map (fun (under, page) -> (if fromBottom < under then under - 1 else under), page) }
        | None -> model

    /// Home for another account: its feed and follows are dropped, and so is the draft, which
    /// must not be published as the other account
    let forAnotherAccount (model: Model) =
        { init () with Feed = Feed.forAnotherAccount model.Feed; ComposerPreview = model.ComposerPreview }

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

    let rec update (msg: Msg) (model: Model) : Model * ExternalMsg =
        match msg with
        | OpenFrom (page, feedMsg) ->
            let shown (model, extMsg) =
                model, match extMsg with NoOp -> ShowHome | extMsg -> Batch [ extMsg; ShowHome ]
            match feedMsg with
            // A reply or a quote is written in the compose box, over the feed
            | Feed.ReplyRequested _ | Feed.QuoteRequested _ -> update (FeedMsg feedMsg) model |> shown
            | _ ->
                let opened, extMsg = update (FeedMsg feedMsg) { model with Returns = (model.Pages.Length, page) :: model.Returns }
                match opened.Returns with
                | (under, _) :: _ when opened.Pages.Length > under -> shown (opened, extMsg)
                // It opened nothing, as a repost, which is only published: nothing to go back from
                | _ :: returns -> { opened with Returns = returns }, extMsg
                | [] -> opened, extMsg
        | FeedMsg subMsg ->
            let newFeed, extMsg = Feed.update subMsg model.Feed
            let model = { model with Feed = newFeed }
            match extMsg with
            | Feed.StartReply parent -> { model with ReplyingTo = Some parent; ComposerOpen = true }, fromFeed extMsg
            // Added under what was written, unless quoted already, with an empty line above it
            // to write in: the caret starts there
            | Feed.StartQuote note when quotes note.Id model.ComposeText -> { model with ComposerOpen = true }, NoOp
            | Feed.StartQuote note ->
                let text = model.ComposeText.TrimEnd() + "\n\n" + Feed.quoteReference model.Feed note
                { model with ComposeText = text; ComposerOpen = true }, NoOp
            // A note opens over the page on top; on a thread, Back goes back to that thread's note
            | Feed.OpenThread note ->
                match model.Pages with
                | ThreadPage thread :: _ when Thread.isShowing note.Id thread && onTopMayChange model -> model, NoOp
                | ThreadPage thread :: below when onTopMayChange model -> withPages (ThreadPage (Thread.show note thread) :: below) [] model
                | pages -> withPages (ThreadPage (Thread.init note) :: pages) [] model
            | Feed.OpenAuthor (author, relays) ->
                let model, extMsg =
                    match model.Pages with
                    | AuthorPage page :: _ when Author.isShowing author page && onTopMayChange model -> model, NoOp
                    | AuthorPage page :: below when onTopMayChange model -> withPages (AuthorPage (Author.show author page) :: below) [] model
                    // Their page is just under the one on top, as under their notes: back to it
                    | _ :: (AuthorPage page :: _ as below) when Author.isShowing author page && below.Length > underReturn model ->
                        withPages below [] model
                    | pages -> withPages (AuthorPage (Author.init author) :: pages) [] model
                // The relays a mention named go first: WatchAuthor looks for the author there
                if relays.IsEmpty then model, extMsg
                else model, batchOf [ AuthorRelayHints (author, relays); extMsg ]
            | Feed.OpenHashtag tag ->
                match model.Pages with
                | NotesPage page :: _ when NoteList.isShowing (WithHashtag tag) page && onTopMayChange model -> model, NoOp
                | pages -> withPages (NotesPage (NoteList.init (WithHashtag tag)) :: pages) [] model
            | Feed.OpenNotes source ->
                match model.Pages with
                | NotesPage page :: _ when NoteList.isShowing source page && onTopMayChange model -> model, NoOp
                | pages -> withPages (NotesPage (NoteList.init source) :: pages) [] model
            | Feed.OpenRelay relay ->
                match model.Pages with
                | RelayPage page :: _ when RelayPage.isShowing relay page && onTopMayChange model -> model, NoOp
                | pages -> withPages (RelayPage (RelayPage.init relay) :: pages) [] model
            | Feed.OpenList event ->
                match model.Pages with
                | ListPage page :: _ when ListPage.isShowing event.Id page && onTopMayChange model -> model, NoOp
                | pages ->
                    // A follow list's rows show the names and pictures of its newest follows
                    let feed, wanted = Feed.update (Feed.ProfilesWanted (ListPage.followsWanted event)) model.Feed
                    withPages (ListPage (ListPage.init event) :: pages) [ fromFeed wanted ] { model with Feed = feed }
            | Feed.OpenImages (urls, index) ->
                let page, extMsg = ImageViewer.start urls index
                let load = match extMsg with ImageViewer.Load url -> [ LoadPicture url ] | _ -> []
                withPages (ImagePage page :: model.Pages) load model
            | Feed.OpenVideo url -> withPages (VideoPage (VideoPlayer.init url) :: model.Pages) [] model
            | Feed.EventInfoShown _ ->
                let model = withoutInfo model
                withPages (InfoPage :: model.Pages) [ fromFeed extMsg ] model
            | Feed.EventInfoClosed ->
                // Against the pages before, withPages sees whether it closed on top
                let without = withoutInfo model
                withPages without.Pages [ fromFeed extMsg ] { model with Returns = without.Returns }
            | _ -> model, fromFeed extMsg

        | ThreadMsg subMsg ->
            match thread model with
            | Some thread ->
                let thread, extMsg = Thread.update subMsg thread
                let pages =
                    model.Pages
                    |> changeTopmost asThread (fun _ ->
                        match extMsg with
                        | Thread.Close -> None
                        | Thread.NoOp -> Some (ThreadPage thread))
                withPages pages [] model
            | None ->
                model, NoOp

        | AuthorMsg subMsg ->
            match author model with
            | Some page ->
                let page, extMsg = Author.update subMsg page
                let pages =
                    model.Pages
                    |> changeTopmost asAuthor (fun _ ->
                        match extMsg with
                        // Back on what was shown before it
                        | Author.Close -> None
                        | _ -> Some (AuthorPage page))
                match extMsg with
                | Author.NoOp
                | Author.Close -> withPages pages [] model
                | Author.FollowChanged (author, follow) -> withPages pages [ ChangeFollow (author, follow) ] model
                | Author.MuteChanged (author, mute) -> withPages pages [ ChangeMute (MuteList.author author, mute) ] model
                | Author.ShowFeedOf author -> withPages pages [ ViewFeedOf author ] model
                | Author.MessageTo author -> withPages pages [ MessageTo author ] model
                | Author.ShowNotes source -> withPages (NotesPage (NoteList.init source) :: pages) [] model
            | None ->
                model, NoOp

        | NotesMsg subMsg ->
            match notes model with
            | Some page ->
                let page, extMsg = NoteList.update subMsg page
                let pages =
                    model.Pages
                    |> changeTopmost asNotes (fun _ ->
                        match extMsg with
                        | NoteList.Close -> None
                        | _ -> Some (NotesPage page))
                match extMsg with
                | NoteList.Load (source, until) -> withPages pages [ LoadNotes (source, until) ] model
                | NoteList.NoOp
                | NoteList.Close -> withPages pages [] model
            | None ->
                model, NoOp

        | ImageMsg subMsg ->
            match model.Pages |> List.tryPick asImage with
            | Some page ->
                let page, extMsg = ImageViewer.update subMsg page
                let pages =
                    model.Pages
                    |> changeTopmost asImage (fun _ ->
                        match extMsg with
                        | ImageViewer.Close -> None
                        | _ -> Some (ImagePage page))
                match extMsg with
                | ImageViewer.Load url -> withPages pages [ LoadPicture url ] model
                | ImageViewer.NoOp
                | ImageViewer.Close -> withPages pages [] model
            | None ->
                model, NoOp

        | VideoMsg subMsg ->
            match model.Pages |> List.tryPick asVideo with
            | Some page ->
                let _, extMsg = VideoPlayer.update subMsg page
                match extMsg with
                | VideoPlayer.Close -> withPages (model.Pages |> changeTopmost asVideo (fun _ -> None)) [] model
            | None ->
                model, NoOp

        | RelayMsg subMsg ->
            match model.Pages |> List.tryPick asRelay with
            | Some page ->
                let page, extMsg = RelayPage.update subMsg page
                let pages =
                    model.Pages
                    |> changeTopmost asRelay (fun _ ->
                        match extMsg with
                        | RelayPage.Close -> None
                        | RelayPage.NoOp | RelayPage.ShowNotesOn _ | RelayPage.ChangeAccountRelay _ -> Some (RelayPage page))
                match extMsg with
                | RelayPage.ShowNotesOn relay -> withPages (NotesPage (NoteList.init (OnRelay relay)) :: pages) [] model
                | RelayPage.ChangeAccountRelay (url, add) -> withPages pages [ ChangeAccountRelay (url, add) ] model
                | RelayPage.NoOp | RelayPage.Close -> withPages pages [] model
            | None ->
                model, NoOp

        | ListMsg subMsg ->
            match model.Pages |> List.tryPick asList with
            | Some page ->
                let page, extMsg = ListPage.update subMsg page
                let pages =
                    model.Pages
                    |> changeTopmost asList (fun _ ->
                        match extMsg with
                        | ListPage.Close -> None
                        | ListPage.NoOp -> Some (ListPage page))
                withPages pages [] model
            | None ->
                model, NoOp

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
            { model with ComposeText = text; Feed = feed }, fromFeed (Feed.Batch [ quotesMsg; previewsMsg ])

        | ToggleComposerPreview ->
            let shown = not model.ComposerPreview
            // Opened: its link cards are fetched, the last link's too
            let feed, extMsg =
                if shown then Feed.update (Feed.PreviewsWanted (Feed.previewUrlsOf model.ComposeText)) model.Feed
                else model.Feed, Feed.NoOp
            { model with ComposerPreview = shown; Feed = feed }, fromFeed extMsg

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

    let private feedHeaderView (model: Model) dispatch =
        DockPanel.create [
            DockPanel.margin (Spacing.bottom 10.0)
            DockPanel.children [
                TextBlock.create (Attrs.subheading @ [
                    TextBlock.dock Dock.Left
                    TextBlock.text $"Feed ({model.Feed.Events.Length})"
                ])
            ]
        ]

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

    let private pageView (store: DomainStore) (model: Model) (account: AuthorId option) (appRelays: RelayConfig list) (lists: AccountLists) dispatch (page: Page) : IView =
        let feedDispatch = FeedMsg >> dispatch
        match page with
        | ThreadPage thread -> Thread.view store model.Feed thread feedDispatch (ThreadMsg >> dispatch)
        | AuthorPage page -> Author.view store model.Feed model.FollowedAuthors lists.FollowBlocked lists.MuteBlocked page feedDispatch (AuthorMsg >> dispatch)
        | RelayPage page -> RelayPage.view store model.Feed appRelays lists.Relays lists.RelaysBlocked page feedDispatch (RelayMsg >> dispatch)
        | NotesPage page -> NoteList.view store model.Feed page feedDispatch (NotesMsg >> dispatch)
        | ImagePage page -> ImageViewer.view page (ImageMsg >> dispatch)
        | VideoPage page -> VideoPlayer.view page (VideoMsg >> dispatch)
        | ListPage page -> ListPage.view store model.Feed model.FollowedAuthors account page feedDispatch (ListMsg >> dispatch)
        | InfoPage ->
            EventInfo.view store model.Feed feedDispatch
            |> Option.defaultWith (fun () -> TextBlock.create [] :> IView)

    /// Home. `appRelays` are the shared relays, from Settings, which a relay's page tells about.
    /// `account` is the account shown, which notes are published as. `writeRelaysOf` gives the
    /// relays an author writes to, which a mention of them names. `defaultProofOfWork` is the
    /// account's (Settings > Content), which a note gets unless the compose box changes it, and
    /// `mining` the events whose proof of work is being computed. `lists` is what the author and
    /// relay pages show of the account's follow list and relay list.
    let view (store: DomainStore) (model: Model) (canPublish: bool) (defaultProofOfWork: int) (mining: Mining list) (account: AuthorId option) (appRelays: RelayConfig list) (writeRelaysOf: AuthorId -> string list) (lists: AccountLists) dispatch : IView =
        let showsFeed = model.Pages.IsEmpty
        Panel.create [
            Panel.children [
                Grid.create [
                    Grid.margin Spacing.small
                    // The compose box, when it is open, the events being given their proof of
                    // work, then the feed's header and the feed, or the pages in their place
                    Grid.rowDefinitions "Auto,Auto,Auto,*"
                    Grid.children [
                        // The feed comes first among the children, so opening the compose box
                        // does not recreate it and lose its scroll position
                        Border.create [
                            Grid.row 2
                            Border.isVisible showsFeed
                            Border.child (feedHeaderView model dispatch)
                        ]
                        Border.create [
                            Grid.row 3
                            Border.isVisible showsFeed
                            Border.child (Feed.view store model.Feed (FeedMsg >> dispatch))
                        ]
                        // Then the pages, the first opened first: only the one on top is shown,
                        // and those under it stay where they were, to come back to
                        let pages = List.rev model.Pages
                        for index, page in List.indexed pages do
                            Border.create [
                                Grid.row 2
                                Grid.rowSpan 2
                                Border.isVisible ((index = pages.Length - 1))
                                Border.child (pageView store model account appRelays lists dispatch page)
                            ]
                        if model.ComposerOpen then
                            composeAreaView store model canPublish defaultProofOfWork account writeRelaysOf dispatch
                        if not mining.IsEmpty then
                            miningView mining dispatch
                    ]
                ]

                // Over the feed or a thread, unless the compose box is open
                match model.Pages with
                | ([] | ThreadPage _ :: _) when not model.ComposerOpen -> composeButton canPublish dispatch
                | _ -> ()
            ]
        ]
