/// Editing an article of the account's (NIP-23): the compose box, the feed's Edit, and the pages
/// that show the new version
module ArticleEditTests

open Xunit
open FsUnit.Xunit
open Nostra
open Nostra.Desktop
open Fixtures

let private alice, bob = person (), person ()

/// Alice has her secret key here, Bob has not
let private update = Compose.update (fun account -> hex account = hex alice.Key)

let private articleBy (author: Person) (minutesAgo: float) (title: string) (text: string) =
    Event.create Kind.Article [ Tag ("d", [ "my-article" ]); Tag ("title", [ title ]); Tag ("summary", [ "What it says" ]) ] text
    |> signed author minutesAgo

let private alicesArticle = articleBy alice 60.0 "Old title" "The <b>old</b> text"

/// What Home and App are asked to do, one message each
let rec private asked (msg: Compose.ExternalMsg) =
    match msg with
    | Compose.Batch msgs -> List.collect asked msgs
    | Compose.NoOp -> []
    | msg -> [ msg ]

let rec private homeAsked (msg: Home.ExternalMsg) =
    match msg with
    | Home.Batch msgs -> List.collect homeAsked msgs
    | Home.NoOp -> []
    | msg -> [ msg ]

let private viewOf (who: Person) (signing: Signing) : Feed.AccountView =
    { Key = who.Key; Name = "alice"; Picture = None; Signing = signing; Mutes = Mutes.none
      Bookmarked = Set.empty; MuteBlocked = None; BookmarksBlocked = None; Followed = Set.empty
      Color = Avalonia.Media.Brushes.Gray }

/// Home with Alice's feed in column 0, Alice signing there or not
let private home (signing: Signing) =
    let model = Home.init () |> Home.withNewAccount alice.Key
    { model with Feed = Feed.withAccounts [ viewOf alice signing ] model.Feed }

type ``The compose box edits an article``() =

    [<Fact>]
    let ``It opens with the article as published, written as its author`` () =
        let model, msg = Compose.init () |> update (Compose.EditArticle (alice.Key, alicesArticle))
        model.Open |> should equal true
        // Its HTML too, which its card leaves out
        model.Text |> should equal "The <b>old</b> text"
        model.Account |> Option.map hex |> should equal (Some (hex alice.Key))
        model.Editing |> Option.map (fun edit -> edit.Title, edit.Summary, edit.Image) |> should equal (Some ("Old title", "What it says", ""))
        asked msg |> List.exists (function Compose.QuotesWanted _ -> true | _ -> false) |> should equal true

    [<Fact>]
    let ``Only its author edits it, with the secret key`` () =
        let bobs = articleBy bob 60.0 "Bob's" "text"
        (Compose.init () |> run update [ Compose.EditArticle (alice.Key, bobs) ]).Editing |> should equal None
        let bobEdits = Compose.update (fun _ -> false)
        (Compose.init () |> run bobEdits [ Compose.EditArticle (alice.Key, alicesArticle) ]).Editing |> should equal None
        // A note is no article
        (Compose.init () |> run update [ Compose.EditArticle (alice.Key, noteEvent alice 1.0 "a note") ]).Editing |> should equal None

    [<Fact>]
    let ``Publishing gives its new version's text and fields, and brings back the note it set aside`` () =
        let model =
            Compose.init ()
            |> run update [
                Compose.OpenComposer alice.Key
                Compose.UpdateComposeText "a note I was writing"
                Compose.EditArticle (alice.Key, alicesArticle)
                Compose.UpdateComposeText "  The new text  "
                Compose.UpdateArticleTitle "New title"
                Compose.UpdateArticleSummary ""
                Compose.UpdateArticleImage "https://example.com/cover.jpg" ]
        let sent, msg = update Compose.SendNote model
        match msg with
        | Compose.PublishArticleEdit (account, edit, text, _, _) ->
            (hex account, EventId.toHex edit.Original.Id, text, edit.Title, edit.Summary, edit.Image)
            |> should equal (hex alice.Key, EventId.toHex alicesArticle.Id, "The new text", "New title", "", "https://example.com/cover.jpg")
        | other -> failwith $"not the article's new version: {other}"
        sent.Editing |> should equal None
        sent.Text |> should equal "a note I was writing"
        sent.Open |> should equal true
        // Cancelled, the same
        let cancelled = model |> run update [ Compose.CancelCompose ]
        (cancelled.Text, cancelled.Editing.IsNone) |> should equal ("a note I was writing", true)
        // With nothing set aside, the box closes empty
        let alone = Compose.init () |> run update [ Compose.EditArticle (alice.Key, alicesArticle); Compose.CancelCompose ]
        (alone.Text, alone.Open) |> should equal ("", false)

    [<Fact>]
    let ``While it edits, the article stays written as its author and a reply does not start`` () =
        let carol = person ()
        let both = Compose.update (fun account -> hex account = hex alice.Key || hex account = hex carol.Key)
        let model = Compose.init () |> run both [ Compose.EditArticle (alice.Key, alicesArticle); Compose.ComposeAs carol.Key; Compose.OpenComposer carol.Key ]
        model.Account |> Option.map hex |> should equal (Some (hex alice.Key))
        let quoted = Compose.startQuote carol.Key ("nostr:" + Shareable.encodeNevent ((noteEvent bob 1.0 "quoted").Id, [], None, None)) model
        quoted.Account |> Option.map hex |> should equal (Some (hex alice.Key))
        (Compose.startReply carol.Key (note bob 1.0 "a note") model).ReplyingTo |> should equal None
        // A note that could not be published waits with what the edit set aside
        let restored = model |> run both [ Compose.RestoreDraft (carol.Key, "failed note", None, [], None) ]
        restored.Text |> should equal model.Text
        let after = restored |> run both [ Compose.CancelCompose ]
        (after.Text, after.Account |> Option.map hex) |> should equal ("failed note", Some (hex carol.Key))

    [<Fact>]
    let ``A new version that could not be published comes back, and what the box held waits again`` () =
        let model, msg =
            Compose.init ()
            |> run update [ Compose.EditArticle (alice.Key, alicesArticle); Compose.UpdateComposeText "new text"; Compose.UpdateArticleTitle "New title" ]
            |> update Compose.SendNote
        match msg with
        | Compose.PublishArticleEdit (account, edit, text, media, proofOfWork) ->
            let model = model |> run update [ Compose.UpdateComposeText "another note" ]
            let restored = model |> run update [ Compose.RestoreEdit (account, edit, text, media, proofOfWork) ]
            (restored.Text, restored.Editing |> Option.map _.Title) |> should equal ("new text", Some "New title")
            (restored |> run update [ Compose.CancelCompose ]).Text |> should equal "another note"
        | other -> failwith $"not the article's new version: {other}"

type ``The feed's Edit``() =

    [<Fact>]
    let ``An article of the account's asks App for it as published, as the account; nothing else does`` () =
        let article = shown alicesArticle
        let editOf (model: Home.Model) (account: AuthorId) (event: FeedEvent) =
            Home.update (Home.ColumnFeedMsg (0, Feed.EditRequested (account, event))) model |> snd |> homeAsked
        match editOf (home Signing.Ready) alice.Key article with
        | [ Home.EditArticle (account, edited) ] -> (hex account, EventId.toHex edited.Id) |> should equal (hex alice.Key, EventId.toHex alicesArticle.Id)
        | other -> failwith $"no edit asked: {other}"
        Feed.acceptsEdit alice.Key article |> should equal true
        // Without the key, someone else's, or a note
        editOf (home Signing.NoKey) alice.Key article |> should be Empty
        editOf (home Signing.Ready) alice.Key (shown (articleBy bob 60.0 "Bob's" "text")) |> should be Empty
        editOf (home Signing.Ready) alice.Key (note alice 1.0 "a note") |> should be Empty
        Feed.acceptsEdit alice.Key (note alice 1.0 "a note") |> should equal false

type ``A new version takes the old one's place``() =

    let edited = articleBy alice 0.0 "New title" "The new text" |> shown
    let titleOf (note: FeedEvent) = note.Article |> Option.bind _.Title |> Option.defaultValue note.Content

    [<Fact>]
    let ``In a list that shows the article, and in no other`` () =
        let another = Event.create Kind.Article [ Tag ("d", [ "another" ]); Tag ("title", [ "Another" ]) ] "text" |> signed alice 30.0 |> shown
        let list, _ = NoteList.init (NoteSource.ArticlesBy alice.Key) |> NoteList.update (NoteList.NotesFound (NoteSource.ArticlesBy alice.Key, [ shown alicesArticle; another ]))
        let updated, _ = list |> NoteList.update (NoteList.ArticleEdited edited)
        updated.Notes |> List.map titleOf |> should equal [ "New title"; "Another" ]
        let empty = NoteList.init NoteSource.FollowedArticles
        let untouched, _ = empty |> NoteList.update (NoteList.ArticleEdited edited)
        untouched.Notes |> should be Empty

    [<Fact>]
    let ``In a thread of the article, which App then watches, and in a column's Back`` () =
        let model =
            home Signing.Ready
            |> run Home.update [
                Home.ColumnFeedMsg (0, Feed.ViewNotes (NoteSource.ArticlesBy alice.Key))
                Home.NotesMsg (0, NoteList.NotesFound (NoteSource.ArticlesBy alice.Key, [ shown alicesArticle ]))
                // Over the list, which goes in the Back
                Home.ColumnFeedMsg (0, Feed.ViewThread (shown alicesArticle)) ]
        let model, msg = Home.update (Home.ArticleEdited edited) model
        match model.Columns.Head.Page, model.Columns.Head.Back with
        | Home.ThreadPage thread, Home.NotesPage list :: _ ->
            EventId.toHex thread.Note.Id |> should equal (EventId.toHex edited.Id)
            list.Notes |> List.map titleOf |> should equal [ "New title" ]
        | page, back -> failwith $"not the thread, then the list: {page} {back}"
        let watched = homeAsked msg
        watched |> List.exists (function Home.WatchThread (0, note) -> EventId.toHex note.Id = EventId.toHex edited.Id | _ -> false) |> should equal true
        watched |> List.exists (function Home.UnwatchThread 0 -> true | _ -> false) |> should equal true
