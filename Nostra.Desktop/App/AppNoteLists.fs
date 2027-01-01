namespace Nostra.Desktop

open System
open Nostra
open Nostra.Client.Request
open Nostra.Desktop.Domain
open Nostra.Desktop.Infrastructure
open Nostra.Desktop.Store

/// Lists of notes: an author's, a hashtag's or a relay's in Home's columns, and each account's
/// Articles page: what Ndk stored, then what the relays send
module AppNoteLists =
    open NostrService
    open global.Elmish
    open App

    /// Articles wanted for the feed's cache, by their addresses (NIP-23), each with the relays named
    /// with it (an naddr's), as `cacheNotes` wants notes: the newest version of each that Ndk holds
    /// goes there at once, and `fetch` asks the relays for the others, those named and those their
    /// authors write to too. Those the cache has a version of are not wanted again.
    let cacheArticles fetch (articles: (string * string list) list) (model: Model) =
        let wanted =
            articles
            |> List.distinctBy fst
            |> List.filter (fun (address, _) -> not (model.Home.Feed.EventCache.ContainsKey (NoteContent.addressKey address)))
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
                fetch model.Ndk (cacheOwner model) relays (missing |> List.map (fun (author, identifier, _) -> author, identifier))
            if held.IsEmpty then Cmd.none
            else
                let articles = held |> List.map (fun event -> toFeedEvent (NdkClient.seenOn event.Id model.Ndk) event)
                Cmd.ofMsg (HomeMsg (Home.FeedMsg (Feed.ThreadNotesReceived articles)))

    /// The newest notes of a list that Ndk holds, posted until a time if there is one. Ndk does
    /// not pass on again what it already received, for the feed or a thread, so the list reads
    /// it from here. Of the kinds the list shows (`noteListKinds`): an author's reposts too.
    let private storedNotesOf (account: AuthorId option) (source: NoteSource) (until: DateTime option) (model: Model) =
        // For an account's Articles page, whom it follows
        let followed =
            account |> Option.bind (fun account -> accountOf account model) |> Option.map _.Following |> Option.defaultValue []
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

    /// A list's message, for what shows it: a column of Home's, or an account's Articles page
    let private toNoteList (load: NotesLoad) (msg: NoteList.Msg) =
        match load.Column, load.Account with
        | Some column, _ -> Cmd.ofMsg (HomeMsg (Home.NotesMsg (column, msg)))
        | None, Some account -> Cmd.ofMsg (ArticlesMsg (account, msg))
        | None, None -> Cmd.none

    /// Notes for a list of notes, in a column of Home's or an account's Articles page. The feed
    /// caches them, as it does a thread's, so its cards can show them.
    let private notesFound (load: NotesLoad) (notes: FeedEvent list) =
        if notes.IsEmpty then Cmd.none
        else
            // The feed caches what their reposts hold (`Feed.withHeldNote`)
            Cmd.batch [
                Cmd.ofMsg (HomeMsg (Home.FeedMsg (Feed.ThreadNotesReceived notes)))
                toNoteList load (NoteList.NotesFound (load.Source, notes))
            ]

    /// What a list of notes asked the relays for with this subscription: a column's, or an
    /// account's Articles page's
    let private notesLoadOf (subscription: SubscriptionId) (model: Model) =
        (model.Sessions.Values |> Seq.choose _.ArticlesLoad |> List.ofSeq) @ List.ofSeq model.NotesLoads.Values
        |> List.tryFind (fun load -> load.Subscription = subscription)

    /// This part's messages: `AppUpdate.update` sends it only those
    let update (msg: Msg) (model: Model) : Model * Cmd<Msg> =
        match msg with
        | ArticlesMsg (account, subMsg) ->
            match sessionOf account model with
            | Some session ->
                let articles, extMsg = NoteList.update subMsg session.Articles
                let model = withSession { session with Articles = articles } model
                match extMsg with
                | NoteList.NoOp -> model, Cmd.none
                | NoteList.Load (_, until) -> model, Cmd.ofMsg (ArticlesWanted (account, until))
            | None -> model, Cmd.none
        | FromArticles (account, feedMsg) ->
            // What an article's card opens goes right of the column: its thread, its author's page...
            model, openFrom account ArticlesPage feedMsg
        | ArticlesWanted (account, until) ->
            match sessionOf account model with
            | Some session ->
                session.ArticlesLoad |> Option.iter (fun load -> NdkClient.unsubscribe load.Subscription model.Ndk)
                let follows = accountOf account model |> Option.map _.Following |> Option.defaultValue []
                match subscribeFollowedArticles model.Ndk (Some account) follows until NoteList.pageSize with
                | Some subscription ->
                    let load = { Column = None; Account = Some account; Source = FollowedArticles; Subscription = subscription; Until = until }
                    withSession { session with ArticlesLoad = Some load } model,
                    Cmd.batch [
                        notesFound load (storedNotesOf (Some account) FollowedArticles until model)
                        // Relays that never answer would leave the page waiting
                        UICmd.ofAsyncPerform (fun () -> Async.Sleep 10000) () (fun () -> NotesLoadEnded subscription)
                    ]
                // Following no one: no article to ask for
                | None ->
                    withSession { session with ArticlesLoad = None } model,
                    Cmd.ofMsg (ArticlesMsg (account, NoteList.LoadEnded FollowedArticles))
            | None -> model, Cmd.none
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
            let account = columnAccount column model
            let subscription =
                subscribeNoteList model.Ndk account relays source until NoteList.pageSize
            let load = { Column = Some column; Account = account; Source = source; Subscription = subscription; Until = until }
            { model with NotesLoads = model.NotesLoads |> Map.add column load },
            Cmd.batch [
                notesFound load (storedNotesOf account source until model)
                // Relays that never answer would leave the page waiting
                UICmd.ofAsyncPerform (fun () -> Async.Sleep 10000) () (fun () -> NotesLoadEnded subscription)
            ]
        | ListedNoteReceived (subscription, note) ->
            match notesLoadOf subscription model with
            | Some load -> model, notesFound load [ note ]
            | None -> model, Cmd.none
        | NotesLoadEnded subscription ->
            match notesLoadOf subscription model with
            | Some load ->
                NdkClient.unsubscribe subscription model.Ndk
                let model =
                    match load.Column, load.Account with
                    | Some column, _ -> { model with NotesLoads = model.NotesLoads |> Map.remove column }
                    | None, Some account -> model |> mapSession account (fun session -> { session with ArticlesLoad = None })
                    | None, None -> model
                model,
                Cmd.batch [
                    // What Ndk received meanwhile for something else is not passed on again
                    notesFound load (storedNotesOf load.Account load.Source load.Until model)
                    toNoteList load (NoteList.LoadEnded load.Source)
                ]
            | None -> model, Cmd.none
        | NotesClosed column ->
            model.NotesLoads |> Map.tryFind column |> Option.iter (fun load -> NdkClient.unsubscribe load.Subscription model.Ndk)
            { model with NotesLoads = model.NotesLoads |> Map.remove column }, Cmd.none
        | _ -> model, Cmd.none
