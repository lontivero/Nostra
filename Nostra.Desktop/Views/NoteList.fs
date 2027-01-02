namespace Nostra.Desktop

open System
open Avalonia
open Avalonia.Controls
open Avalonia.Controls.Primitives
open Avalonia.FuncUI
open Avalonia.FuncUI.DSL
open Avalonia.FuncUI.Types
open Avalonia.Layout
open Nostra
open Nostra.Desktop.Store
open Styles

/// A list of notes shown in place of the feed, newest first: the notes an author posted, their
/// articles, the notes tagged with a hashtag, or the notes a relay has; and the Articles page, the
/// articles of the authors the account follows. They are asked for a page at a time: the newest
/// first, then older ones on request.
module NoteList =

    /// How many notes each relay is asked for at a time
    let pageSize = 30

    type Model = {
        Source: NoteSource
        /// Every note received, newest first, those not shown yet included (see `shown`)
        Notes: FeedEvent list
        /// The relays are being asked for notes
        Loading: bool
        /// The relays were asked for notes until this time, or for the newest
        AskedUntil: DateTime option
        /// The last time the relays were asked, none had a page of notes to give: there are no
        /// older notes than those shown
        NoOlder: bool
    }

    type Msg =
        /// Notes of the list, from Ndk's store or from the relays
        | NotesFound of NoteSource * FeedEvent list
        /// Every relay asked answered, or some took too long
        | LoadEnded of NoteSource
        | LoadOlder
        /// A new version of an article, published from here: it takes the place of the article where
        /// the list shows it (relays send it to no list that loaded already). It goes in no other list.
        | ArticleEdited of FeedEvent

    type ExternalMsg =
        | NoOp
        /// The notes are wanted: the newest, or those posted until a time
        | Load of NoteSource * until: DateTime option

    let isShowing (source: NoteSource) (model: Model) = NoteSource.same source model.Source

    /// The list of these notes, which asks for the newest
    let init (source: NoteSource) =
        { Source = source; Notes = []; Loading = true; AskedUntil = None; NoOlder = false }

    let private askedFor (model: Model) (note: FeedEvent) =
        model.AskedUntil |> Option.forall (fun until -> note.CreatedAt <= until)

    /// The notes shown: those down to where nothing can be missing. Each relay gives its newest
    /// `pageSize` notes until the time asked. One that gave that many may have older notes, but
    /// none newer than the `pageSize`th newest note received until that time: its own notes are
    /// all that new or newer. Older notes wait until the relays are asked until then: shown,
    /// they would hide the notes of busier relays from the next load.
    let shown (model: Model) =
        match model.Notes |> List.filter (askedFor model) |> List.tryItem (pageSize - 1) with
        | Some last -> model.Notes |> List.takeWhile (fun note -> note.CreatedAt >= last.CreatedAt)
        | None -> model.Notes

    /// The time of the oldest note shown: older notes are asked for until then
    let oldest (model: Model) = shown model |> List.tryLast |> Option.map _.CreatedAt

    // An author's list takes only their notes, or their articles. Relays find a hashtag's notes
    // by their tags, which a FeedEvent does not keep. A relay's notes are asked of it alone. The
    // articles of the accounts followed are asked for by author, with their reposts of articles.
    let private belongs (source: NoteSource) (note: FeedEvent) =
        match source with
        | ByAuthor author -> AuthorId.equals note.Author author
        | ArticlesBy author -> AuthorId.equals note.Author author && note.Article.IsSome
        | FollowedArticles -> note.Article.IsSome || note.Kind = Kind.GenericRepost
        | WithHashtag _ | OnRelay _ -> true

    let update (msg: Msg) (model: Model) : Model * ExternalMsg =
        match msg with
        | NotesFound (source, notes) when isShowing source model ->
            let known = model.Notes |> List.map (fun note -> EventId.toBytes note.Id) |> Set.ofList
            let added =
                notes
                |> List.filter (fun note -> belongs model.Source note && not (known.Contains (EventId.toBytes note.Id)))
                |> List.distinctBy (fun note -> EventId.toHex note.Id)
            if added.IsEmpty then model, NoOp
            else
                // An article in its newest version: relays may keep older ones. Its reposts name it
                // by its address too: it shows once, as the newest of them.
                let notes = model.Notes @ added |> List.sortByDescending _.CreatedAt |> List.distinctBy FeedEvent.listKey
                { model with Notes = notes }, NoOp
        | ArticleEdited article ->
            let key = FeedEvent.listKey article
            if model.Notes |> List.exists (fun note -> FeedEvent.listKey note = key) then
                // As the newest of its versions and its reposts, as the relays would give it
                { model with Notes = article :: model.Notes |> List.sortByDescending _.CreatedAt |> List.distinctBy FeedEvent.listKey }, NoOp
            else
                model, NoOp
        | LoadEnded source when isShowing source model ->
            // Fewer notes than a page until the time asked: no relay had a page to give
            let received = model.Notes |> List.filter (askedFor model) |> List.length
            { model with Loading = false; NoOlder = received < pageSize }, NoOp
        | NotesFound _
        | LoadEnded _ -> model, NoOp
        | LoadOlder when model.Loading -> model, NoOp
        | LoadOlder ->
            let until = oldest model
            { model with Loading = true; AskedUntil = until }, Load (model.Source, until)

    // ---- View ----

    /// What the list ends with
    type private Footer =
        | Loading
        | MoreButton
        | NoOlderNotes
        | NoNotes

    type private Row =
        | NoteRow of FeedRows.FeedRow
        | FooterRow of Footer

    let private keyOf = function
        | NoteRow card -> card.Key
        | FooterRow _ -> "footer"

    let private sameRow (a: Row) (b: Row) =
        match a, b with
        | NoteRow x, NoteRow y -> FeedRows.sameRow x y
        | FooterRow x, FooterRow y -> x = y
        | _ -> false

    let private rows (store: DomainStore) (feed: Feed.Model) (model: Model) =
        // The cached copy has the author's name and every relay it came from
        let cached (note: FeedEvent) = feed.EventCache |> Map.tryFind (EventId.toBytes note.Id) |> Option.defaultValue note
        let notes = shown model
        // What the mute list hides is left out, but for an author's own page their notes
        let feed =
            match model.Source with
            | ByAuthor author | ArticlesBy author -> Feed.exceptMuted author feed
            | WithHashtag _ | OnRelay _ | FollowedArticles -> feed
        [ for note in notes do
              if not (Feed.isMuted feed note) then
                  NoteRow (FeedRows.feedRow store feed (cached note))
          FooterRow (
              match model.Loading, notes, model.NoOlder with
              | true, _, _ -> Loading
              | false, [], _ -> NoNotes
              | false, _, true -> NoOlderNotes
              | false, _, false -> MoreButton) ]

    let private notice (text: string) : IView =
        TextBlock.create (Attrs.caption @ Attrs.wrappedText @ [
            TextBlock.margin (Thickness(4.0, 12.0))
            TextBlock.text text
        ])

    let private footerView (source: NoteSource) dispatch (footer: Footer) : IView =
        match footer, source with
        | Loading, ByAuthor _ -> notice "Asking the relays they write to, and those the app reads, for their notes..."
        | Loading, WithHashtag tag -> notice $"Asking the relays the app reads for notes tagged #{tag}..."
        | NoNotes, ByAuthor _ -> notice "No note of theirs was found on the relays they write to, nor on those the app reads."
        | Loading, ArticlesBy _ -> notice "Asking the relays they write to, and those the app reads, for their articles..."
        | NoNotes, ArticlesBy _ -> notice "No article of theirs (NIP-23) was found on the relays they write to, nor on those the app reads."
        | NoNotes, WithHashtag tag ->
            notice $"None of the relays the app reads has a note tagged #{tag}. Relays find hashtags by the note's tags: a note that only writes it in its text is not found."
        | Loading, OnRelay relay -> notice $"Asking {Common.relayHost relay} for its notes..."
        | NoNotes, OnRelay relay -> notice $"{Common.relayHost relay} gave no notes: it has none, it keeps them from those who have not logged in, or it could not be reached."
        | Loading, FollowedArticles ->
            notice "Asking the relays the app reads for the articles of the people you follow, and for the articles they reposted..."
        | NoNotes, FollowedArticles ->
            notice "None of the people you follow published or reposted an article (NIP-23) on the relays the app reads, or you follow no one yet."
        | NoOlderNotes, (ArticlesBy _ | FollowedArticles) -> notice "No older articles were found."
        | NoOlderNotes, _ -> notice "No older notes were found."
        | MoreButton, _ ->
            Button.create (Attrs.secondaryButton @ [
                Button.margin (Thickness(0.0, 12.0))
                Button.horizontalAlignment HorizontalAlignment.Center
                Button.content (match source with ArticlesBy _ | FollowedArticles -> "Load older articles" | ByAuthor _ | WithHashtag _ | OnRelay _ -> "Load older notes")
                Button.onClick (fun _ -> dispatch LoadOlder)
            ])

    // The list keeps the view of its first render, and draws its rows as one kind of control
    let private rowView (source: NoteSource) feedDispatch dispatch (row: Row) =
        Border.create [
            Border.child (
                match row with
                | NoteRow card -> NoteCard.feedRowView feedDispatch card :> IView
                | FooterRow footer -> footerView source dispatch footer)
        ]

    /// What names the list, which also keys it
    let private keyOfSource = function
        | ByAuthor author -> AuthorId.toHex author
        | ArticlesBy author -> "articles:" + AuthorId.toHex author
        | WithHashtag tag -> "#" + tag.ToLowerInvariant()
        | OnRelay relay -> "relay:" + RelayInformation.normalizeUrl relay
        | FollowedArticles -> "followed-articles"

    /// The page, in a column of Home's, which `frame` closes and maximizes. Its cards' context menus send the
    /// feed's messages.
    let view (store: DomainStore) (feed: Feed.Model) (model: Model) (frame: Common.ColumnFrame) feedDispatch dispatch : IView =
        let nameOf author =
            Feed.profileOf store feed author
            |> Option.bind (fun profile -> profile.DisplayName |> Option.orElse profile.Name)
            |> Option.filter (String.IsNullOrWhiteSpace >> not)
            |> Option.defaultWith (fun () -> (NostrService.formatAuthorId author)[..15] + "...")
        let title =
            match model.Source with
            | ByAuthor author -> $"Notes by {nameOf author}"
            | ArticlesBy author -> $"Articles by {nameOf author}"
            | WithHashtag tag -> $"Notes tagged #{tag}"
            | OnRelay relay -> $"Feed of {Common.relayName relay (DomainStore.relayDocument relay store)}"
            | FollowedArticles -> "Articles"
        DockPanel.create [
            DockPanel.children [
                Common.columnHeader title [] frame
                ScrollViewer.create [
                    ScrollViewer.verticalScrollBarVisibility ScrollBarVisibility.Auto
                    ScrollViewer.content (VirtualList.create keyOf sameRow (rowView model.Source feedDispatch dispatch) (rows store feed model))
                ]
                // A new list for each, which starts at the top
                |> View.withKey (keyOfSource model.Source)
            ]
        ]
        :> IView

    /// The Articles page, one of the sidebar's: the articles of the authors `account` follows and
    /// those they reposted (`FollowedArticles`), in a column of Home's, which `frame` closes and maximizes. Its cards send
    /// the feed's messages to `feedDispatch`.
    let articlesView (store: DomainStore) (feed: Feed.Model) (account: AuthorId option) (model: Model) (frame: Common.ColumnFrame) feedDispatch dispatch : IView =
        DockPanel.create [
            DockPanel.children [
                Common.columnHeader "Articles" [] frame
                match account with
                | None -> notice "Add an account to see the articles of the people it follows."
                | Some account ->
                    ScrollViewer.create [
                        ScrollViewer.verticalScrollBarVisibility ScrollBarVisibility.Auto
                        ScrollViewer.content (VirtualList.create keyOf sameRow (rowView model.Source feedDispatch dispatch) (rows store feed model))
                    ]
                    // Each account's list starts at the top
                    |> View.withKey (keyOfSource model.Source + ":" + AuthorId.toHex account)
            ]
        ]
        :> IView
