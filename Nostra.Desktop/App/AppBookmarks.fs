namespace Nostra.Desktop

open System
open Nostra
open Nostra.Client.Request
open Nostra.Desktop.Domain
open Nostra.Desktop.Infrastructure
open Nostra.Desktop.Store

/// Each account's Bookmarks page
module AppBookmarks =
    open NostrService
    open global.Elmish
    open App
    open AppPublishing
    open AppNoteLists
    open AppHome

    /// What an account's Bookmarks page asks for
    let private handleBookmarksExternal (account: AuthorId) (model: Model) (extMsg: Bookmarks.ExternalMsg) =
        match extMsg with
        | Bookmarks.NoOp -> Cmd.none
        | Bookmarks.ListChanged change ->
            publishPrivateList model account Kind.Bookmarks bookmarksWhat (fun status -> BookmarksMsg (account, Bookmarks.DeliveryChanged status)) change
        | Bookmarks.NotesWanted items ->
            let notes = items |> List.choose (function BookmarkList.Item.Note id -> EventId.parse id |> Result.toOption | BookmarkList.Item.Article _ -> None)
            let articles = items |> List.choose (function BookmarkList.Item.Article address -> Some address | BookmarkList.Item.Note _ -> None)
            Cmd.batch [ cacheNotes fetchBookmarkedNotes notes model; cacheArticles fetchBookmarkedArticles (articles |> List.map (fun address -> address, [])) model ]
        | Bookmarks.InspectList opening -> inspectAccountList account BookmarksPage opening model Kind.Bookmarks

    /// This part's messages: `AppUpdate.update` sends it only those
    let update (msg: Msg) (model: Model) : Model * Cmd<Msg> =
        match msg with
        | BookmarksMsg (account, subMsg) ->
            match sessionOf account model with
            | Some session ->
                let bookmarks, extMsg = Bookmarks.update subMsg session.Bookmarks
                let model = withSession { session with Bookmarks = bookmarks } model
                model, handleBookmarksExternal account model extMsg
            | None -> model, Cmd.none
        | FromBookmarks (account, feedMsg) ->
            // What a note card opens goes right of the column: a thread, an author's page..., or a picture
            model, openFrom account BookmarksPage feedMsg
        | _ -> model, Cmd.none
