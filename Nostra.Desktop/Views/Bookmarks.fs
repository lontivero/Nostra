namespace Nostra.Desktop

open Avalonia
open Avalonia.Controls
open Avalonia.FuncUI.DSL
open Avalonia.FuncUI.Types
open Avalonia.Layout
open Avalonia.Media
open Nostra
open Nostra.Desktop.Store
open Styles

/// The account's bookmarks (NIP-51, kind 10003): the notes and articles it saved, on a page of
/// their own, newest first, drawn with the feed's cards. A note's or an article's menu bookmarks
/// it, privately, or takes its bookmark away. An article is saved by its address: every version. App fetches the list with the account's profile, reads its private items
/// with the account's key and publishes it again after each change (`PrivateList`).
module Bookmarks =

    type Model = {
        List: PrivateList.Model
        /// Whether the page is shown: the notes it lists are asked for then
        IsShown: bool
    }

    type Msg =
        /// The page was shown: its notes are wanted
        | Opened
        | Left
        /// From a note's or an article's menu: bookmark it (true) or take its bookmark away
        | Change of BookmarkList.Item * bookmarked: bool
        /// Info: the list as the event it is, in Event Info
        | ShowInfo
        /// From the app: a version of the account's list, with its private items as App read them
        | ListReceived of Event * PrivateList.Private
        /// From the app: the relays answered for the account's lists, or took too long
        | SearchEnded
        /// From the app: what the relays did with the list sent from here
        | DeliveryChanged of string

    type ExternalMsg =
        | NoOp
        /// The list changed: App encrypts its private items and publishes it
        | ListChanged of PrivateList.Change
        /// The notes and articles the page lists are wanted, for the feed's cache: App takes
        /// those Ndk holds and asks the relays for the others
        | NotesWanted of BookmarkList.Item list
        /// The event of the list is to be shown in Event Info: the newest Ndk holds
        | InspectList

    let init () = {
        List = PrivateList.init ()
        IsShown = false
    }

    /// The account for another: its list is dropped, and the page stays shown or not
    let forAnotherAccount (model: Model) = { init () with IsShown = model.IsShown }

    /// The notes and articles bookmarked, in the order they were: the newest last
    let items (model: Model) = BookmarkList.itemsOf (PrivateList.tags model.List)

    /// What is bookmarked, which the menus and bookmark buttons say
    let bookmarked (model: Model) = items model |> Set.ofList

    /// Why the list cannot change now, if it cannot: the notes' menus say it
    let whyNotEditable (canPublish: bool) (model: Model) =
        PrivateList.whyNotEditable canPublish "bookmarks" model.List

    let private wanted (model: Model) =
        match items model with
        | [] -> NoOp
        | items when model.IsShown -> NotesWanted items
        | _ -> NoOp

    let update (msg: Msg) (model: Model) : Model * ExternalMsg =
        match msg with
        | Opened ->
            let model = { model with IsShown = true }
            model, wanted model

        | Left -> { model with IsShown = false }, NoOp

        | Change (item, bookmarked) ->
            let names = BookmarkList.names item
            let list, change =
                if bookmarked then PrivateList.add (BookmarkList.tagOf item) names model.List
                else PrivateList.remove names model.List
            match change with
            | Some change -> { model with List = list }, ListChanged change
            | None -> model, NoOp

        | ShowInfo ->
            if model.List.PublishedAt.IsSome then model, InspectList else model, NoOp

        | ListReceived (event, items) ->
            let list = PrivateList.receive event items model.List
            if obj.ReferenceEquals(list, model.List) then model, NoOp
            else
                let model = { model with List = list }
                model, wanted model

        | SearchEnded -> { model with List = PrivateList.searchEnded model.List }, NoOp

        | DeliveryChanged text -> { model with List = { model.List with Delivery = Some text } }, NoOp

    // ---- View ----

    type private Row =
        | NoteRow of Feed.FeedRow
        | Footer of string

    let private keyOf = function
        | NoteRow card -> card.Key
        | Footer _ -> "footer"

    let private sameRow (a: Row) (b: Row) =
        match a, b with
        | NoteRow x, NoteRow y -> Feed.sameRow x y
        | Footer x, Footer y -> x = y
        | _ -> false

    let private notice (text: string) : IView =
        TextBlock.create (Attrs.caption @ Attrs.wrappedText @ [
            TextBlock.margin (Thickness(4.0, 12.0))
            TextBlock.text text
        ])

    // The list keeps the view of its first render, and draws its rows as one kind of control
    let private rowView feedDispatch (row: Row) =
        Border.create [
            Border.child (
                match row with
                | NoteRow card -> Feed.feedRowView feedDispatch card :> IView
                | Footer text -> notice text)
        ]

    // The notes and articles loaded, newest bookmark first: a list adds them at its end. An
    // article is shown in the newest version the feed's cache holds. Those not loaded are counted
    // under them. A bookmarked note shows, though the mute list would hide it.
    let private rows (store: DomainStore) (feed: Feed.Model) (model: Model) =
        let items = items model |> List.rev
        let articles =
            if items |> List.exists (function BookmarkList.Item.Article _ -> true | BookmarkList.Item.Note _ -> false) then
                feed.EventCache
                |> Map.values
                |> Seq.choose (fun event -> FeedEvent.address event |> Option.map (fun address -> address, event))
                |> Seq.groupBy fst
                |> Seq.map (fun (address, versions) -> address, versions |> Seq.map snd |> Seq.maxBy _.CreatedAt)
                |> Map.ofSeq
            else Map.empty
        let loaded (item: BookmarkList.Item) =
            match item with
            | BookmarkList.Item.Note id ->
                EventId.parse id |> Result.toOption |> Option.bind (fun id -> feed.EventCache |> Map.tryFind (EventId.toBytes id))
            | BookmarkList.Item.Article address -> articles |> Map.tryFind address
        let missing = items |> List.filter (loaded >> Option.isNone)
        let missingNotes = missing |> List.filter (function BookmarkList.Item.Note _ -> true | BookmarkList.Item.Article _ -> false) |> List.length
        let missingArticles = missing.Length - missingNotes
        [ for item in items do
              match loaded item with
              | Some note -> yield NoteRow (Feed.feedRow store feed note)
              | None -> ()
          match missingNotes, missingArticles with
          | 0, 0 -> ()
          | notes, articles ->
              let count (n: int) (what: string) =
                  match n with
                  | 0 -> ""
                  | 1 -> $"1 bookmarked {what} has not arrived: the relays asked may not have it. "
                  | n -> $"{n} bookmarked {what}s have not arrived: the relays asked may not have them. "
              yield Footer ((count notes "note" + count articles "article").TrimEnd()) ]

    // A line of text, hidden when there is none
    let private line (color: IBrush) (text: string option) : IView =
        TextBlock.create (Attrs.wrappedText @ [
            TextBlock.fontSize FontSizes.small
            TextBlock.dock Dock.Top
            TextBlock.margin (Spacing.bottom 6.0)
            TextBlock.foreground color
            TextBlock.text (text |> Option.defaultValue "")
            TextBlock.isVisible text.IsSome
        ])

    /// The page, for the account shown (None: no account). `canPublish`: it has its secret key
    /// here. The note cards send the feed's messages to `feedDispatch`.
    let view (store: DomainStore) (feed: Feed.Model) (account: AuthorId option) (canPublish: bool) (model: Model) (onBack: unit -> unit) feedDispatch dispatch : IView =
        let list = model.List
        let count = (items model).Length
        DockPanel.create [
            DockPanel.margin Spacing.medium
            DockPanel.children [
                DockPanel.create [
                    DockPanel.dock Dock.Top
                    DockPanel.margin (Spacing.bottom 10.0)
                    DockPanel.children [
                        Common.backButton onBack
                        Border.create [
                            Border.dock Dock.Right
                            Border.verticalAlignment VerticalAlignment.Center
                            Border.child (EventLists.infoButton "bookmarks" list.PublishedAt.IsSome (fun () -> dispatch ShowInfo))
                        ]
                        StackPanel.create [
                            StackPanel.verticalAlignment VerticalAlignment.Center
                            StackPanel.spacing 2.0
                            StackPanel.children [
                                TextBlock.create (Attrs.heading @ [
                                    TextBlock.text (if list.PublishedAt.IsSome then $"Bookmarks ({count})" else "Bookmarks")
                                ])
                                TextBlock.create (Attrs.caption @ Attrs.wrappedText @ [
                                    TextBlock.text
                                        "The notes and articles you saved (NIP-51), newest first, published on your relays. Their menus and bookmark buttons bookmark them, privately: only you can read what you saved."
                                ])
                            ]
                        ]
                    ]
                ]
                line Colors.warning (
                    match account, PrivateList.whyNotEditable canPublish "bookmarks" list with
                    | Some _, Some reason when not canPublish || list.Status = AccountList.Searched -> Some reason
                    | _ -> None)
                line Colors.muted (
                    let publicly = BookmarkList.itemsOf list.Public |> List.length
                    let held =
                        match publicly with
                        | 0 -> ""
                        | n when n = count -> " Every bookmark is public: anyone can read it."
                        | 1 -> " 1 is public, which anyone can read: another client saved it so."
                        | n -> $" {n} are public, which anyone can read: another client saved them so."
                    match account, list.Status, list.PublishedAt with
                    | None, _, _ -> None
                    | Some _, AccountList.Searching, None -> Some "Looking for your bookmarks on your relays…"
                    | Some _, AccountList.Searching, Some _ -> Some "Looking for a newer version of your bookmarks on your relays: they can change once they answer."
                    | Some _, AccountList.Searched, None -> Some "Your relays have no bookmarks of yours. A note's or an article's menu bookmarks it."
                    | Some _, AccountList.Searched, Some published when count = 0 -> Some $"Your bookmarks, published {Common.fullDate published}, hold nothing."
                    | Some _, AccountList.Searched, Some published -> Some $"Published {Common.fullDate published}.{held}")
                line Colors.muted list.Delivery

                match account with
                | None ->
                    notice "Add an account to see the notes and articles it saved."
                | Some account ->
                    ScrollViewer.create [
                        ScrollViewer.verticalScrollBarVisibility Primitives.ScrollBarVisibility.Auto
                        ScrollViewer.content (VirtualList.create keyOf sameRow (rowView feedDispatch) (rows store feed model))
                    ]
                    // Each account's list starts at the top
                    |> View.withKey (AuthorId.toHex account)
            ]
        ]
        :> IView
