namespace Nostra.Desktop

open System
open Nostra
open Nostra.Client.Request
open Nostra.Desktop.Domain
open Nostra.Desktop.Infrastructure
open Nostra.Desktop.Store

/// What the cards count of the notes on screen (`WatchedNotes`): one subscription, made again as
/// the notes change
module AppCounts =
    open NostrService
    open global.Elmish
    open App

    /// The feed's message for what a thread shows: a note (kept, not shown in the feed), or a
    /// repost, reaction or zap of a note
    let threadFeedMsg (update: NostrUpdate) =
        match update with
        | NoteEvent note -> Some (Feed.ThreadNotesReceived [ note ])
        | RepostEvent (_, repost) -> Some (Feed.RepostReceived repost)
        | ReactionEvent reaction -> Some (Feed.ReactionReceived reaction)
        | ZapEvent zap -> Some (Feed.ZapReceived zap)
        | _ -> None

    /// This part's messages: `AppUpdate.update` sends it only those
    let update (msg: Msg) (model: Model) : Model * Cmd<Msg> =
        match msg with
        | NotesWatched notes when notes = model.Counts.Asked -> model, Cmd.none

        | NotesWatched notes ->
            let cache = model.Home.Feed.EventCache
            let noteOf (hex: string) =
                EventId.parse hex |> Result.toOption |> Option.bind (fun id -> cache |> Map.tryFind (EventId.toBytes id))
            // The outbox model knows where their author reads
            let routed (hex: string) =
                noteOf hex
                |> Option.bind (fun note -> NdkClient.tryUser note.Author model.Ndk)
                |> Option.exists _.RelaysFrom.IsSome
            let complete = Counts.completeAt DateTime.UtcNow routed model.Counts
            if notes.IsEmpty then
                model.Counts.Subscription |> Option.iter (fun subscription -> NdkClient.unsubscribe subscription model.Ndk)
                { model with Counts = { Counts.empty with CompleteUntil = complete } }, Cmd.none
            else
                let fresh, caughtUp, since = Counts.split complete notes
                let filtersOf (notes: string list) since =
                    if notes.IsEmpty then []
                    else
                        countsFilters
                            (notes |> List.choose (EventId.parse >> Result.toOption))
                            (notes |> List.choose noteOf |> List.choose FeedEvent.address |> List.distinct)
                            since
                // For every column: the application's, sent to the app's relays and by the
                // outbox model
                let subscription =
                    subscribeCounts model.Ndk None model.Counts.Subscription (filtersOf fresh None @ filtersOf caughtUp since)
                // Ndk does not pass on what it holds when relays send it again: what it holds of
                // the notes just shown is read from it, as relays are asked for it, and goes
                // through the spam filter again, as a thread's (see ThreadShown)
                let stored =
                    let shown = Set.difference notes model.Counts.Asked |> Set.toList
                    if shown.IsEmpty then []
                    else
                        let held = NdkClient.query (filtersOf shown None) model.Ndk
                        NdkClient.accepted held model.Ndk |> List.map (classifyEvent "")
                let storedNotes =
                    stored
                    |> List.choose (function NoteEvent note -> Some { note with Relays = NdkClient.seenOn note.Id model.Ndk } | _ -> None)
                { model with
                    Counts = { Subscription = Some subscription; Asked = notes; Answered = false; CompleteUntil = complete } },
                Cmd.batch [
                    if not storedNotes.IsEmpty then
                        Cmd.ofMsg (HomeMsg (Home.FeedMsg (Feed.ThreadNotesReceived storedNotes)))
                    for update in stored do
                        match update with
                        | NoteEvent _ -> ()
                        | update ->
                            for msg in threadFeedMsg update |> Option.toList do
                                Cmd.ofMsg (HomeMsg (Home.FeedMsg msg))
                ]
        | CountsAnswered subscription when model.Counts.Subscription = Some subscription ->
            { model with Counts = { model.Counts with Answered = true } }, Cmd.none

        | CountsAnswered _ -> model, Cmd.none
        | CountsEventReceived (owner, update) ->
            let toFeed msg = Cmd.ofMsg (HomeMsg (Home.FeedMsg msg))
            // Ndk passes an event on once, with the first subscription that brought it: what a
            // feed asks for (text notes and reposts by the authors it lists) goes to the feeds,
            // which show it if it is not a reply, and keep and count it
            let forFeed (item: FeedEvent) =
                (item.Kind = Kind.Text || item.Kind = Kind.Repost) && Feed.listsAuthor item.Author model.Home.Feed
            match update with
            | NoteEvent note when forFeed note -> model, Cmd.ofMsg (NostrEventReceived (owner, note))
            // A reply or a comment: kept and counted, as a thread's
            | NoteEvent note -> model, toFeed (Feed.ThreadNotesReceived [ note ])
            | RepostEvent (item, repost) ->
                model,
                Cmd.batch [
                    toFeed (Feed.RepostReceived repost)
                    if forFeed item then Cmd.ofMsg (NostrEventReceived (owner, item))
                ]
            | ReactionEvent reaction -> model, toFeed (Feed.ReactionReceived reaction)
            | ZapEvent zap -> model, toFeed (Feed.ZapReceived zap)
            | _ -> model, Cmd.none
        | _ -> model, Cmd.none
