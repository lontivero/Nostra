namespace Nostra.Desktop

open System
open Nostra
open Nostra.Client.Request
open Nostra.Desktop.Domain
open Nostra.Desktop.Infrastructure
open Nostra.Desktop.Store

/// Each account's notifications: those Ndk stored, those that arrive, and the notes they are about
module AppNotifications =
    open NostrService
    open global.Elmish
    open App

    /// The notifications of an account that Ndk holds, newest first, judged by the spam filter as
    /// it is now: a note may have been stored before the filter, or before its web of trust. Ndk
    /// never passes on again what it stored, when relays send it again. Off the UI thread.
    let storedNotifications (account: AuthorId) (ndk: NdkClient.NdkClient) = async {
        do! Async.SwitchToThreadPool ()
        // The filter trusts the accounts and whom they follow: openSession has just added this one
        let! _ = NdkClient.awaitAccount account ndk
        // What tags it, of the kinds that notify, as the notifications subscription asks
        let found =
            NdkClient.query [ Filter.all |> Filter.kinds notificationKinds |> Filter.referenceAuthor [ account ] ] ndk
            |> List.filter (fun event -> (notificationOf [] account event).IsSome)
        let accepted = NdkClient.accepted found ndk
        return
            accepted
            |> List.truncate Notifications.limit
            |> List.choose (fun event -> notificationOf (NdkClient.seenOn event.Id ndk) account event)
    }

    /// What the notifications page asks of `account`'s notifications
    let private handleNotificationsExternal (account: AuthorId) (extMsg: Notifications.ExternalMsg) (model: Model) =
        match extMsg with
        | Notifications.NoOp -> model, Cmd.none
        | Notifications.NotesWanted eventIds -> model, Cmd.ofMsg (QueueNotifiedNotes eventIds)
        | Notifications.SeenChanged seen ->
            match account with
            | account when isAccount account model ->
                let saved = model.NotificationsSeen |> Map.add (AuthorId.toHex account) seen
                let cmd =
                    match NotificationsStore.save model.NotificationsFile saved with
                    | Ok () -> Cmd.none
                    | Error error ->
                        let status = $"What the notifications seen are could not be saved: {error}"
                        eprintfn "%s" status
                        Cmd.ofMsg (SetStatusMessage status)
                { model with NotificationsSeen = saved }, cmd
            | _ -> model, Cmd.none
        // Its thread, over what Home shows: the feed's cache has the notes notifications are about
        | Notifications.ShowNote (eventId, opening) ->
            match model.Home.Feed.EventCache |> Map.tryFind (EventId.toBytes eventId) with
            | Some note -> model, Cmd.ofMsg (FromNotifications (account, Feed.placed opening (Feed.ViewThread note)))
            | None ->
                match NdkClient.tryEvent eventId model.Ndk with
                | Some event -> model, Cmd.ofMsg (FromNotifications (account, Feed.placed opening (Feed.ViewThread (toFeedEvent (NdkClient.seenOn eventId model.Ndk) event))))
                | None -> model, Cmd.none
        | Notifications.ShowAuthor (author, opening) -> model, Cmd.ofMsg (FromNotifications (account, Feed.placed opening (Feed.ViewAuthor author)))

    let updateNotifications (account: AuthorId) (msg: Notifications.Msg) (model: Model) =
        match sessionOf account model with
        | Some session ->
            let updated, extMsg = Notifications.update msg session.Notifications
            handleNotificationsExternal account extMsg (withSession { session with Notifications = updated } model)
        | None -> model, Cmd.none

    /// Notifications of an account. The notes among them go to the feed's cache, which draws
    /// their cards and asks for what they show, and the profiles of who did them are asked for.
    let private receiveNotifications (account: AuthorId) (notifications: Notification list) (model: Model) =
        let model, cmd = updateNotifications account (Notifications.Received notifications) model
        let notes = notifications |> List.choose Notification.note
        let authors = notifications |> List.choose _.From
        model,
        Cmd.batch [
            cmd
            if not notes.IsEmpty then
                Cmd.ofMsg (HomeMsg (Home.FeedMsg (Feed.ThreadNotesReceived notes)))
            if not authors.IsEmpty then
                Cmd.ofMsg (HomeMsg (Home.FeedMsg (Feed.ProfilesWanted authors)))
        ]

    /// This part's messages: `AppUpdate.update` sends it only those
    let update (msg: Msg) (model: Model) : Model * Cmd<Msg> =
        match msg with
        | NotificationsMsg (account, subMsg) ->
            updateNotifications account subMsg model
        | NotificationReceived (account, notification) ->
            receiveNotifications account [ notification ] model
        | StoredNotificationsFound (account, notifications) ->
            receiveNotifications account notifications model
        | QueueNotifiedNotes eventIds ->
            // Notifications come one at a time from the relays: the notes asked for close in
            // time share a subscription, as QueueNoteFetches does
            let fetchSoon =
                if model.NotifiedNotesToFetch.IsEmpty then
                    UICmd.ofAsyncPerform (fun () -> Async.Sleep 300) () (fun () -> FetchQueuedNotifiedNotes)
                else
                    Cmd.none
            { model with NotifiedNotesToFetch = model.NotifiedNotesToFetch @ eventIds }, fetchSoon
        | FetchQueuedNotifiedNotes ->
            { model with NotifiedNotesToFetch = [] }, cacheNotes fetchNotifiedNotes model.NotifiedNotesToFetch model
        | FromNotifications (account, feedMsg) ->
            // What a card opens goes right of the column: a thread, an author's page..., or a picture
            model, openFrom account NotificationsPage feedMsg
        | _ -> model, Cmd.none
