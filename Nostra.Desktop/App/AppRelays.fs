namespace Nostra.Desktop

open System
open Nostra
open Nostra.Client.Request
open Nostra.Desktop.Domain
open Nostra.Desktop.Infrastructure
open Nostra.Desktop.Store

/// The relays: Ndk's snapshots of them, what they log, and the relay traffic panel
module AppRelays =
    open NostrService
    open global.Elmish
    open App
    open AppAuthors

    /// This part's messages: `AppUpdate.update` sends it only those
    let update (msg: Msg) (model: Model) : Model * Cmd<Msg> =
        match msg with
        | NdkStateChanged snapshot ->
            // Ndk holds a relay only while something needs it open, so a relay it does not hold
            // is disconnected, unless the UI is connecting it and Ndk has not taken it yet
            let changes =
                model.AppSettings.Relays.Relays
                |> List.choose (fun relay ->
                    let status =
                        match NdkClient.relayStatus relay.Url snapshot, relay.Status with
                        | Some status, _ -> Some status
                        | None, RelayConnecting -> None
                        | None, _ -> Some RelayDisconnected
                    match status with
                    | Some status when status <> relay.Status -> Some (relay.Url, status)
                    | _ -> None)
            let newSettings =
                changes
                |> List.fold (fun settings change ->
                    Settings.update (Settings.RelaysMsg (Relays.RelayStatusChanged change)) settings |> fst)
                    model.AppSettings
            // Every relay Ndk has open: the chosen ones, those of the accounts' relay lists,
            // those of the pages, or that a code named
            let connectedCount =
                snapshot.Relays |> Map.filter (fun _ status -> status = Nostra.Ndk.RelayPool.Connected) |> Map.count
            let statusCmds =
                changes
                |> List.choose (fun (url, status) ->
                    match status with
                    | RelayConnected -> Some $"Connected to {url}"
                    | RelayError error -> Some $"Connection to {url} failed: {error}"
                    | _ -> None)
                |> List.map (SetStatusMessage >> Cmd.ofMsg)
            // The relays each thread's note came from grow as more relays send it
            let threadRelaysCmd =
                Cmd.batch [
                    for column, thread in Home.threads model.Home do
                        match NdkClient.seenOn thread.Note.Id model.Ndk with
                        | relays when relays <> thread.SeenOn ->
                            Cmd.ofMsg (HomeMsg (Home.ThreadMsg (column, Thread.RelaysSeen (thread.Note.Id, relays))))
                        | _ -> ()
                ]
            // And so do those of the note whose info is shown
            let eventInfoRelaysCmd =
                match model.Home.Feed.EventInfo with
                | Some note ->
                    match NdkClient.seenOn note.Id model.Ndk with
                    | relays when relays |> List.exists (fun relay -> not (List.contains relay note.Relays)) ->
                        Cmd.ofMsg (HomeMsg (Home.FeedMsg (Feed.EventInfoRelaysSeen (note.Id, relays))))
                    | _ -> Cmd.none
                | None -> Cmd.none
            // And each author's page shows what the relays have sent of the author since, read
            // against the account its column acts as
            let authorCmd =
                Cmd.batch [
                    for column, page in Home.authors model.Home do
                        let me = model.Home.Columns |> List.tryFind (fun shown -> shown.Id = column) |> Option.bind Home.accountOf
                        let details = authorDetails page.Author me model
                        if not (page.Details |> Option.exists (Author.Details.same details)) then
                            Cmd.ofMsg (AuthorDetailsFound (column, page.Author, details))
                ]
            // And so does the account's own page, in Settings > Account, while it is shown
            let accountPageCmd = accountPageDetails model
            let authorCmd = Cmd.batch [ authorCmd; accountPageCmd ]
            // A relay's failure goes to its log when it starts. A relay that fails again the same
            // way before a snapshot sees it connecting is logged once.
            let now = DateTime.UtcNow
            let store =
                snapshot.Relays
                |> Map.fold (fun store relay status ->
                    match status with
                    | Nostra.Ndk.RelayPool.Failed error when model.RelayStatuses.TryFind relay <> Some status ->
                        DomainStore.logRelay relay { At = now; Kind = LogConnectionFailed; Message = error } store
                    | _ -> store)
                    (DomainStore.setRelaySubscriptions snapshot.RelaySubscriptions model.Store)
            // So does a login that failed (NIP-42), when a snapshot first sees it
            let store =
                snapshot.RelayLogins
                |> Map.fold (fun store relay logins ->
                    let before = DomainStore.relayLogins relay model.Store
                    logins
                    |> List.fold (fun store (account, status) ->
                        match status with
                        | Nostra.Ndk.State.AuthenticationFailed reason
                            when not (before |> List.exists (fun (known, was) -> AuthorId.equals known account && was = status)) ->
                            DomainStore.logRelay relay { At = now; Kind = LogLoginFailed account; Message = reason } store
                        | _ -> store) store) store
                |> DomainStore.setRelayLogins snapshot.RelayLogins
            { model with
                Store = store
                RelayStatuses = snapshot.Relays
                AppSettings = newSettings
                Stats =
                    { model.Stats with
                        EventsStored = snapshot.StoredEvents
                        RelaysConnected = connectedCount
                        ActiveSubscriptions = snapshot.Subscriptions } },
            Cmd.batch (threadRelaysCmd :: eventInfoRelaysCmd :: authorCmd :: statusCmds)
        | RelayLogged (relay, entry) ->
            { model with Store = DomainStore.logRelay relay entry model.Store }, Cmd.none
        | UpdateStats updateFn ->
            { model with Stats = updateFn model.Stats }, Cmd.none
        | TrafficMsg subMsg ->
            let traffic, extMsg = TrafficPanel.update subMsg model.Traffic
            let model = { model with Traffic = traffic }
            match extMsg with
            | TrafficPanel.NoOp -> model, Cmd.none
            | TrafficPanel.ClearLog ->
                RelayTraffic.clear model.Ndk.Traffic
                model, Cmd.none
            | TrafficPanel.ShowRelay relay -> model, Cmd.ofMsg (HomeMsg (Home.FeedMsg (Feed.ViewRelay relay)))
            // The event as the relay sent it or the app sent it: Ndk may not hold it (the spam
            // filter hid it, or nothing kept it)
            | TrafficPanel.InspectEvent event ->
                model, Cmd.ofMsg (HomeMsg (Home.FeedMsg (Feed.ViewEventInfo (toFeedEvent (NdkClient.seenOn event.Id model.Ndk) event))))
        | ConnectToAllRelays ->
            // Connect to all enabled relays
            let connectCmds =
                model.AppSettings.Relays.Relays
                |> List.filter (fun r -> r.Enabled && r.Status = RelayDisconnected)
                |> List.map (fun r -> Cmd.ofMsg (AppSettingsMsg (Settings.RelaysMsg (Relays.Connect r.Url))))
            model, Cmd.batch connectCmds
        | _ -> model, Cmd.none
