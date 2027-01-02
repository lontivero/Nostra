namespace Nostra.Ndk

open System
open Nostra
open Nostra.Client
open Nostra.Client.Request
open Nostra.Client.Communication
open Nostra.Client.Response

/// Sending subscriptions to the relays that get them, and routing them by the outbox model
/// (NIP-65): what `Update` does with a subscription
module Subscriptions =
    open State
    open Msg
    open Effect
    open RelayPool

    /// The subscriptions a connected relay starts or stops getting, or gets other filters of,
    /// when the reasons it is open change from `before` to `after`: a relay routed part of a
    /// subscription by the outbox model gets all of it once its owner's subscriptions go there
    let internal subscriptionChanges (uri: Uri) (client: RelayClient) (before: Set<RelayReason>) (after: Set<RelayReason>) (state: LibraryState) =
        [ for KeyValue (subId, subscription) in state.Subscriptions do
            let got = filtersOn subId uri before subscription
            let gets = filtersOn subId uri after subscription
            match got.IsEmpty, gets.IsEmpty with
            | true, false -> SubscribeOnRelayEffect (client, subId, gets)
            | false, true -> UnsubscribeOnRelayEffect (client, subId)
            | false, false when not (obj.ReferenceEquals (got, gets)) -> SubscribeOnRelayEffect (client, subId, gets)
            | _ -> () ]

    /// Closes subscriptions on the connected relays that got them
    let internal closeSubscriptions (subscriptions: Map<SubscriptionId, Subscription>) (state: LibraryState) =
        [ for KeyValue (subId, subscription) in subscriptions do
            for relay in state.RelayPool.Relays.Values do
                match relay.Status, relay.Client with
                | Connected, Some client when receivesSubscription subId subscription relay.Reasons ->
                    UnsubscribeOnRelayEffect (client, subId)
                | _ -> () ]

    /// Sends a subscription to the connected relays that get it, each the filters it gets
    /// (`filtersOn`). The relays it names or routes to get it once `reconcile` has connected
    /// them, or given them the reason. A subscription with the same id is replaced: it is closed
    /// on the relays the new one does not go to.
    let private send (subId: SubscriptionId) (subscription: Subscription) (state: LibraryState) =
        let previous = state.Subscriptions |> Map.tryFind subId
        let effects =
            [ for relay in state.RelayPool.Relays.Values do
                match relay.Status, relay.Client with
                | Connected, Some client ->
                    let filters = filtersOn subId relay.Uri relay.Reasons subscription
                    if not filters.IsEmpty then
                        SubscribeOnRelayEffect (client, subId, filters)
                    elif previous |> Option.exists (fun old -> not (filtersOn subId relay.Uri relay.Reasons old).IsEmpty) then
                        UnsubscribeOnRelayEffect (client, subId)
                | _ -> () ]
        // Sent again: what relays said of the one it replaces is forgotten, and so is what waited
        // for a login, which the relays will say again if they still want one
        let forgetLogins (auth: RelayAuthentication) =
            { auth with
                Accounts = auth.Accounts |> Map.map (fun _ login -> { login with WaitingSubscriptions = login.WaitingSubscriptions |> List.filter (fst >> (<>) subId) })
                ResentSubscriptions = Set.remove subId auth.ResentSubscriptions }
        { state with
            Subscriptions = Map.add subId subscription state.Subscriptions
            EoseReceived = Map.remove subId state.EoseReceived
            ClosedByRelay = Map.remove subId state.ClosedByRelay
            Authentication = if Map.isEmpty state.Authentication then state.Authentication else state.Authentication |> Map.map (fun _ auth -> forgetLogins auth) },
        effects

    /// The id of the subscription Ndk asks the application's relays with for the relay lists
    /// (NIP-65) the outbox model needs
    let relayListsSubscription : SubscriptionId = State.relayListsSubscription

    // The users a subscription's routes lack the relay lists of (`Subscription.LacksRelayLists`)
    let private lacking (routes: Outbox.ReadRoutes) = routes.Unknown |> List.map AuthorId.toBytes |> Set.ofList

    /// Where the outbox model routes a subscription, from what Ndk holds now. None for one that
    /// does not go by it.
    let private routesOf (subscription: Subscription) (state: LibraryState) =
        subscription.Outbox
        |> Option.map (fun seenOn ->
            let authorOf hex =
                EventId.parse hex
                |> Result.toOption
                |> Option.bind (fun id -> EventIndex.tryFind id state.Events)
                |> Option.map _.PubKey
            Outbox.readRoutes state.Users authorOf seenOn subscription.Filters)

    /// Asks the application's relays for the relay lists of these users that Ndk has not asked
    /// for yet (`relayListsSubscription`, closed once every relay answered it). Asked again
    /// while it is open, it asks for the lists it asked for that have not arrived too.
    let private askRelayLists (users: AuthorId list) (state: LibraryState) =
        let fresh = users |> List.filter (fun user -> not (state.RelayListsAsked.Contains (AuthorId.toBytes user)))
        if fresh.IsEmpty then
            state, []
        else
            let waiting =
                state.Subscriptions
                |> Map.tryFind relayListsSubscription
                |> Option.map (fun subscription -> subscription.Filters |> List.collect _.Authors)
                |> Option.defaultValue []
                |> List.filter (fun user -> (getOrCreateUser user state).RelaysFrom.IsNone)
            let asked = fresh |> List.fold (fun asked user -> Set.add (AuthorId.toBytes user) asked) state.RelayListsAsked
            let filter = Filter.all |> Filter.kinds [ Kind.RelayList ] |> Filter.authors (waiting @ fresh)
            send relayListsSubscription (Subscription.create Application [] [ filter ]) { state with RelayListsAsked = asked }

    /// Closes the request for relay lists once every relay answered it. The subscriptions that
    /// waited for it (`allRelaysReceivedEose`) and that every relay they go to has answered are
    /// answered then: the relays the lists named got them as they arrived, and are waited for.
    let internal closeAnsweredRelayLists (state: LibraryState) =
        match state.Subscriptions |> Map.tryFind relayListsSubscription with
        | Some subscription when allRelaysReceivedEose relayListsSubscription state ->
            let closed = { state with Subscriptions = Map.remove relayListsSubscription state.Subscriptions }
            let answered =
                [ for KeyValue (subId, waited) in closed.Subscriptions do
                    if not waited.LacksRelayLists.IsEmpty
                       && allRelaysReceivedEose subId closed
                       && not (allRelaysReceivedEose subId state) then
                        AllEoseReceived subId ]
            closed, closeSubscriptions (Map.ofList [ relayListsSubscription, subscription ]) state @ answered
        | _ -> state, []

    /// Subscribes, as `send` does, with these options. One that goes by the outbox model also
    /// goes where `Outbox.readRoutes` says, given the relays each event it names by id was seen
    /// on (`seenOn`, by the id's hex), and Ndk asks for the relay lists that needs and it lacks.
    let internal subscribe (owner: SubscriptionOwner) (subId: SubscriptionId) (options: SubscriptionOptions) (seenOn: Map<string, Uri list>) (filters: SubscriptionFilter list) (state: LibraryState) =
        let subscription =
            { Subscription.create owner options.Relays filters with
                Outbox = if options.Outbox then Some seenOn else None
                Stored = options.Stored }
        match routesOf subscription state with
        | Some routes ->
            let sent, effects = send subId { subscription with Routes = routes.Routes; LacksRelayLists = lacking routes } state
            let asked, more = askRelayLists routes.Unknown sent
            asked, effects @ more
        | None ->
            send subId subscription state

    /// Whether an event may change where the outbox model routes a subscription: the relay list
    /// Ndk keeps of its author, or an event such a subscription names in a tag, whose author's
    /// relays have what answers it
    let internal mayReroute (event: Event) (state: LibraryState) =
        (event.Kind = Kind.RelayList && holdsUserMetadata event state)
        || (state.Subscriptions
            |> Map.exists (fun _ subscription ->
                subscription.Outbox.IsSome
                && (let id = EventId.toHex event.Id
                    subscription.Filters
                    |> List.exists (fun filter ->
                        Filter.tagConditions filter
                        |> List.exists (fun (name, values) -> (name = "e" || name = "E" || name = "q") && List.contains id values)))))

    /// Routes again the subscriptions that go by the outbox model, from what Ndk holds now. The
    /// connected relays whose part changed get it again (a REQ with the same id replaces it),
    /// those that get none now are closed, and the relays it routes to now get it once
    /// `reconcile` has connected them. What relays answered before stays recorded.
    let internal reroute (state: LibraryState) =
        let valuesOf (routes: Map<string, Route>) = routes |> Map.map (fun _ route -> route.Values)
        state.Subscriptions
        |> Map.fold (fun (s: LibraryState, effects) subId subscription ->
            match routesOf subscription s with
            | Some routes when valuesOf routes.Routes <> valuesOf subscription.Routes ->
                let rerouted = { subscription with Routes = routes.Routes; LacksRelayLists = lacking routes }
                let changes =
                    [ for relay in s.RelayPool.Relays.Values do
                        match relay.Status, relay.Client with
                        | Connected, Some client ->
                            let got = filtersOn subId relay.Uri relay.Reasons subscription
                            let gets = filtersOn subId relay.Uri relay.Reasons rerouted
                            match got.IsEmpty, gets.IsEmpty with
                            | false, true -> UnsubscribeOnRelayEffect (client, subId)
                            | _, false when not (obj.ReferenceEquals (got, gets)) -> SubscribeOnRelayEffect (client, subId, gets)
                            | _ -> ()
                        | _ -> () ]
                let asked, more = askRelayLists routes.Unknown { s with Subscriptions = Map.add subId rerouted s.Subscriptions }
                asked, effects @ changes @ more
            | _ -> s, effects) (state, [])
