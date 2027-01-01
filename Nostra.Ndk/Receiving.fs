namespace Nostra.Ndk

open System
open Nostra
open Nostra.Client
open Nostra.Client.Request
open Nostra.Client.Communication
open Nostra.Client.Response

/// What Ndk does with an event a relay sent: the spam filter judges it, and Ndk keeps it, stores
/// it and passes it on
module Receiving =
    open State
    open Msg
    open Effect
    open RelayPool
    open Subscriptions

    /// Whether a subscription searches (NIP-50). What a search finds is the search's: the events
    /// its relays send are passed on to it even when another subscription brought them first, as
    /// a search for a note the feed shows must find it. Ndk passes every other event on once.
    let searches (subscription: Subscription) =
        subscription.Filters |> List.exists (fun filter -> filter.Search.IsSome)

    /// Whether a subscription is open and searches: what its relays send is passed on to it again
    let wantsEventsAgain (subId: SubscriptionId) (state: LibraryState) =
        state.Subscriptions |> Map.tryFind subId |> Option.exists searches

    /// Whether a subscription asks for an event by its id or its author
    let private asksFor (event: Event) (subscription: Subscription) =
        let id = EventId.toBytes event.Id
        let author = AuthorId.toBytes event.PubKey
        subscription.Filters
        |> List.exists (fun filter ->
            filter.Ids |> List.exists (fun asked -> EventId.toBytes asked = id)
            || filter.Authors |> List.exists (fun asked -> AuthorId.toBytes asked = author))

    /// What the spam filter says of an event, wherever it came from. The accounts' events are
    /// accepted without asking it. A filter that fails hides the event.
    let private verdictOf (uri: Uri) (subId: SubscriptionId) (event: Event) (state: LibraryState) =
        if isAccount event.PubKey state then
            SpamFilter.Accept
        else
            let context : SpamFilter.FilterContext = {
                Relay = uri
                SubscriptionId = subId
                Accounts = state.Accounts
                FollowsOf = fun author -> (getOrCreateUser author state).Contacts
                FollowersAmongFollows = fun author ->
                    state.FollowersAmongFollows |> Map.tryFind (AuthorId.toBytes author) |> Option.defaultValue 0
                ProfileOf = fun author -> state.Users |> Map.tryFind (AuthorId.toBytes author) |> Option.bind _.Profile
            }
            try state.SpamFilter context event
            with ex -> SpamFilter.Hide $"the spam filter failed: {ex.Message}"

    /// What the spam filter says of an event a relay sent. Events the subscription asks for by
    /// id or author are accepted without asking it: what the application asked for by name is
    /// never spam.
    let internal judge (uri: Uri) (subId: SubscriptionId) (event: Event) (state: LibraryState) =
        let asked = state.Subscriptions |> Map.tryFind subId |> Option.exists (asksFor event)
        if not (isWebSocket uri) || asked then SpamFilter.Accept
        else verdictOf uri subId event state

    /// Where `judgeHeld` says the events it judges come from
    let heldUri = Uri "local://held"

    /// What the spam filter says now of an event Ndk holds, as if a relay sent it on a
    /// subscription that does not ask for it by id or author. Events loaded from the store were
    /// judged when they arrived, by the filter of that time if there was one, and relays sending
    /// them again are ignored: an application showing them can judge them again with this.
    let judgeHeld (event: Event) (state: LibraryState) =
        verdictOf heldUri "" event state

    /// Keeps an event the filter hid, in place of an earlier copy of it
    let internal hide (hidden: SpamFilter.HiddenEvent) (state: LibraryState) =
        let id = EventId.toBytes hidden.Event.Id
        let others = state.Hidden |> List.filter (fun h -> EventId.toBytes h.Event.Id <> id)
        { state with Hidden = hidden :: others |> List.truncate SpamFilter.hiddenLimit }

    /// Whether an event a relay sent for a subscription is written to the store: always, unless
    /// the subscription's are not stored (`SubscriptionOptions.Stored`). Then only an account's,
    /// one that tags an account ("p"), or one of an author the accounts follow: what the feed and
    /// the notifications read from the store.
    let private isStored (subId: SubscriptionId) (event: Event) (state: LibraryState) =
        match state.Subscriptions |> Map.tryFind subId with
        | Some subscription when not subscription.Stored ->
            let author = AuthorId.toBytes event.PubKey
            let accounts = state.Accounts |> List.map AuthorId.toHex
            isAccount event.PubKey state
            || event.Tags |> List.exists (function Tag ("p", key :: _) -> List.contains key accounts | _ -> false)
            || state.Accounts |> List.exists (fun account -> (getOrCreateUser account state).Follows |> List.exists ((=) author))
        | _ -> true

    /// Keeps an event a relay sent, records what it says of its author and passes it on
    let internal receive (uri: Uri) (subId: SubscriptionId) (event: Event) (state: LibraryState) =
        let newEvents = EventIndex.add event state.Events

        // Update user metadata based on event kind. A new relay list of an account changes
        // the relays kept open for it.
        let newState = recordUserMetadata event { state with Events = newEvents }

        // Fetch the profile picture of a metadata event
        let imageFetchEffect =
            match event.Kind with
            | Kind.Metadata when state.DownloadsProfilePictures ->
                (getOrCreateUser event.PubKey newState).Profile
                |> Option.filter (fun profile -> not (String.IsNullOrEmpty profile.Picture))
                |> Option.map (fun profile ->
                    let name = if String.IsNullOrEmpty profile.Name then "unknown" else profile.Name
                    FetchProfileImageEffect (event.PubKey, profile.Picture, name))
            | _ -> None

        let notifyEffect = NotifyEventListeners (uri, subId, event, state.Listeners.OnEvent)
        // Only persist events from real relays (not from cache reload), and of a subscription
        // whose events are not stored only what concerns the accounts
        let persistEffect =
            if isWebSocket uri && (isStored subId event state) then Some (PersistEvent event)
            else None
        let effects =
            notifyEffect :: (imageFetchEffect |> Option.toList) @ (persistEffect |> Option.toList)
        // Where the outbox model routes subscriptions may change with it: it is a relay list,
        // or its author has what answers it
        if mayReroute event newState then
            let rerouted, routeEffects = reroute newState
            rerouted, effects @ routeEffects
        else
            newState, effects

    // The author whose profile a message may have brought: rules read it (author.name)
    let internal profileAuthor (msg: Msg) =
        match msg with
        | EventReceived (_, _, event) when event.Kind = Kind.Metadata -> Some event.PubKey
        | _ -> None

    /// Judges the hidden events again when what the filter goes by changed: the filter, the
    /// accounts or their web of trust (a follow list arrived), and an author's when Ndk kept a
    /// new profile of theirs (`profileAuthor`). Those it accepts now are received as if they had
    /// just arrived, oldest first, and marked seen again; those it drops are forgotten. A note
    /// hidden because the follow lists were not in yet shows up once they are.
    let internal judgeHiddenAgain (profileAuthor: AuthorId option) (before: LibraryState) (state: LibraryState) =
        let changed =
            not (obj.ReferenceEquals (before.SpamFilter, state.SpamFilter))
            || not (obj.ReferenceEquals (before.Accounts, state.Accounts))
            || not (obj.ReferenceEquals (before.FollowersAmongFollows, state.FollowersAmongFollows))
        // Only that author's: profiles arrive by hundreds
        let newProfileOf =
            profileAuthor
            |> Option.map AuthorId.toBytes
            |> Option.filter (fun author ->
                let profileIn (s: LibraryState) = s.Users |> Map.tryFind author |> Option.bind _.ProfileFrom
                profileIn before <> profileIn state)
        let judgedAgain (hidden: SpamFilter.HiddenEvent) =
            changed || newProfileOf |> Option.exists (fun author -> AuthorId.toBytes hidden.Event.PubKey = author)
        if not (changed || newProfileOf.IsSome) || List.isEmpty state.Hidden then
            state, []
        else
            let verdicts =
                state.Hidden
                |> List.map (fun hidden ->
                    if judgedAgain hidden then hidden, judge hidden.Relay hidden.SubscriptionId hidden.Event state
                    else hidden, SpamFilter.Hide hidden.Reason)
            let stillHidden =
                verdicts |> List.choose (function hidden, SpamFilter.Hide reason -> Some { hidden with Reason = reason } | _ -> None)
            let accepted =
                verdicts |> List.choose (function hidden, SpamFilter.Accept -> Some hidden | _ -> None) |> List.rev
            accepted
            |> List.fold (fun (s, effects) hidden ->
                let received, more = receive hidden.Relay hidden.SubscriptionId hidden.Event s
                received, effects @ MarkSeen (hidden.Relay, hidden.Event.Id) :: more)
                ({ state with Hidden = stillHidden }, [])
