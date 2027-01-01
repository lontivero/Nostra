namespace Nostra.Ndk

open System
open Nostra
open Nostra.Client
open Nostra.Client.Request
open Nostra.Client.Communication
open Nostra.Client.Response

/// Logins on relays (NIP-42), made when a relay refuses something for want of one
module Logins =
    open State
    open Msg
    open Effect
    open RelayPool
    open Publishing
    open Connections

    /// How long a login has to wait for the relay's challenge, and then for its answer
    let authTimeout = TimeSpan.FromSeconds 10.0

    /// A relay ended a subscription (CLOSED): it counts as its EOSE
    let private closedBy (uri: Uri) (subId: SubscriptionId) (message: string) (state: LibraryState) =
        let closed = recordEose uri subId state |> recordClosed uri subId message
        closed,
        [ SubscriptionClosed (uri, subId, message)
          if allRelaysReceivedEose subId closed then AllEoseReceived subId ]

    let internal signerOf (account: AuthorId) (state: LibraryState) =
        state.Signers |> Map.tryFind (AuthorId.toBytes account)

    /// Who logs in when a relay refuses a subscription for want of a login: the account it is
    /// for, and for the application's, the first account Ndk can sign for
    let private loginFor (subscription: Subscription) (state: LibraryState) =
        match subscription.Owner with
        | Account account -> signerOf account state |> Option.map (fun signer -> account, signer)
        | Application | NamedRelaysOnly ->
            state.Accounts |> List.tryPick (fun account -> signerOf account state |> Option.map (fun signer -> account, signer))

    /// Who logs in when a relay refuses an event for want of a login: its author, or, for an
    /// event Ndk cannot sign for, the first account it can sign for. A gift wrap (NIP-59) is
    /// signed by a key made for it, and relays that want a login before they take one want the
    /// sender's real identity.
    let private loginForEvent (event: Event) (state: LibraryState) =
        match signerOf event.PubKey state with
        | Some signer -> Some (event.PubKey, signer)
        | None ->
            state.Accounts |> List.tryPick (fun account -> signerOf account state |> Option.map (fun signer -> account, signer))

    let internal authenticationOf (uri: Uri) (state: LibraryState) =
        state.Authentication |> Map.tryFind (relayKey uri) |> Option.defaultValue RelayAuthentication.empty

    let private withAuthentication (uri: Uri) (auth: RelayAuthentication) (state: LibraryState) =
        { state with Authentication = Map.add (relayKey uri) auth state.Authentication }

    let internal loginOf (uri: Uri) (account: AuthorId) (state: LibraryState) =
        (authenticationOf uri state).Accounts |> Map.tryFind (AuthorId.toBytes account)

    let internal withLogin (uri: Uri) (login: AccountAuthentication) (state: LibraryState) =
        let auth = authenticationOf uri state
        withAuthentication uri { auth with Accounts = Map.add (AuthorId.toBytes login.Account) login auth.Accounts } state

    /// The relay's connection, while it is connected
    let internal connectedClient (uri: Uri) (state: LibraryState) =
        match tryGetRelay uri state.RelayPool with
        | Some { Status = Connected; Client = Some client } -> Some client
        | _ -> None

    /// Whether the relay of this connection is connected and holds it
    let internal isCurrent (uri: Uri) (client: RelayClient) (state: LibraryState) =
        match tryGetRelay uri state.RelayPool with
        | Some ({ Status = Connected } as relay) -> holds client relay
        | _ -> false

    /// Whether a connected relay gets this subscription
    let private relayGets (uri: Uri) (subId: SubscriptionId) (state: LibraryState) =
        match tryGetRelay uri state.RelayPool, state.Subscriptions |> Map.tryFind subId with
        | Some relay, Some subscription -> getsNow subId subscription relay
        | _ -> false

    /// The filters a relay gets of a subscription (`filtersOn`): its own part when the outbox
    /// model routes it there
    let private filtersOnRelay (uri: Uri) (subId: SubscriptionId) (state: LibraryState) =
        match tryGetRelay uri state.RelayPool, state.Subscriptions |> Map.tryFind subId with
        | Some relay, Some subscription -> filtersOn subId relay.Uri relay.Reasons subscription
        | _ -> []

    /// What a relay refused for want of a login
    type private Refused =
        | RefusedSubscription of SubscriptionId * string
        | RefusedEvent of Event * string

    /// Signs the account's login, answering this challenge. It has `authTimeout` to be answered.
    let private startLogin (uri: Uri) (client: RelayClient) (challenge: string) (signer: Signer) (login: AccountAuthentication) =
        { login with Status = Authenticating None },
        [ SignAuthenticationEffect (uri, client, challenge, login.Account, signer)
          DispatchAfter (authTimeout, AuthenticationTimedOut (uri, client, login.Account, Authenticating None)) ]

    /// The account logged in: what waited for it is sent again, once
    let internal loggedIn (uri: Uri) (client: RelayClient) (login: AccountAuthentication) (state: LibraryState) =
        let subscriptions =
            login.WaitingSubscriptions
            |> List.rev
            |> List.choose (fun (subId, _) ->
                if relayGets uri subId state then Some (subId, filtersOnRelay uri subId state) else None)
        let auth = authenticationOf uri state
        let resent =
            { auth with
                Accounts = Map.add (AuthorId.toBytes login.Account) { login with Status = Authenticated; WaitingSubscriptions = []; WaitingEvents = [] } auth.Accounts
                ResentSubscriptions = subscriptions |> List.fold (fun ids (subId, _) -> Set.add subId ids) auth.ResentSubscriptions
                ResentEvents = login.WaitingEvents |> List.fold (fun ids (event, _) -> Set.add event.Id ids) auth.ResentEvents }
        login.WaitingEvents
        |> List.fold (fun (s, effects) (event, _) ->
            let sent, more = sendOn uri client event s
            sent, effects @ more)
            (withAuthentication uri resent state,
             [ for subId, filters in subscriptions -> SubscribeOnRelayEffect (client, subId, filters) ])

    /// The account could not log in: what waited for it is refused for good, with what the relay
    /// said when it refused it
    let internal loginFailed (uri: Uri) (login: AccountAuthentication) (reason: string) (state: LibraryState) =
        let failed = withLogin uri { login with Status = AuthenticationFailed reason; WaitingSubscriptions = []; WaitingEvents = [] } state
        let closed, closeEffects =
            login.WaitingSubscriptions
            |> List.rev
            |> List.fold (fun (s, effects) (subId, message) ->
                if relayGets uri subId s then
                    let closed, more = closedBy uri subId message s
                    closed, effects @ more
                else s, effects) (failed, [])
        closed,
        closeEffects @ [ for event, message in login.WaitingEvents -> NotifyAckListeners (uri, event.Id, false, message, state.Listeners.OnAck) ]

    /// Keeps what a relay refused for want of the account's login until it logs in, and starts
    /// its login if it has not: at once when the relay sent its challenge, else once it does
    let private waitForLogin (uri: Uri) (client: RelayClient) (account: AuthorId) (signer: Signer) (refused: Refused) (state: LibraryState) =
        let login, isNew =
            match loginOf uri account state with
            | Some login -> login, false
            | None -> { Account = account; Status = AwaitingChallenge; WaitingSubscriptions = []; WaitingEvents = [] }, true
        let waiting =
            match refused with
            | RefusedSubscription (subId, message) ->
                { login with WaitingSubscriptions = (subId, message) :: (login.WaitingSubscriptions |> List.filter (fst >> (<>) subId)) }
            | RefusedEvent (event, message) ->
                let others = login.WaitingEvents |> List.filter (fun (waiting, _) -> waiting.Id <> event.Id)
                { login with WaitingEvents = others @ [ event, message ] }
        match isNew, (authenticationOf uri state).Challenge with
        | true, Some challenge ->
            let started, effects = startLogin uri client challenge signer waiting
            withLogin uri started state, effects
        | true, None ->
            withLogin uri waiting state,
            [ DispatchAfter (authTimeout, AuthenticationTimedOut (uri, client, account, AwaitingChallenge)) ]
        | false, _ ->
            withLogin uri waiting state, []

    /// A relay ended a subscription. For want of a login, it waits for the login of the account it
    /// is for, unless that account cannot log in, failed to, or logged in and it was sent again
    /// already. Otherwise it is closed: that counts as its EOSE.
    let internal subscriptionClosed (uri: Uri) (subId: SubscriptionId) (message: string) (state: LibraryState) =
        let login =
            match connectedClient uri state, state.Subscriptions |> Map.tryFind subId with
            | Some client, Some subscription when isAuthRequired message && relayGets uri subId state ->
                loginFor subscription state |> Option.map (fun (account, signer) -> client, subscription, account, signer)
            | _ -> None
        match login with
        | Some (client, subscription, account, signer) ->
            let auth = authenticationOf uri state
            match loginOf uri account state |> Option.map _.Status with
            | None | Some AwaitingChallenge | Some (Authenticating _) ->
                waitForLogin uri client account signer (RefusedSubscription (subId, message)) state
            | Some Authenticated when not (auth.ResentSubscriptions.Contains subId) ->
                // Sent before the login, and answered after the relay took it
                withAuthentication uri { auth with ResentSubscriptions = Set.add subId auth.ResentSubscriptions } state,
                [ SubscribeOnRelayEffect (client, subId, filtersOnRelay uri subId state) ]
            | Some Authenticated | Some (AuthenticationFailed _) ->
                closedBy uri subId message state
        | None ->
            closedBy uri subId message state

    /// A relay answered an event published on it. Refused for want of a login, it waits for the
    /// login of its author (`loginForEvent`), as `subscriptionClosed` says for a subscription. The ack listeners
    /// hear only what is final.
    let internal eventAnswered (uri: Uri) (eventId: EventId) (accepted: bool) (message: string) (state: LibraryState) =
        let refusal awaited = awaited, [ NotifyAckListeners (uri, eventId, accepted, message, state.Listeners.OnAck) ]
        match stopAwaiting uri eventId state with
        | Some awaited when not accepted && isAuthRequired message ->
            let event = EventIndex.tryFind eventId awaited.Events
            match connectedClient uri awaited, event with
            | Some client, Some event ->
                match loginForEvent event awaited with
                | Some (account, signer) ->
                    let auth = authenticationOf uri awaited
                    match loginOf uri account awaited |> Option.map _.Status with
                    | None | Some AwaitingChallenge | Some (Authenticating _) ->
                        waitForLogin uri client account signer (RefusedEvent (event, message)) awaited
                    | Some Authenticated when not (auth.ResentEvents.Contains eventId) ->
                        // Sent before the login, and answered after the relay took it
                        sendOn uri client event (withAuthentication uri { auth with ResentEvents = Set.add eventId auth.ResentEvents } awaited)
                    | Some Authenticated | Some (AuthenticationFailed _) -> refusal awaited
                | None -> refusal awaited
            | _ -> refusal awaited
        | awaited -> refusal (awaited |> Option.defaultValue state)

    /// The login sent to a relay as this event, if it is one
    let internal loginSentAs (uri: Uri) (eventId: EventId) (state: LibraryState) =
        (authenticationOf uri state).Accounts.Values
        |> Seq.tryFind (fun login -> login.Status = Authenticating (Some eventId))

    /// A relay sent its challenge: the accounts that waited for it log in
    let internal challengeReceived (uri: Uri) (challenge: string) (state: LibraryState) =
        match connectedClient uri state with
        | Some client ->
            let auth = { authenticationOf uri state with Challenge = Some challenge }
            auth.Accounts.Values
            |> Seq.filter (fun login -> login.Status = AwaitingChallenge)
            |> Seq.fold (fun (s, effects) login ->
                match signerOf login.Account s with
                | Some signer ->
                    let started, more = startLogin uri client challenge signer login
                    withLogin uri started s, effects @ more
                | None ->
                    let failed, more = loginFailed uri login "the app can no longer sign for the account" s
                    failed, effects @ more) (withAuthentication uri auth state, [])
        | None ->
            state, []

    /// The subscriptions relays ended for want of a login before the account could log in, which
    /// it can now: they wait for its login, as if just ended
    let internal closedBeforeSigner (account: AuthorId) (state: LibraryState) =
        let key = AuthorId.toBytes account
        [ for KeyValue (subId, relays) in state.ClosedByRelay do
            match state.Subscriptions |> Map.tryFind subId with
            | Some subscription when loginFor subscription state |> Option.exists (fun (login, _) -> AuthorId.toBytes login = key) ->
                for KeyValue (relay, message) in relays do
                    let uri = Uri relay
                    if isAuthRequired message && relayGets uri subId state && (loginOf uri account state).IsNone then
                        relay, uri, subId, message
            | _ -> () ]
        |> List.fold (fun (s: LibraryState, effects) (relay, uri, subId, message) ->
            let reopened =
                { s with
                    EoseReceived = s.EoseReceived |> Map.change subId (Option.map (Set.remove relay))
                    ClosedByRelay = s.ClosedByRelay |> Map.change subId (Option.map (Map.remove relay)) }
            let waiting, more = subscriptionClosed uri subId message reopened
            waiting, effects @ more) (state, [])
