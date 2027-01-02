module NdkTests

open System
open System.IO
open Nostra
open Nostra.Client
open Nostra.Client.Communication
open Nostra.Ndk
open Nostra.Ndk.SeenEvents
open Nostra.Ndk.RelayPool
open Nostra.Ndk.State
open Nostra.Ndk.Msg
open Nostra.Ndk.Effect
open Nostra.Ndk.Subscriptions
open Nostra.Ndk.Connections
open Nostra.Ndk.Logins
open Nostra.Ndk.Receiving
open Nostra.Ndk.Update
open Xunit
open FsUnit.Xunit

let createTestEvent (createdAt: DateTime) (content: string) =
    let secret = SecretKey.createNewRandom ()
    { Event.createNote content with CreatedAt = createdAt }
    |> Event.sign secret

let createTestEventWithKind (kind: Kind) (content: string) =
    let secret = SecretKey.createNewRandom ()
    { Event.createNote content with Kind = kind }
    |> Event.sign secret

/// The spam filter of rules written in CEL (`SpamRules`), with Ndk's variables and this clock
let spamRulesAt (now: unit -> DateTime) (text: string) : SpamFilter.SpamFilter =
    match SpamRules.parse (SpamRules.language (SpamRules.variables now)) text with
    | Ok rules -> SpamRules.filter rules
    | Error problems -> failwithf "The rules have problems: %s" (problems |> List.map SpamRules.Problem.text |> String.concat "; ")

/// The same, at the time it is
let spamRules (text: string) = spamRulesAt (fun () -> DateTime.UtcNow) text

let testUri1 = Uri "wss://relay1.example.com"
let testUri2 = Uri "wss://relay2.example.com"

let dummyConnector : ConnectToRelay =
    fun _ _ -> async { return failwith "Dummy connector" }

type ``SeenEvents tests``() =

    [<Fact>]
    let ``tryAdd returns true for new event`` () =
        let seen = SeenEvents.create ()
        let event = createTestEvent DateTime.UtcNow "test"

        let isNew = SeenEvents.tryAdd testUri1 event.Id seen

        isNew |> should equal true

    [<Fact>]
    let ``tryAdd returns false for duplicate event from same relay`` () =
        let seen = SeenEvents.create ()
        let event = createTestEvent DateTime.UtcNow "test"

        SeenEvents.tryAdd testUri1 event.Id seen |> ignore
        let isNew = SeenEvents.tryAdd testUri1 event.Id seen

        isNew |> should equal false

    [<Fact>]
    let ``tryAdd returns false for duplicate event from different relay but tracks relay`` () =
        let seen = SeenEvents.create ()
        let event = createTestEvent DateTime.UtcNow "test"

        SeenEvents.tryAdd testUri1 event.Id seen |> ignore
        let isNew = SeenEvents.tryAdd testUri2 event.Id seen

        isNew |> should equal false
        let relays = SeenEvents.getRelays event.Id seen
        relays |> should contain testUri1
        relays |> should contain testUri2
        relays |> List.length |> should equal 2


type ``RelayPool tests``() =

    [<Fact>]
    let ``addRelay adds relay to pool`` () =
        let pool = RelayPool.create dummyConnector

        let newPool = RelayPool.addRelay testUri1 Connecting None pool

        RelayPool.hasRelay testUri1 newPool |> should equal true
        RelayPool.hasRelay testUri2 newPool |> should equal false

    [<Fact>]
    let ``updateRelayStatus changes relay status`` () =
        let pool =
            RelayPool.create dummyConnector
            |> RelayPool.addRelay testUri1 Connecting None

        let newPool = RelayPool.updateRelayStatus testUri1 Connected None pool

        RelayPool.isConnected testUri1 newPool |> should equal true

    [<Fact>]
    let ``connectedClients only returns connected relays with clients`` () =
        let mockClient : RelayClient = {
            publish = fun _ -> ()
            subscribe = fun _ _ -> ()
            unsubscribe = fun _ -> ()
            authenticate = fun _ -> ()
            startListening = fun _ _ -> async { () }
            disconnect = fun () -> async { () }
        }

        let pool =
            RelayPool.create dummyConnector
            |> RelayPool.addRelay testUri1 Connected (Some mockClient)
            |> RelayPool.addRelay testUri2 Connecting None

        let clients = RelayPool.connectedClients pool

        clients |> List.length |> should equal 1
        clients |> List.head |> fst |> should equal testUri1


type ``State tests``() =

    [<Fact>]
    let ``insertSorted maintains descending order by CreatedAt`` () =
        let now = DateTime.UtcNow
        let event1 = createTestEvent (now.AddMinutes(-10.0)) "oldest"
        let event2 = createTestEvent (now.AddMinutes(-5.0)) "middle"
        let event3 = createTestEvent now "newest"

        let events =
            []
            |> EventIndex.insertSorted event2
            |> EventIndex.insertSorted event1
            |> EventIndex.insertSorted event3

        events |> List.length |> should equal 3
        events.[0].Content |> should equal "newest"
        events.[1].Content |> should equal "middle"
        events.[2].Content |> should equal "oldest"

    [<Fact>]
    let ``updateUser creates new user metadata when not exists`` () =
        let state = State.empty dummyConnector
        let secret = SecretKey.createNewRandom ()
        let authorId = SecretKey.getPubKey secret

        let newState = State.updateUser authorId (UserMetadata.withFollows [ AuthorId.toBytes authorId ]) state

        let user = State.getOrCreateUser authorId newState
        user.Contacts |> List.map AuthorId.toBytes |> should contain (AuthorId.toBytes authorId)


type ``Update tests``() =

    [<Fact>]
    let ``ConnectToRelay generates ConnectToRelayEffect for new relay`` () =
        let state = State.empty dummyConnector

        let newState, effects = update (ConnectToRelay testUri1) state

        effects |> List.length |> should equal 1
        match effects.[0] with
        | ConnectToRelayEffect uri ->
            uri |> should equal testUri1
        | _ -> failwith "Expected ConnectToRelayEffect"

        RelayPool.hasRelay testUri1 newState.RelayPool |> should equal true

    [<Fact>]
    let ``ConnectToRelay does nothing for existing relay`` () =
        let state =
            { State.empty dummyConnector with
                RelayPool = RelayPool.addRelay testUri1 Connecting None (RelayPool.create dummyConnector) }

        let _, effects = update (ConnectToRelay testUri1) state

        effects |> should be Empty

    [<Fact>]
    let ``Subscribe stores subscription and creates effects for connected relays`` () =
        let mockClient : RelayClient = {
            publish = fun _ -> ()
            subscribe = fun _ _ -> ()
            unsubscribe = fun _ -> ()
            authenticate = fun _ -> ()
            startListening = fun _ _ -> async { () }
            disconnect = fun () -> async { () }
        }

        let state =
            { State.empty dummyConnector with
                RelayPool =
                    RelayPool.create dummyConnector
                    |> RelayPool.addRelay testUri1 Connected (Some mockClient)
                    |> RelayPool.setReasons testUri1 (Set.singleton Chosen)
                ChosenRelays = Map.ofList [RelayPool.relayKey testUri1, testUri1] }

        let filters = [Nostra.Client.Request.Filter.all |> Nostra.Client.Request.Filter.kinds [Kind.Text]]
        let newState, effects = update (Subscribe (Application, "test-sub", filters)) state

        newState.Subscriptions |> Map.containsKey "test-sub" |> should equal true
        effects |> List.length |> should equal 1
        match effects.[0] with
        | SubscribeOnRelayEffect (_, subId, _) ->
            subId |> should equal "test-sub"
        | _ -> failwith "Expected SubscribeOnRelayEffect"


// ============================================================================
// INTEGRATION TESTS - Complex scenarios proving NDK usefulness
// ============================================================================

module TestHelpers =
    let createMockClient () : RelayClient = {
        publish = fun _ -> ()
        subscribe = fun _ _ -> ()
        unsubscribe = fun _ -> ()
        authenticate = fun _ -> ()
        startListening = fun _ _ -> async { () }
        disconnect = fun () -> async { () }
    }

    /// A subscription for the application
    let appSubscription filters : Subscription = Subscription.create Application [] filters

    /// A state where the application chose these relays and they are connected
    let createConnectedState (relays: Uri list) =
        let client = createMockClient ()
        let pool =
            relays
            |> List.fold (fun p uri ->
                p
                |> RelayPool.addRelay uri Connected (Some client)
                |> RelayPool.setReasons uri (Set.singleton Chosen))
                (RelayPool.create dummyConnector)
        { State.empty dummyConnector with
            RelayPool = pool
            ChosenRelays = relays |> List.map (fun uri -> RelayPool.relayKey uri, uri) |> Map.ofList }

    /// The relays connected by these effects
    let connectEffects effects =
        effects |> List.choose (function ConnectToRelayEffect uri -> Some uri | _ -> None)

    /// The relays closed by these effects
    let disconnectEffects effects =
        effects |> List.choose (function DisconnectFromRelayEffect (uri, _) -> Some uri | _ -> None)

    /// Runs the messages one after the other, returning the final state and every effect
    let updateAll (msgs: Msg list) (state: LibraryState) =
        msgs |> List.fold (fun (s, effects) msg ->
            let s', more = update msg s
            s', effects @ more) (state, [])

    let createProfileEvent (secret: SecretKey) (name: string) (about: string) =
        let profileJson = sprintf """{"name":"%s","about":"%s","picture":"https://example.com/pic.jpg"}""" name about
        { Event.createNote profileJson with Kind = Kind.Metadata }
        |> Event.sign secret

    let createContactsEvent (secret: SecretKey) (contacts: AuthorId list) =
        let tags = contacts |> List.map (fun c -> Tag.create "p" [Nostra.Utils.toHex (AuthorId.toBytes c)])
        { Event.createNote "" with Kind = Kind.Contacts; Tags = tags }
        |> Event.sign secret

    let createRelayListEvent (secret: SecretKey) (relays: string list) =
        let tags = relays |> List.map (fun r -> Tag.create "r" [r])
        { Event.createNote "" with Kind = Kind.RelayList; Tags = tags }
        |> Event.sign secret

    /// An author whose relay list Ndk received, with these relays
    let accountListing (relays: Uri list) (state: LibraryState) =
        let secret = SecretKey.createNewRandom ()
        let relayList = createRelayListEvent secret (relays |> List.map string)
        let withList, _ = update (EventReceived (testUri1, "metadata", relayList)) state
        secret, SecretKey.getPubKey secret, withList

    /// The relays connected, each one as it would answer
    let connected (relays: Uri list) (state: LibraryState) =
        updateAll [ for relay in relays -> RelayConnected (relay, createMockClient ()) ] state

    /// The relay of `state`'s pool that has this connection
    let relayOf (state: LibraryState) (client: RelayClient) =
        state.RelayPool.Relays.Values
        |> Seq.tryFind (fun relay -> relay.Client |> Option.exists (fun c -> obj.ReferenceEquals (c, client)))
        |> Option.map (fun relay -> string relay.Uri)

    /// The relays of `state`'s pool that effects send a subscription to, in order
    let subscribedOn (subId: SubscriptionId) (state: LibraryState) effects =
        effects
        |> List.choose (function SubscribeOnRelayEffect (client, id, _) when id = subId -> relayOf state client | _ -> None)
        |> List.sort

    /// The relays of `state`'s pool that effects close a subscription on, in order
    let closedOn (subId: SubscriptionId) (state: LibraryState) effects =
        effects
        |> List.choose (function UnsubscribeOnRelayEffect (client, id) when id = subId -> relayOf state client | _ -> None)
        |> List.sort

open TestHelpers


type ``EventReceived parses metadata correctly``() =

    [<Fact>]
    let ``Profile event is parsed and stored in user metadata`` () =
        let state = createConnectedState [testUri1]
        let secret = SecretKey.createNewRandom ()
        let authorId = SecretKey.getPubKey secret
        let profileEvent = createProfileEvent secret "Alice" "Nostr enthusiast"

        let newState, effects = update (EventReceived (testUri1, "profiles", profileEvent)) state

        let user = State.getOrCreateUser authorId newState
        user.Profile |> should not' (equal None)
        user.Profile.Value.Name |> should equal "Alice"
        user.Profile.Value.About |> should equal "Nostr enthusiast"

        // Should trigger image fetch effect
        effects |> List.exists (function FetchProfileImageEffect _ -> true | _ -> false) |> should equal true

    [<Fact>]
    let ``A profile's picture is not downloaded once downloads are turned off`` () =
        let state, _ = update (SetProfilePictureDownloads false) (createConnectedState [testUri1])
        let profileEvent = createProfileEvent (SecretKey.createNewRandom ()) "Alice" "Nostr enthusiast"

        let newState, effects = update (EventReceived (testUri1, "profiles", profileEvent)) state

        (State.getOrCreateUser profileEvent.PubKey newState).Profile.Value.Name |> should equal "Alice"
        effects |> List.exists (function FetchProfileImageEffect _ -> true | _ -> false) |> should equal false

    [<Fact>]
    let ``Contacts event is parsed and stored in user metadata`` () =
        let state = createConnectedState [testUri1]
        let secret = SecretKey.createNewRandom ()
        let authorId = SecretKey.getPubKey secret

        let contact1 = SecretKey.createNewRandom () |> SecretKey.getPubKey
        let contact2 = SecretKey.createNewRandom () |> SecretKey.getPubKey
        let contactsEvent = createContactsEvent secret [contact1; contact2]

        let newState, _ = update (EventReceived (testUri1, "metadata", contactsEvent)) state

        let user = State.getOrCreateUser authorId newState
        user.Contacts |> List.length |> should equal 2
        // Compare by bytes since AuthorId doesn't have structural equality
        let contactBytes = user.Contacts |> List.map AuthorId.toBytes |> List.map Nostra.Utils.toHex
        contactBytes |> should contain (contact1 |> AuthorId.toBytes |> Nostra.Utils.toHex)
        contactBytes |> should contain (contact2 |> AuthorId.toBytes |> Nostra.Utils.toHex)

    [<Fact>]
    let ``RelayList event is parsed and stored in user metadata`` () =
        let state = createConnectedState [testUri1]
        let secret = SecretKey.createNewRandom ()
        let authorId = SecretKey.getPubKey secret
        let relayListEvent = createRelayListEvent secret ["wss://relay1.com"; "wss://relay2.com"]

        let newState, _ = update (EventReceived (testUri1, "metadata", relayListEvent)) state

        let user = State.getOrCreateUser authorId newState
        user.Relays |> List.length |> should equal 2
        user.Relays |> List.map (fst >> string) |> should contain "wss://relay1.com/"


type ``EOSE workflow triggers AllEoseReceived effect``() =

    [<Fact>]
    let ``All relays sending EOSE generates AllEoseReceived effect`` () =
        let state =
            { createConnectedState [testUri1; testUri2] with
                Subscriptions = Map.ofList ["my-subscription", appSubscription []] }

        // First relay sends EOSE - should NOT generate AllEoseReceived yet
        let state1, effects1 = update (RelayMessageReceived (testUri1, Nostra.Client.Response.RMEOSE "my-subscription")) state
        effects1 |> List.exists (function AllEoseReceived _ -> true | _ -> false) |> should equal false

        // Second relay sends EOSE - now all relays have responded
        let _, effects2 = update (RelayMessageReceived (testUri2, Nostra.Client.Response.RMEOSE "my-subscription")) state1
        effects2 |> List.exists (function AllEoseReceived "my-subscription" -> true | _ -> false) |> should equal true

    [<Fact>]
    let ``Single relay sending EOSE generates AllEoseReceived effect`` () =
        let state =
            { createConnectedState [testUri1] with
                Subscriptions = Map.ofList ["test-sub", appSubscription []] }

        let _, effects = update (RelayMessageReceived (testUri1, Nostra.Client.Response.RMEOSE "test-sub")) state

        effects |> List.exists (function AllEoseReceived "test-sub" -> true | _ -> false) |> should equal true


type ``Multi-relay coordination``() =

    [<Fact>]
    let ``Events are stored only once regardless of relay count`` () =
        let state = createConnectedState [testUri1; testUri2]
        let event = createTestEvent DateTime.UtcNow "Hello Nostr"

        // Receive same event from first relay
        let state1, _ = update (EventReceived (testUri1, "feed", event)) state
        EventIndex.count state1.Events |> should equal 1

        // Receive it from the second relay: SeenEvents passes an event on once, and the index
        // holds it once even when it comes again
        let state2, _ = update (EventReceived (testUri2, "feed", event)) state1
        EventIndex.count state2.Events |> should equal 1

    [<Fact>]
    let ``Subscribe broadcasts to all connected relays`` () =
        let state = createConnectedState [testUri1; testUri2]
        let filters = [Nostra.Client.Request.Filter.all |> Nostra.Client.Request.Filter.kinds [Kind.Text]]

        let _, effects = update (Subscribe (Application, "feed", filters)) state

        let subscribeEffects = effects |> List.filter (function SubscribeOnRelayEffect _ -> true | _ -> false)
        subscribeEffects |> List.length |> should equal 2

    [<Fact>]
    let ``Publish sends to every relay that reads`` () =
        let state = createConnectedState [testUri1; testUri2]
        let event = createTestEvent DateTime.UtcNow "Broadcasting!"

        let _, effects = update (Publish event) state

        let publishEffects = effects |> List.filter (function PublishToRelayEffect _ -> true | _ -> false)
        publishEffects |> List.length |> should equal 2


type ``One relay pool for the application and the accounts``() =

    let relayA = Uri "wss://a.example.com"
    let relayB = Uri "wss://b.example.com"
    let relayC = Uri "wss://c.example.com"

    let reasons (relay: Uri) (state: LibraryState) =
        RelayPool.tryGetRelay relay state.RelayPool |> Option.map _.Reasons

    [<Fact>]
    let ``An account's relays are connected when it is added`` () =
        let _, account, state = accountListing [relayA; relayB] (State.empty dummyConnector)

        let _, effects = update (AddAccount account) state

        connectEffects effects |> should equal [relayA; relayB]

    [<Fact>]
    let ``The relay list of an author who is not an account connects nothing`` () =
        let _, _, state = accountListing [relayA] (State.empty dummyConnector)

        RelayPool.hasRelay relayA state.RelayPool |> should equal false

    [<Fact>]
    let ``A relay chosen and listed by an account is connected once`` () =
        let _, account, state = accountListing [relayA] (State.empty dummyConnector)

        let finalState, effects = updateAll [ConnectToRelay relayA; AddAccount account] state

        connectEffects effects |> should equal [relayA]
        reasons relayA finalState |> should equal (Some (Set.ofList [Chosen; AccountRelay (AuthorId.toBytes account)]))

    [<Fact>]
    let ``Removing an account closes the relays only it needs`` () =
        let _, leaving, state1 = accountListing [relayA; relayB] (State.empty dummyConnector)
        let _, staying, state2 = accountListing [relayB] state1
        let state3, _ = updateAll [AddAccount leaving; AddAccount staying] state2
        let state4, _ = connected [relayA; relayB] state3

        let finalState, effects = update (RemoveAccount leaving) state4

        disconnectEffects effects |> should equal [relayA]
        RelayPool.hasRelay relayA finalState.RelayPool |> should equal false
        reasons relayB finalState |> should equal (Some (Set.singleton (AccountRelay (AuthorId.toBytes staying))))

    [<Fact>]
    let ``A new relay list of an account changes its relays`` () =
        let secret, account, state1 = accountListing [relayA; relayB] (State.empty dummyConnector)
        let state2, _ = update (AddAccount account) state1
        let state3, _ = connected [relayA; relayB] state2
        let newList = createRelayListEvent secret [string relayB; string relayC]

        let finalState, effects = update (EventReceived (relayA, "metadata", newList)) state3

        disconnectEffects effects |> should equal [relayA]
        connectEffects effects |> should equal [relayC]
        RelayPool.hasRelay relayB finalState.RelayPool |> should equal true

    [<Fact>]
    let ``Disconnecting a chosen relay closes it`` () =
        let finalState, effects = update (DisconnectFromRelay testUri1) (createConnectedState [testUri1])

        disconnectEffects effects |> should equal [testUri1]
        RelayPool.hasRelay testUri1 finalState.RelayPool |> should equal false

    [<Fact>]
    let ``Disconnecting a relay an account lists keeps it connected`` () =
        let _, account, state1 = accountListing [relayA] (State.empty dummyConnector)
        let state2, _ = updateAll [ConnectToRelay relayA; AddAccount account] state1
        let state3, _ = connected [relayA] state2

        let finalState, effects = update (DisconnectFromRelay relayA) state3

        disconnectEffects effects |> should be Empty
        reasons relayA finalState |> should equal (Some (Set.singleton (AccountRelay (AuthorId.toBytes account))))

    [<Fact>]
    let ``Connecting a relay that failed tries it again`` () =
        let failed, _ = updateAll [ConnectToRelay relayA; RelayFailed (relayA, "refused")] (State.empty dummyConnector)
        RelayPool.tryGetRelay relayA failed.RelayPool |> Option.map _.Status |> should equal (Some (Failed "refused"))

        let _, effects = update (ConnectToRelay relayA) failed

        connectEffects effects |> should equal [relayA]

    [<Fact>]
    let ``A relay no longer needed while it connects is closed once it connects`` () =
        let connecting, effects = updateAll [ConnectToRelay relayA; DisconnectFromRelay relayA] (State.empty dummyConnector)
        disconnectEffects effects |> should be Empty

        let finalState, connectedEffects = connected [relayA] connecting

        disconnectEffects connectedEffects |> should equal [relayA]
        connectedEffects |> List.exists (function StartListeningEffect _ -> true | _ -> false) |> should equal false
        RelayPool.hasRelay relayA finalState.RelayPool |> should equal false

    [<Fact>]
    let ``A relay open to publish gets the subscriptions once it is chosen`` () =
        let event = createTestEvent DateTime.UtcNow "hello"
        let state =
            { createConnectedState [testUri1] with
                Subscriptions = Map.ofList ["feed", appSubscription [Nostra.Client.Request.Filter.all]] }
        let publishing, _ = updateAll [PublishTo ([relayA], event); RelayConnected (relayA, createMockClient ())] state

        let chosen, effects = update (ConnectToRelay relayA) publishing
        let answered, answerEffects = update (RelayMessageReceived (relayA, Nostra.Client.Response.RMACK (event.Id, true, ""))) chosen

        effects |> List.choose (function SubscribeOnRelayEffect (_, subId, _) -> Some subId | _ -> None) |> should equal ["feed"]
        disconnectEffects answerEffects |> should be Empty
        reasons relayA answered |> should equal (Some (Set.singleton Chosen))

    [<Fact>]
    let ``Fetching contact profiles asks for the account's contacts`` () =
        let accountSecret = SecretKey.createNewRandom ()
        let account = SecretKey.getPubKey accountSecret
        let contact = SecretKey.getPubKey (SecretKey.createNewRandom ())
        let stranger = SecretKey.getPubKey (SecretKey.createNewRandom ())
        let otherSecret = SecretKey.createNewRandom ()
        // Another author's contact list arrives last, so it is the newest one Ndk holds
        let state, _ =
            updateAll [
                EventReceived (testUri1, "metadata", createContactsEvent accountSecret [contact])
                EventReceived (testUri1, "metadata", createContactsEvent otherSecret [stranger]) ]
                (createConnectedState [testUri1])

        let _, effects = update (FetchContactProfiles account) state

        let askedFor =
            effects
            |> List.collect (function SubscribeOnRelayEffect (_, _, filters) -> filters |> List.collect _.Authors | _ -> [])
            |> List.map AuthorId.toBytes
        askedFor |> should equal [AuthorId.toBytes contact]


type ``Subscriptions belong to the application or to an account``() =

    let chosen = Uri "wss://chosen.example.com"
    let relayA = Uri "wss://a.example.com"
    let relayB = Uri "wss://b.example.com"
    let anything = [Nostra.Client.Request.Filter.all]

    /// The application chose a relay, and accounts A and B list one relay each. Nothing is connected.
    let accounts () =
        let secretA, accountA, state1 = accountListing [relayA] (State.empty dummyConnector)
        let _, accountB, state2 = accountListing [relayB] state1
        let state3, _ = updateAll [ConnectToRelay chosen; AddAccount accountA; AddAccount accountB] state2
        secretA, accountA, accountB, state3

    /// Like `accounts`, with every relay connected
    let world () =
        let secretA, accountA, accountB, state = accounts ()
        let connectedState, _ = connected [chosen; relayA; relayB] state
        secretA, accountA, accountB, connectedState

    let subscriptionIds effects =
        effects |> List.choose (function SubscribeOnRelayEffect (_, id, _) -> Some id | _ -> None) |> List.sort

    let closedIds effects =
        effects |> List.choose (function UnsubscribeOnRelayEffect (_, id) -> Some id | _ -> None) |> List.sort

    [<Fact>]
    let ``An application subscription goes to the chosen relays only`` () =
        let _, _, _, state = world ()

        let _, effects = update (Subscribe (Application, "search", anything)) state

        subscribedOn "search" state effects |> should equal [string chosen]

    [<Fact>]
    let ``An account's subscription goes to the chosen relays and to the account's relays`` () =
        let _, accountA, _, state = world ()

        let _, effects = update (Subscribe (Account accountA, "feed-a", anything)) state

        subscribedOn "feed-a" state effects |> should equal [string relayA; string chosen]

    [<Fact>]
    let ``A relay of an account gets only that account's subscriptions when it connects`` () =
        let _, accountA, accountB, state = accounts ()
        let subscribed, _ =
            updateAll [
                Subscribe (Application, "search", anything)
                Subscribe (Account accountA, "feed-a", anything)
                Subscribe (Account accountB, "feed-b", anything) ] state

        let _, effects = connected [relayA] subscribed

        subscriptionIds effects |> should equal ["feed-a"]

    [<Fact>]
    let ``Removing an account closes its subscriptions and keeps the others`` () =
        let _, accountA, accountB, state = world ()
        let subscribed, _ =
            updateAll [
                Subscribe (Account accountA, "feed-a", anything)
                Subscribe (Account accountB, "feed-b", anything) ] state

        let finalState, effects = update (RemoveAccount accountA) subscribed

        closedOn "feed-a" subscribed effects |> should equal [string relayA; string chosen]
        closedIds effects |> should equal ["feed-a"; "feed-a"]
        finalState.Subscriptions.Keys |> List.ofSeq |> should equal ["feed-b"]
        disconnectEffects effects |> should equal [relayA]

    [<Fact>]
    let ``A relay an account lists gets the other subscriptions only while it is chosen`` () =
        let _, accountA, accountB, state = world ()
        let subscribed, _ =
            updateAll [
                Subscribe (Application, "search", anything)
                Subscribe (Account accountA, "feed-a", anything)
                Subscribe (Account accountB, "feed-b", anything) ] state

        let chosenToo, chooseEffects = update (ConnectToRelay relayA) subscribed
        let _, unchooseEffects = update (DisconnectFromRelay relayA) chosenToo

        subscriptionIds chooseEffects |> should equal ["feed-b"; "search"]
        closedIds unchooseEffects |> should equal ["feed-b"; "search"]
        disconnectEffects unchooseEffects |> should be Empty

    [<Fact>]
    let ``A subscription replaced by another owner's is closed where the new one does not go`` () =
        let _, accountA, _, state = world ()
        let subscribed, _ = update (Subscribe (Account accountA, "lookup", anything)) state

        let _, effects = update (Subscribe (Application, "lookup", anything)) subscribed

        subscribedOn "lookup" subscribed effects |> should equal [string chosen]
        closedOn "lookup" subscribed effects |> should equal [string relayA]

    [<Fact>]
    let ``EOSE waits only for the relays that got the subscription`` () =
        let _, accountA, _, state = world ()
        let subscribed, _ = update (Subscribe (Account accountA, "feed-a", anything)) state

        let fromChosen, chosenEffects = update (RelayMessageReceived (chosen, Nostra.Client.Response.RMEOSE "feed-a")) subscribed
        let _, accountEffects = update (RelayMessageReceived (relayA, Nostra.Client.Response.RMEOSE "feed-a")) fromChosen

        chosenEffects |> List.exists (function AllEoseReceived _ -> true | _ -> false) |> should equal false
        accountEffects |> List.exists (function AllEoseReceived "feed-a" -> true | _ -> false) |> should equal true

    // A relay a subscription names, as a NIP-19 entity hints at, that nothing else opened
    let hinted = Uri "wss://hinted.example.com"

    let allEose effects = effects |> List.choose (function AllEoseReceived id -> Some id | _ -> None)

    [<Fact>]
    let ``A relay a subscription names is connected for it and gets only that subscription`` () =
        let _, _, _, state = world ()
        let searching, _ = update (Subscribe (Application, "search", anything)) state

        let named, subscribeEffects = update (SubscribeOn (Application, "find", [hinted], anything)) searching
        let _, connectedEffects = connected [hinted] named

        connectEffects subscribeEffects |> should equal [hinted]
        subscribedOn "find" searching subscribeEffects |> should equal [string chosen]
        subscriptionIds connectedEffects |> should equal ["find"]

    [<Fact>]
    let ``Closing a subscription closes the relay only it named`` () =
        let _, _, _, state = world ()
        let named, _ = update (SubscribeOn (Application, "find", [hinted], anything)) state
        let connectedState, _ = connected [hinted] named

        let finalState, effects = update (Unsubscribe "find") connectedState

        closedOn "find" connectedState effects |> should equal [string chosen; string hinted]
        disconnectEffects effects |> should equal [hinted]
        RelayPool.hasRelay hinted finalState.RelayPool |> should equal false

    [<Fact>]
    let ``A relay already open for another reason gets the subscription that names it, and stays open`` () =
        let _, _, _, state = world ()

        let named, effects = update (SubscribeOn (Application, "find", [relayA], anything)) state
        let _, closeEffects = update (Unsubscribe "find") named

        connectEffects effects |> should be Empty
        subscribedOn "find" state effects |> should equal [string relayA; string chosen]
        closedOn "find" named closeEffects |> should equal [string relayA; string chosen]
        disconnectEffects closeEffects |> should be Empty

    [<Fact>]
    let ``All EOSE waits for a named relay that is still connecting`` () =
        let _, _, _, state = world ()
        let named, _ = update (SubscribeOn (Application, "find", [hinted], anything)) state

        let fromChosen, chosenEffects = update (RelayMessageReceived (chosen, Nostra.Client.Response.RMEOSE "find")) named
        let connectedState, _ = connected [hinted] fromChosen
        let _, hintedEffects = update (RelayMessageReceived (hinted, Nostra.Client.Response.RMEOSE "find")) connectedState

        allEose chosenEffects |> should be Empty
        allEose hintedEffects |> should equal ["find"]

    [<Fact>]
    let ``A named relay that fails to connect is not waited for`` () =
        let _, _, _, state = world ()
        let named, _ = update (SubscribeOn (Application, "find", [hinted], anything)) state
        let fromChosen, _ = update (RelayMessageReceived (chosen, Nostra.Client.Response.RMEOSE "find")) named

        let _, effects = update (RelayFailed (hinted, "refused")) fromChosen

        allEose effects |> should equal ["find"]

    [<Fact>]
    let ``A subscription for the relays it names only goes to them alone`` () =
        let _, _, _, state = world ()

        let named, effects = update (SubscribeOn (NamedRelaysOnly, "relay-notes", [relayA], anything)) state
        let _, closeEffects = update (Unsubscribe "relay-notes") named

        subscribedOn "relay-notes" state effects |> should equal [string relayA]
        closedOn "relay-notes" named closeEffects |> should equal [string relayA]
        // It is open for the account too
        disconnectEffects closeEffects |> should be Empty

    [<Fact>]
    let ``A subscription for the relays it names only connects them and ends with their EOSE`` () =
        let _, _, _, state = world ()

        let named, effects = update (SubscribeOn (NamedRelaysOnly, "relay-notes", [hinted], anything)) state
        let connectedState, connectedEffects = connected [hinted] named
        let _, eoseEffects = update (RelayMessageReceived (hinted, Nostra.Client.Response.RMEOSE "relay-notes")) connectedState

        connectEffects effects |> should equal [hinted]
        subscribedOn "relay-notes" state effects |> should be Empty
        subscriptionIds connectedEffects |> should equal ["relay-notes"]
        allEose eoseEffects |> should equal ["relay-notes"]

    [<Fact>]
    let ``Publish goes to the author's relays, not to the other accounts' relays`` () =
        let secretA, _, _, state = world ()
        let event = Event.createNote "hi" |> Event.sign secretA

        let _, effects = update (Publish event) state

        effects
        |> List.choose (function PublishToRelayEffect (client, _) -> relayOf state client | _ -> None)
        |> List.sort
        |> should equal [string relayA; string chosen]

    [<Fact>]
    let ``An event of an author who is not an account is published on the chosen relays only`` () =
        let _, _, _, state = world ()
        let event = createTestEvent DateTime.UtcNow "hi"

        let _, effects = update (Publish event) state

        effects
        |> List.choose (function PublishToRelayEffect (client, _) -> relayOf state client | _ -> None)
        |> should equal [string chosen]


type ``Subscriptions routed by the outbox model``() =

    let chosen = Uri "wss://chosen.example.com"
    let readsX = Uri "wss://reads-x.example.com"
    let writesX = Uri "wss://writes-x.example.com"
    let readsY = Uri "wss://reads-y.example.com"
    let writesY = Uri "wss://writes-y.example.com"
    let seenThere = Uri "wss://seen.example.com"

    let relayListAt (at: DateTime) (secret: SecretKey) (relays: (Uri * string) list) =
        let tags = relays |> List.map (fun (uri, usage) -> Tag.create "r" [ string uri; usage ])
        { Event.createNote "" with Kind = Kind.RelayList; Tags = tags; CreatedAt = at } |> Event.sign secret

    let relayListOf = relayListAt (DateTime.UtcNow.AddMinutes -1.0)

    /// A relay list that replaces one made by `relayListOf`
    let newerRelayList = relayListAt DateTime.UtcNow

    let noteBy (secret: SecretKey) (text: string) = Event.createNote text |> Event.sign secret

    /// Where the outbox model says, besides the owner's relays
    let outbox = { SubscriptionOptions.defaults with Outbox = true }

    /// The application chose a relay, which is connected. X and Y each read on a relay and write
    /// on another, and their relay lists came; so did a note of each.
    let world () =
        let x = SecretKey.createNewRandom ()
        let y = SecretKey.createNewRandom ()
        let noteX = noteBy x "by x"
        let noteY = noteBy y "by y"
        let state, _ =
            updateAll [
                ConnectToRelay chosen
                RelayConnected (chosen, createMockClient ())
                EventReceived (chosen, "metadata", relayListOf x [ readsX, "read"; writesX, "write" ])
                EventReceived (chosen, "metadata", relayListOf y [ readsY, "read"; writesY, "write" ])
                EventReceived (chosen, "feed", noteX)
                EventReceived (chosen, "feed", noteY) ] (State.empty dummyConnector)
        x, y, noteX, noteY, state

    /// The filters effects send to a relay, as `state`'s pool knows its connection
    let sentTo (relay: Uri) (subId: SubscriptionId) (state: LibraryState) effects =
        effects
        |> List.tryPick (function
            | SubscribeOnRelayEffect (client, id, filters) when id = subId && relayOf state client = Some (string relay) -> Some filters
            | _ -> None)

    let authorsIn filters = filters |> List.collect (fun (filter: SubscriptionFilter) -> filter.Authors) |> List.map AuthorId.toHex
    let eventsIn filters = filters |> List.collect (fun (filter: SubscriptionFilter) -> filter.Events) |> List.map EventId.toHex
    let interactions (notes: Event list) =
        [ Nostra.Client.Request.Filter.all
          |> Nostra.Client.Request.Filter.kinds [ Kind.Reaction ]
          |> Nostra.Client.Request.Filter.events (notes |> List.map _.Id) ]

    [<Fact>]
    let ``The events of authors are asked on their write relays, each relay for the authors that write there`` () =
        let x, y, _, _, state = world ()
        let filters = [ Nostra.Client.Request.Filter.all |> Nostra.Client.Request.Filter.authors [ SecretKey.getPubKey x; SecretKey.getPubKey y ] ]

        let routed, effects = update (SubscribeWith (Application, "feed", outbox, filters, Map.empty)) state
        let connectedState, connectedEffects = connected [ writesX; writesY ] routed

        connectEffects effects |> List.map string |> List.sort |> should equal [ string writesX; string writesY ]
        sentTo chosen "feed" state effects |> Option.map authorsIn |> should equal (Some (authorsIn filters))
        sentTo writesX "feed" connectedState connectedEffects |> Option.map authorsIn |> should equal (Some [ AuthorId.toHex (SecretKey.getPubKey x) ])
        sentTo writesY "feed" connectedState connectedEffects |> Option.map authorsIn |> should equal (Some [ AuthorId.toHex (SecretKey.getPubKey y) ])

    [<Fact>]
    let ``What names a note is asked on its author's read relays and where the note was seen`` () =
        let _, _, noteX, noteY, state = world ()
        let seenOn = Map.ofList [ EventId.toHex noteX.Id, [ seenThere ] ]

        let routed, effects = update (SubscribeWith (Application, "counts", outbox, interactions [ noteX; noteY ], seenOn)) state
        let connectedState, connectedEffects = connected [ readsX; readsY; seenThere ] routed

        connectEffects effects |> List.map string |> List.sort |> should equal ([ readsX; readsY; seenThere ] |> List.map string |> List.sort)
        sentTo readsX "counts" connectedState connectedEffects |> Option.map eventsIn |> should equal (Some [ EventId.toHex noteX.Id ])
        sentTo seenThere "counts" connectedState connectedEffects |> Option.map eventsIn |> should equal (Some [ EventId.toHex noteX.Id ])
        sentTo readsY "counts" connectedState connectedEffects |> Option.map eventsIn |> should equal (Some [ EventId.toHex noteY.Id ])
        // The rest of the filter stays as asked
        sentTo readsY "counts" connectedState connectedEffects |> Option.map (List.collect _.Kinds) |> should equal (Some [ Kind.Reaction ])

    [<Fact>]
    let ``A relay the subscription goes to anyway gets all of it`` () =
        let x, _, noteX, _, state = world ()
        // X reads on the relay the application chose
        let withChosen, _ = update (EventReceived (chosen, "metadata", newerRelayList x [ chosen, "read" ])) state

        let _, effects = update (SubscribeWith (Application, "counts", outbox, interactions [ noteX ], Map.empty)) withChosen

        connectEffects effects |> should be Empty
        sentTo chosen "counts" withChosen effects |> Option.map eventsIn |> should equal (Some [ EventId.toHex noteX.Id ])

    [<Fact>]
    let ``The relay lists it lacks are asked for once, and routed by as they arrive`` () =
        let _, _, _, _, state = world ()
        let z = SecretKey.createNewRandom ()
        let noteZ = noteBy z "by z"
        let readsZ = Uri "wss://reads-z.example.com"
        let withNote, _ = update (EventReceived (chosen, "feed", noteZ)) state

        let routed, effects = update (SubscribeWith (Application, "counts", outbox, interactions [ noteZ ], Map.empty)) withNote
        let _, againEffects = update (SubscribeWith (Application, "thread", outbox, interactions [ noteZ ], Map.empty)) routed
        let listed, listedEffects = update (EventReceived (chosen, Subscriptions.relayListsSubscription, relayListOf z [ readsZ, "read" ])) routed
        let connectedState, connectedEffects = connected [ readsZ ] listed

        sentTo chosen Subscriptions.relayListsSubscription withNote effects |> Option.map authorsIn |> should equal (Some [ AuthorId.toHex (SecretKey.getPubKey z) ])
        subscribedOn Subscriptions.relayListsSubscription routed againEffects |> should be Empty
        connectEffects listedEffects |> should equal [ readsZ ]
        sentTo readsZ "counts" connectedState connectedEffects |> Option.map eventsIn |> should equal (Some [ EventId.toHex noteZ.Id ])

    [<Fact>]
    let ``The request for relay lists is closed once every relay answered it`` () =
        let _, _, _, _, state = world ()
        let noteZ = noteBy (SecretKey.createNewRandom ()) "by z"
        let withNote, _ = updateAll [ EventReceived (chosen, "feed", noteZ); SubscribeWith (Application, "counts", outbox, interactions [ noteZ ], Map.empty) ] state

        let answered, effects = update (RelayMessageReceived (chosen, Nostra.Client.Response.RMEOSE Subscriptions.relayListsSubscription)) withNote

        closedOn Subscriptions.relayListsSubscription withNote effects |> should equal [ string chosen ]
        answered.Subscriptions.ContainsKey Subscriptions.relayListsSubscription |> should equal false

    [<Fact>]
    let ``It is not answered while the relay lists it lacks are asked for, and then waits for the relays they name`` () =
        let _, _, _, _, state = world ()
        let z = SecretKey.createNewRandom ()
        let writesZ = Uri "wss://writes-z.example.com"
        let noteZ = noteBy z "by z"
        let byId = [ Nostra.Client.Request.Filter.all |> Nostra.Client.Request.Filter.ids [ noteZ.Id ] |> Nostra.Client.Request.Filter.authors [ SecretKey.getPubKey z ] ]
        let answered effects = effects |> List.exists (function AllEoseReceived "fetch" -> true | _ -> false)
        let eose relay subId = RelayMessageReceived (relay, Nostra.Client.Response.RMEOSE subId)

        let routed, _ = update (SubscribeWith (Application, "fetch", outbox, byId, Map.empty)) state
        let chosenAnswered, chosenEffects = update (eose chosen "fetch") routed
        let listed, _ = update (EventReceived (chosen, Subscriptions.relayListsSubscription, relayListOf z [ writesZ, "write" ])) chosenAnswered
        let connectedState, _ = connected [ writesZ ] listed
        let listsClosed, listsEffects = update (eose chosen Subscriptions.relayListsSubscription) connectedState
        let _, writesZEffects = update (eose writesZ "fetch") listsClosed

        answered chosenEffects |> should equal false
        answered listsEffects |> should equal false
        answered writesZEffects |> should equal true

    [<Fact>]
    let ``It is answered once the relay lists it lacks are, when none came`` () =
        let _, _, _, _, state = world ()
        let z = SecretKey.createNewRandom ()
        let byAuthor = [ Nostra.Client.Request.Filter.all |> Nostra.Client.Request.Filter.authors [ SecretKey.getPubKey z ] ]
        let answered effects = effects |> List.exists (function AllEoseReceived "fetch" -> true | _ -> false)

        let routed, _ = update (SubscribeWith (Application, "fetch", outbox, byAuthor, Map.empty)) state
        let chosenAnswered, chosenEffects = update (RelayMessageReceived (chosen, Nostra.Client.Response.RMEOSE "fetch")) routed
        let _, listsEffects = update (RelayMessageReceived (chosen, Nostra.Client.Response.RMEOSE Subscriptions.relayListsSubscription)) chosenAnswered

        answered chosenEffects |> should equal false
        answered listsEffects |> should equal true

    [<Fact>]
    let ``A routed relay whose part changes gets it again`` () =
        let _, y, noteX, noteY, state = world ()
        let routed, _ = update (SubscribeWith (Application, "counts", outbox, interactions [ noteX; noteY ], Map.empty)) state
        let connectedState, _ = connected [ readsX; readsY ] routed

        // Y reads on X's relay now
        let _, effects = update (EventReceived (chosen, "metadata", newerRelayList y [ readsX, "read" ])) connectedState

        sentTo readsX "counts" connectedState effects |> Option.map (eventsIn >> List.sort) |> should equal (Some ([ EventId.toHex noteX.Id; EventId.toHex noteY.Id ] |> List.sort))
        closedOn "counts" connectedState effects |> should equal [ string readsY ]
        disconnectEffects effects |> should equal [ readsY ]

    [<Fact>]
    let ``Closing it closes the relays it was routed to`` () =
        let _, _, noteX, _, state = world ()
        let routed, _ = update (SubscribeWith (Application, "counts", outbox, interactions [ noteX ], Map.empty)) state
        let connectedState, _ = connected [ readsX ] routed

        let _, effects = update (Unsubscribe "counts") connectedState

        closedOn "counts" connectedState effects |> should equal [ string chosen; string readsX ]
        disconnectEffects effects |> should equal [ readsX ]

    [<Fact>]
    let ``At most a few relays of a user are asked, and at most a few relays in all`` () =
        let users = [ for _ in 1 .. Outbox.maxRoutedRelays + 5 -> SecretKey.createNewRandom () ]
        let many = [ for i in 1 .. 6 -> Uri $"wss://r{i}.example.com" ]
        let withLists =
            users
            |> List.mapi (fun i secret -> i, secret)
            |> List.fold (fun s (i, secret) ->
                let relays = if i = 0 then many else [ Uri $"wss://only-{i}.example.com" ]
                fst (update (EventReceived (chosen, "metadata", relayListOf secret [ for uri in relays -> uri, "write" ])) s))
                (State.empty dummyConnector)
        let first = [ Nostra.Client.Request.Filter.all |> Nostra.Client.Request.Filter.authors [ SecretKey.getPubKey users.Head ] ]
        let all = [ Nostra.Client.Request.Filter.all |> Nostra.Client.Request.Filter.authors (users |> List.map SecretKey.getPubKey) ]

        let firstRoutes = Outbox.readRoutes withLists.Users (fun _ -> None) Map.empty first
        let allRoutes = Outbox.readRoutes withLists.Users (fun _ -> None) Map.empty all

        firstRoutes.Routes.Count |> should equal Outbox.relaysPerUser
        allRoutes.Routes.Count |> should equal Outbox.maxRoutedRelays


type ``Subscriptions whose events are not stored``() =

    let chosen = Uri "wss://chosen.example.com"
    let notStored = { SubscriptionOptions.defaults with Stored = false }

    let persisted effects = effects |> List.exists (function PersistEvent _ -> true | _ -> false)

    /// An account that follows someone, a relay the application chose, and a subscription whose
    /// events are not stored
    let world () =
        let account = SecretKey.createNewRandom ()
        let followed = SecretKey.createNewRandom ()
        let follows = createContactsEvent account [ SecretKey.getPubKey followed ]
        let state, _ =
            updateAll [
                ConnectToRelay chosen
                RelayConnected (chosen, createMockClient ())
                AddAccount (SecretKey.getPubKey account)
                EventReceived (chosen, "metadata", follows)
                SubscribeWith (Application, "counts", notStored, [ Nostra.Client.Request.Filter.all ], Map.empty) ] (State.empty dummyConnector)
        account, followed, state

    [<Fact>]
    let ``What strangers did is held, not stored`` () =
        let _, _, state = world ()
        let reaction = Event.createNote "+" |> fun note -> { note with Kind = Kind.Reaction } |> Event.sign (SecretKey.createNewRandom ())

        let received, effects = update (EventReceived (chosen, "counts", reaction)) state

        persisted effects |> should equal false
        EventIndex.contains reaction.Id received.Events |> should equal true

    [<Fact>]
    let ``What the accounts did, what tags them and what the authors they follow did is stored`` () =
        let account, followed, state = world ()
        let accountKey = AuthorId.toHex (SecretKey.getPubKey account)
        let own = Event.createNote "mine" |> Event.sign account
        let tagging = { Event.createNote "hi" with Tags = [ Tag.create "p" [ accountKey ] ] } |> Event.sign (SecretKey.createNewRandom ())
        let byFollowed = Event.createNote "theirs" |> Event.sign followed

        [ own; tagging; byFollowed ]
        |> List.map (fun event -> update (EventReceived (chosen, "counts", event)) state |> snd |> persisted)
        |> should equal [ true; true; true ]

    [<Fact>]
    let ``Other subscriptions' events are stored as before`` () =
        let _, _, state = world ()
        let note = Event.createNote "anyone" |> Event.sign (SecretKey.createNewRandom ())

        let _, effects = update (EventReceived (chosen, "feed", note)) state

        persisted effects |> should equal true


type ``New relay connection syncs subscriptions``() =

    [<Fact>]
    let ``Existing subscriptions are sent to newly connected relay`` () =
        let filters = [Nostra.Client.Request.Filter.all |> Nostra.Client.Request.Filter.kinds [Kind.Text]]
        let state, _ =
            update (ConnectToRelay testUri1)
                { State.empty dummyConnector with
                    Subscriptions = Map.ofList ["feed", appSubscription filters; "mentions", appSubscription filters] }

        let client = createMockClient ()
        let _, effects = update (RelayConnected (testUri1, client)) state

        // Should have StartListening + 2 subscription effects
        let subscribeEffects = effects |> List.filter (function SubscribeOnRelayEffect _ -> true | _ -> false)
        subscribeEffects |> List.length |> should equal 2


type ``Event timeline management``() =

    [<Fact>]
    let ``Events from multiple authors maintain chronological order`` () =
        let now = DateTime.UtcNow
        let state = createConnectedState [testUri1]

        let alice = SecretKey.createNewRandom ()
        let bob = SecretKey.createNewRandom ()

        let events = [
            { Event.createNote "Bob's first" with CreatedAt = now.AddMinutes(-10.0) } |> Event.sign bob
            { Event.createNote "Alice's post" with CreatedAt = now.AddMinutes(-5.0) } |> Event.sign alice
            { Event.createNote "Bob's reply" with CreatedAt = now.AddMinutes(-2.0) } |> Event.sign bob
            { Event.createNote "Alice's latest" with CreatedAt = now } |> Event.sign alice
        ]

        let finalState =
            events
            |> List.fold (fun s e ->
                let newS, _ = update (EventReceived (testUri1, "feed", e)) s
                newS) state

        EventIndex.count finalState.Events |> should equal 4
        (EventIndex.toList finalState.Events).[0].Content |> should equal "Alice's latest"
        (EventIndex.toList finalState.Events).[1].Content |> should equal "Bob's reply"
        (EventIndex.toList finalState.Events).[2].Content |> should equal "Alice's post"
        (EventIndex.toList finalState.Events).[3].Content |> should equal "Bob's first"


type ``Complete user session workflow``() =

    [<Fact>]
    let ``Full workflow: connect, subscribe, receive metadata, receive events`` () =
        let userSecret = SecretKey.createNewRandom ()
        let userId = SecretKey.getPubKey userSecret

        // Start with empty state and add the account
        let state0 = State.empty dummyConnector
        let state1, _ = update (AddAccount userId) state0

        State.isAccount userId state1 |> should equal true

        // Simulate relay connection
        let client = createMockClient ()
        let state2, connectEffects = updateAll [ConnectToRelay testUri1; RelayConnected (testUri1, client)] state1

        connectEffects |> List.exists (function StartListeningEffect _ -> true | _ -> false) |> should equal true

        // Subscribe to user metadata
        let metadataFilters = [Nostra.Client.Request.Filter.all |> Nostra.Client.Request.Filter.authors [userId]]
        let state3, _ = update (Subscribe (Account userId, "user-metadata", metadataFilters)) state2

        state3.Subscriptions |> Map.containsKey "user-metadata" |> should equal true

        // Receive profile event
        let profileEvent = createProfileEvent userSecret "TestUser" "Testing NDK"
        let state4, profileEffects = update (EventReceived (testUri1, "user-metadata", profileEvent)) state3

        let userMeta = State.getOrCreateUser userId state4
        userMeta.Profile.Value.Name |> should equal "TestUser"

        // Receive contacts event with some followed users
        let friend1 = SecretKey.createNewRandom () |> SecretKey.getPubKey
        let friend2 = SecretKey.createNewRandom () |> SecretKey.getPubKey
        let contactsEvent = createContactsEvent userSecret [friend1; friend2]
        let state5, _ = update (EventReceived (testUri1, "user-metadata", contactsEvent)) state4

        let userMeta2 = State.getOrCreateUser userId state5
        userMeta2.Contacts |> List.length |> should equal 2

        // Receive EOSE - should generate AllEoseReceived effect
        let state6, eoseEffects = update (RelayMessageReceived (testUri1, Nostra.Client.Response.RMEOSE "user-metadata")) state5

        eoseEffects |> List.exists (function AllEoseReceived "user-metadata" -> true | _ -> false) |> should equal true

        // Verify EOSE was recorded
        State.allRelaysReceivedEose "user-metadata" state6 |> should equal true


// ============================================================================
// EVENT STORE - Persisted events survive restarts
// ============================================================================

let tempStorePath () =
    Path.Combine(Path.GetTempPath(), $"nostra-ndk-tests-{Guid.NewGuid():N}", "events.jsonl")

let signedAt (createdAt: DateTime) (secret: SecretKey) (event: Event.UnsignedEvent) =
    { event with CreatedAt = createdAt } |> Event.sign secret

type ``EventStore tests``() =

    [<Fact>]
    let ``Saved events are loaded back intact`` () =
        let path = tempStorePath ()
        let event = createTestEvent DateTime.UtcNow "hello\nworld"

        (EventStore.createFileStore path).Save event
        let loaded = (EventStore.createFileStore path).LoadAll ()

        loaded |> List.length |> should equal 1
        Event.serialize loaded.Head |> should equal (Event.serialize event)
        Event.verify loaded.Head |> should equal true

    [<Fact>]
    let ``Each event is written once`` () =
        let path = tempStorePath ()
        let event = createTestEvent DateTime.UtcNow "once"

        let store = EventStore.createFileStore path
        store.Save event
        store.Save event
        // A new store instance that saves before loading must not duplicate it either
        (EventStore.createFileStore path).Save event

        File.ReadAllLines path |> Array.length |> should equal 1

    [<Fact>]
    let ``Saving appends to the file`` () =
        let path = tempStorePath ()
        let first = createTestEvent (DateTime.UtcNow.AddMinutes -1.0) "first"
        let second = createTestEvent DateTime.UtcNow "second"

        (EventStore.createFileStore path).Save first
        (EventStore.createFileStore path).Save second
        let loaded = (EventStore.createFileStore path).LoadAll ()

        loaded |> List.map _.Content |> should equal [ "first"; "second" ]

    [<Fact>]
    let ``Unreadable lines are skipped`` () =
        let path = tempStorePath ()
        let event = createTestEvent DateTime.UtcNow "survivor"
        (EventStore.createFileStore path).Save event
        File.AppendAllText(path, """{"id":"cut short""" + "\n")

        let loaded = (EventStore.createFileStore path).LoadAll ()

        loaded |> List.map _.Content |> should equal [ "survivor" ]

    [<Fact>]
    let ``Library rebuilds user metadata from stored events`` () =
        let path = tempStorePath ()
        let store = EventStore.createFileStore path
        let secret = SecretKey.createNewRandom ()
        let author = SecretKey.getPubKey secret
        let friend = SecretKey.createNewRandom () |> SecretKey.getPubKey
        let now = DateTime.UtcNow

        // The newer profile comes first in the file, as it can in a file written before the store
        // refused older profiles: the newest one must win regardless of file order
        createProfileEvent secret "New" "" |> Event.toUnsignedEvent |> signedAt now secret |> store.Save
        let old = createProfileEvent secret "Old" "" |> Event.toUnsignedEvent |> signedAt (now.AddHours -1.0) secret
        File.AppendAllText(path, Event.serialize old + "\n")
        createContactsEvent secret [friend] |> store.Save
        createRelayListEvent secret ["wss://relay.example.com"] |> store.Save

        let library =
            Library.create
                dummyConnector
                (Path.GetDirectoryName path |> nonNull)
                (EventStore.createFileStore path)
                Library.noOpAllEoseHandler
                Library.noOpSubscriptionClosedHandler
                Threading.CancellationToken.None
        let user = library.GetUsers () |> Map.find (AuthorId.toBytes author)

        // The old profile is left out
        library.GetEvents () |> List.length |> should equal 3
        user.Profile.Value.Name |> should equal "New"
        user.Contacts |> List.map AuthorId.toBytes |> should equal [AuthorId.toBytes friend]
        user.Relays |> should equal [Uri "wss://relay.example.com", ReadWrite]

    [<Fact>]
    let ``Only the newest replaceable event of each author and kind is loaded`` () =
        let path = tempStorePath ()
        let store = EventStore.createFileStore path
        let secret = SecretKey.createNewRandom ()
        let other = SecretKey.createNewRandom ()
        let now = DateTime.UtcNow
        let profile name (createdAt: DateTime) secret =
            createProfileEvent secret name "" |> Event.toUnsignedEvent |> signedAt createdAt secret

        profile "Old" (now.AddHours -1.0) secret |> store.Save
        profile "New" now secret |> store.Save
        profile "Other" (now.AddHours -2.0) other |> store.Save
        createContactsEvent secret [] |> store.Save
        createTestEvent now "a note" |> store.Save
        let loaded = (EventStore.createFileStore path).LoadAll ()

        loaded |> List.length |> should equal 4
        loaded |> List.filter (fun event -> event.Kind = Kind.Metadata) |> List.map _.Content
        |> List.exists (fun content -> content.Contains "Old") |> should equal false

    [<Fact>]
    let ``Of two replaceable events made in the same second, the one with the lower id stays`` () =
        let path = tempStorePath ()
        let secret = SecretKey.createNewRandom ()
        let now = DateTime.UtcNow
        let first = createProfileEvent secret "First" "" |> Event.toUnsignedEvent |> signedAt now secret
        let second = createProfileEvent secret "Second" "" |> Event.toUnsignedEvent |> signedAt now secret
        Directory.CreateDirectory(Path.GetDirectoryName path |> nonNull) |> ignore
        File.WriteAllLines(path, [ Event.serialize first; Event.serialize second ])

        let loaded = (EventStore.createFileStore path).LoadAll ()

        let lower = [ first; second ] |> List.minBy (fun event -> EventId.toHex event.Id)
        loaded |> List.map _.Id |> should equal [ lower.Id ]

    [<Fact>]
    let ``A replaceable event older than the one stored is not saved`` () =
        let path = tempStorePath ()
        let secret = SecretKey.createNewRandom ()
        let now = DateTime.UtcNow
        let store = EventStore.createFileStore path

        createProfileEvent secret "New" "" |> Event.toUnsignedEvent |> signedAt now secret |> store.Save
        createProfileEvent secret "Old" "" |> Event.toUnsignedEvent |> signedAt (now.AddHours -1.0) secret |> store.Save

        File.ReadAllLines path |> Array.length |> should equal 1

    [<Fact>]
    let ``The file is written again without what was replaced once that is a tenth of it`` () =
        let secret = SecretKey.createNewRandom ()
        let now = DateTime.UtcNow
        let old = createProfileEvent secret "Old" "" |> Event.toUnsignedEvent |> signedAt (now.AddHours -1.0) secret
        let current = createProfileEvent secret "New" "" |> Event.toUnsignedEvent |> signedAt now secret
        let longNote () = createTestEvent now (String('x', 5000))
        let linesAfterLoading (lines: string list) =
            let path = tempStorePath ()
            Directory.CreateDirectory(Path.GetDirectoryName path |> nonNull) |> ignore
            File.WriteAllLines(path, lines)
            (EventStore.createFileStore path).LoadAll () |> ignore
            File.ReadAllLines path |> Array.toList

        // The old profile is about a twentieth of this file: it stays
        let few = [ Event.serialize old; Event.serialize current; Event.serialize (longNote ()); Event.serialize (longNote ()) ]
        linesAfterLoading few |> should equal few
        // Here, half: it goes. Lines that cannot be read stay.
        linesAfterLoading [ Event.serialize old; "{\"id\":\"cut short"; Event.serialize current ]
        |> should equal [ "{\"id\":\"cut short"; Event.serialize current ]

    [<Fact>]
    let ``A follow list keeps its keys as written and reads the public keys among them`` () =
        let secret = SecretKey.createNewRandom ()
        let author = SecretKey.getPubKey secret
        let friends = List.init 3 (fun _ -> SecretKey.createNewRandom () |> SecretKey.getPubKey)
        // Not hex, and hex that is not a point of the curve
        let notAKey, notAPoint = "not a key", String('f', 64)
        let follows =
            { createContactsEvent secret friends with
                Tags = (createContactsEvent secret friends).Tags @ [ Tag.create "p" [ notAKey ]; Tag.create "p" [ notAPoint ] ] }

        let user = State.empty dummyConnector |> State.recordUserMetadata follows |> State.getOrCreateUser author

        user.Follows |> List.map Nostra.Utils.toHex
        |> should equal ((friends |> List.map AuthorId.toHex) @ [ notAPoint ])
        user.Contacts |> List.map AuthorId.toBytes |> should equal (friends |> List.map AuthorId.toBytes)


type ``Relay lists keep their markers``() =

    [<Fact>]
    let ``Read and write markers are kept`` () =
        let secret = SecretKey.createNewRandom ()
        let author = SecretKey.getPubKey secret
        let relayList =
            { Event.createNote "" with
                Kind = Kind.RelayList
                Tags = [ Tag.create "r" ["wss://both.example.com"]
                         Tag.create "r" ["wss://read.example.com"; "read"]
                         Tag.create "r" ["wss://write.example.com"; "write"] ] }
            |> Event.sign secret

        let state, _ = update (EventReceived (testUri1, "metadata", relayList)) (createConnectedState [testUri1])
        let user = State.getOrCreateUser author state

        UserMetadata.readRelays user |> List.map string |> should equal ["wss://both.example.com/"; "wss://read.example.com/"]
        UserMetadata.writeRelays user |> List.map string |> should equal ["wss://both.example.com/"; "wss://write.example.com/"]


type ``Outbox publish targets``() =

    let relayList (relays: (string * RelayUsage) list) : UserMetadata =
        { UserMetadata.empty with Relays = relays |> List.map (fun (url, usage) -> Uri url, usage) }

    [<Fact>]
    let ``An event goes to its author's write relays and to the read relays of the authors it tags`` () =
        let authorSecret = SecretKey.createNewRandom ()
        let author = SecretKey.getPubKey authorSecret
        let tagged = SecretKey.getPubKey (SecretKey.createNewRandom ())
        let untagged = SecretKey.getPubKey (SecretKey.createNewRandom ())
        let users =
            Map.ofList [
                AuthorId.toBytes author, relayList ["wss://a-both.com", ReadWrite; "wss://a-read.com", ReadOnly; "wss://a-write.com", WriteOnly]
                AuthorId.toBytes tagged, relayList ["wss://t-both.com", ReadWrite; "wss://t-read.com", ReadOnly; "wss://t-write.com", WriteOnly]
                AuthorId.toBytes untagged, relayList ["wss://u-both.com", ReadWrite] ]
        let event = Event.create Kind.Text [Tag.authorTag tagged] "hi" |> Event.sign authorSecret

        Outbox.publishTargets users event
        |> List.map string
        |> should equal ["wss://a-both.com/"; "wss://a-write.com/"; "wss://t-both.com/"; "wss://t-read.com/"]

    [<Fact>]
    let ``A follow list goes to its author's write relays only`` () =
        let authorSecret = SecretKey.createNewRandom ()
        let author = SecretKey.getPubKey authorSecret
        let followed = SecretKey.getPubKey (SecretKey.createNewRandom ())
        let users =
            Map.ofList [
                AuthorId.toBytes author, relayList ["wss://a-both.com", ReadWrite; "wss://a-read.com", ReadOnly]
                AuthorId.toBytes followed, relayList ["wss://f-both.com", ReadWrite; "wss://f-read.com", ReadOnly] ]
        let event = Event.createContactsEvent [ followed ] |> Event.sign authorSecret

        Outbox.publishTargets users event
        |> List.map string
        |> should equal ["wss://a-both.com/"]

    [<Fact>]
    let ``Authors without a known relay list add no relays`` () =
        let tagged = SecretKey.getPubKey (SecretKey.createNewRandom ())
        let event = Event.create Kind.Text [Tag.authorTag tagged] "hi" |> Event.sign (SecretKey.createNewRandom ())

        Outbox.publishTargets Map.empty event |> should be Empty


type ``Publishing to chosen relays``() =

    let publishEffects effects =
        effects |> List.filter (function PublishToRelayEffect _ -> true | _ -> false)

    let ackEffects effects =
        effects |> List.choose (function NotifyAckListeners (uri, eventId, accepted, _, _) -> Some (uri, eventId, accepted) | _ -> None)

    /// An event published on testUri2, which the pool does not hold, once testUri2 connected for it
    let publishedOnTemporaryRelay () =
        let event = createTestEvent DateTime.UtcNow "hello"
        let state =
            { createConnectedState [testUri1] with
                Subscriptions = Map.ofList ["feed", appSubscription [Nostra.Client.Request.Filter.all]] }
        let state1, _ = update (PublishTo ([testUri2], event)) state
        let state2, effects = update (RelayConnected (testUri2, createMockClient ())) state1
        event, state2, effects

    [<Fact>]
    let ``A connected relay gets the event at once`` () =
        let event = createTestEvent DateTime.UtcNow "hello"

        let state, effects = update (PublishTo ([testUri1], event)) (createConnectedState [testUri1])

        publishEffects effects |> List.length |> should equal 1
        connectEffects effects |> should be Empty
        EventIndex.toList state.Events |> List.map _.Id |> should equal [event.Id]
        effects |> List.exists (function PersistEvent _ -> true | _ -> false) |> should equal true
        effects |> List.exists (function MarkSeen _ -> true | _ -> false) |> should equal true

    [<Fact>]
    let ``A relay the pool does not hold is connected to publish`` () =
        let event = createTestEvent DateTime.UtcNow "hello"

        let state, effects = update (PublishTo ([testUri2], event)) (createConnectedState [testUri1])

        connectEffects effects |> should equal [testUri2]
        publishEffects effects |> should be Empty
        RelayPool.tryGetRelay testUri2 state.RelayPool |> Option.map (fun relay -> relay.Status, relay.Reasons) |> should equal (Some (Connecting, Set.singleton Publishing))
        state.PendingPublishes |> Map.find (RelayPool.relayKey testUri2) |> List.map _.Id |> should equal [event.Id]

    [<Fact>]
    let ``The same relay written two ways is connected once`` () =
        let event = createTestEvent DateTime.UtcNow "hello"

        let _, effects = update (PublishTo ([Uri "wss://relay2.example.com"; Uri "wss://relay2.example.com/"], event)) (State.empty dummyConnector)

        connectEffects effects |> List.length |> should equal 1

    [<Fact>]
    let ``Relays that are not websockets are skipped`` () =
        let event = createTestEvent DateTime.UtcNow "hello"

        let _, effects = update (PublishTo ([Uri "https://example.com"], event)) (State.empty dummyConnector)

        connectEffects effects |> should be Empty

    [<Fact>]
    let ``A relay open only to publish gets the pending events but no subscriptions`` () =
        let event, state, effects = publishedOnTemporaryRelay ()

        publishEffects effects |> List.length |> should equal 1
        effects |> List.exists (function SubscribeOnRelayEffect _ -> true | _ -> false) |> should equal false
        effects |> List.exists (function DispatchAfter (_, PublishTimedOut (uri, eventId)) -> uri = testUri2 && eventId = event.Id | _ -> false) |> should equal true
        state.PendingPublishes |> should be Empty
        state.AwaitingOk |> Map.find (RelayPool.relayKey testUri2) |> should equal (Set.singleton event.Id)

    [<Fact>]
    let ``The relay's answer closes the temporary connection`` () =
        let event, state, _ = publishedOnTemporaryRelay ()

        let finalState, effects = update (RelayMessageReceived (testUri2, Nostra.Client.Response.RMACK (event.Id, true, ""))) state

        ackEffects effects |> should equal [testUri2, event.Id, true]
        disconnectEffects effects |> should equal [testUri2]
        RelayPool.hasRelay testUri2 finalState.RelayPool |> should equal false
        finalState.AwaitingOk |> should be Empty

    [<Fact>]
    let ``A relay that does not answer in time refuses the event`` () =
        let event, state, _ = publishedOnTemporaryRelay ()

        let finalState, effects = update (PublishTimedOut (testUri2, event.Id)) state

        ackEffects effects |> should equal [testUri2, event.Id, false]
        disconnectEffects effects |> should equal [testUri2]
        finalState.AwaitingOk |> should be Empty

    [<Fact>]
    let ``A late timeout changes nothing`` () =
        let event, state, _ = publishedOnTemporaryRelay ()
        let answered, _ = update (RelayMessageReceived (testUri2, Nostra.Client.Response.RMACK (event.Id, true, ""))) state

        let _, effects = update (PublishTimedOut (testUri2, event.Id)) answered

        effects |> should be Empty

    [<Fact>]
    let ``A relay that cannot be reached refuses the pending events`` () =
        let event = createTestEvent DateTime.UtcNow "hello"
        let state, _ = update (PublishTo ([testUri2], event)) (State.empty dummyConnector)

        let finalState, effects = update (RelayFailed (testUri2, "refused")) state

        ackEffects effects |> should equal [testUri2, event.Id, false]
        finalState.PendingPublishes |> should be Empty
        RelayPool.hasRelay testUri2 finalState.RelayPool |> should equal false

    [<Fact>]
    let ``A relay that is connecting gets the event once it connects`` () =
        let event = createTestEvent DateTime.UtcNow "hello"
        let connecting, _ = update (ConnectToRelay testUri1) (State.empty dummyConnector)

        let state, effects = update (PublishTo ([testUri1], event)) connecting
        connectEffects effects |> should be Empty

        let finalState, connectedEffects = update (RelayConnected (testUri1, createMockClient ())) state
        publishEffects connectedEffects |> List.length |> should equal 1
        disconnectEffects connectedEffects |> should be Empty
        // Chosen relays have to answer in time too
        finalState.AwaitingOk |> Map.find (RelayPool.relayKey testUri1) |> should equal (Set.singleton event.Id)

    [<Fact>]
    let ``A chosen relay stays connected once it answers`` () =
        let event = createTestEvent DateTime.UtcNow "hello"
        let state, _ = update (PublishTo ([testUri1], event)) (createConnectedState [testUri1])

        let finalState, effects = update (RelayMessageReceived (testUri1, Nostra.Client.Response.RMACK (event.Id, true, ""))) state

        disconnectEffects effects |> should be Empty
        finalState.AwaitingOk |> should be Empty
        RelayPool.isConnected testUri1 finalState.RelayPool |> should equal true

    [<Fact>]
    let ``An event published again is not stored twice`` () =
        let event = createTestEvent DateTime.UtcNow "hello"
        let state, _ = update (PublishTo ([testUri1], event)) (createConnectedState [testUri1])

        let finalState, effects = update (PublishTo ([testUri1], event)) state

        EventIndex.count finalState.Events |> should equal 1
        effects |> List.exists (function PersistEvent _ -> true | _ -> false) |> should equal false


type ``The app hears from Ndk in the order relays answer``() =

    /// A relay that answers every subscription with a new event, then EOSE. What it sends
    /// before Ndk listens waits for it, as it would in a socket.
    let answering : ConnectToRelay =
        fun _ _ -> async {
            let gate = obj ()
            let listener : (Result<Nostra.Client.Response.RelayMessage, string> -> unit) option ref = ref None
            let waiting = Collections.Generic.List<Nostra.Client.Response.RelayMessage>()
            let send message =
                lock gate (fun () ->
                    match listener.Value with
                    | Some listen -> listen (Ok message)
                    | None -> waiting.Add message)
            return {
                publish = fun _ -> ()
                subscribe = fun subId _ ->
                    send (Nostra.Client.Response.RMEvent (subId, createTestEvent DateTime.UtcNow subId))
                    send (Nostra.Client.Response.RMEOSE subId)
                unsubscribe = fun _ -> ()
                authenticate = fun _ -> ()
                startListening = fun onMessage _ -> async {
                    lock gate (fun () ->
                        for message in waiting do onMessage (Ok message)
                        waiting.Clear ()
                        listener.Value <- Some onMessage)
                    // Listening lasts as long as the connection, which this relay never closes
                    do! Async.Sleep Threading.Timeout.Infinite }
                disconnect = fun () -> async { () } } }

    [<Fact>]
    let ``An event a relay sends before EOSE reaches the app before the all-EOSE`` () =
        let heard = Collections.Concurrent.ConcurrentQueue<string>()
        let path = tempStorePath ()
        let library =
            Library.create
                answering
                (Path.GetDirectoryName path |> nonNull)
                (EventStore.createFileStore path)
                (fun subId -> heard.Enqueue $"all-eose {subId}")
                Library.noOpSubscriptionClosedHandler
                Threading.CancellationToken.None
        library.AddEventListener (fun _ subId _ -> heard.Enqueue $"event {subId}") |> ignore
        library.Connect testUri1
        let rounds = [ for round in 1 .. 40 -> $"lookup-{round}" ]
        for subId in rounds do
            library.Subscribe Application subId [ Nostra.Client.Request.Filter.all ]

        let deadline = DateTime.UtcNow.AddSeconds 10.0
        while heard.Count < 2 * rounds.Length && DateTime.UtcNow < deadline do
            Threading.Thread.Sleep 20

        let lines = List.ofSeq heard
        let position line = lines |> List.tryFindIndex ((=) line)
        rounds
        |> List.filter (fun subId ->
            match position $"event {subId}", position $"all-eose {subId}" with
            | Some event, Some allEose -> event > allEose
            | _ -> true)
        |> should be Empty


type ``A spam filter judges what relays send``() =

    let hideAll : SpamFilter.SpamFilter = fun _ _ -> SpamFilter.Hide "spam"

    let withFilter (filter: SpamFilter.SpamFilter) (state: LibraryState) =
        update (SetSpamFilter filter) state |> fst

    let passedOn effects =
        effects |> List.exists (function NotifyEventListeners _ -> true | _ -> false)

    let stored effects =
        effects |> List.exists (function PersistEvent _ -> true | _ -> false)

    let forgotten effects =
        effects |> List.choose (function ForgetSeen id -> Some (EventId.toHex id) | _ -> None)

    let noteBy (secret: SecretKey) (content: string) =
        Event.createNote content |> Event.sign secret

    /// A note whose id starts with this many zero bits, with a "nonce" tag (the id is not its hash)
    let noteWithWork (bits: int) =
        let note = createTestEvent DateTime.UtcNow "work"
        let id = Array.zeroCreate<byte> 32
        id[bits / 8] <- 0x80uy >>> (bits % 8)
        { note with Id = EventId id; Tags = [ Tag ("nonce", [ "1"; string bits ]) ] }

    [<Fact>]
    let ``Every event is accepted until a filter is set`` () =
        let event = createTestEvent DateTime.UtcNow "hello"

        let state, effects = update (EventReceived (testUri1, "feed", event)) (createConnectedState [testUri1])

        passedOn effects |> should equal true
        EventIndex.count state.Events |> should equal 1

    [<Fact>]
    let ``A hidden event is kept aside with why, not passed on nor stored`` () =
        let state = createConnectedState [testUri1] |> withFilter hideAll
        let event = createTestEvent DateTime.UtcNow "buy now"

        let newState, effects = update (EventReceived (testUri1, "feed", event)) state

        passedOn effects |> should equal false
        stored effects |> should equal false
        EventIndex.count newState.Events |> should equal 0
        newState.Hidden |> List.map (fun h -> h.Reason, h.SubscriptionId) |> should equal [ "spam", "feed" ]
        forgotten effects |> should equal [ EventId.toHex event.Id ]

    [<Fact>]
    let ``A dropped event leaves nothing behind`` () =
        let state = createConnectedState [testUri1] |> withFilter (fun _ _ -> SpamFilter.Drop "spam")
        let event = createTestEvent DateTime.UtcNow "buy now"

        let newState, effects = update (EventReceived (testUri1, "feed", event)) state

        passedOn effects |> should equal false
        EventIndex.count newState.Events |> should equal 0
        newState.Hidden |> should be Empty
        forgotten effects |> should equal [ EventId.toHex event.Id ]

    [<Fact>]
    let ``An event hidden twice is kept once`` () =
        let state = createConnectedState [testUri1; testUri2] |> withFilter hideAll
        let event = createTestEvent DateTime.UtcNow "buy now"

        let newState, _ =
            updateAll [ EventReceived (testUri1, "feed", event); EventReceived (testUri2, "feed", event) ] state

        newState.Hidden |> List.map _.Relay |> should equal [ testUri2 ]

    [<Fact>]
    let ``The accounts' events are not judged`` () =
        let secret = SecretKey.createNewRandom ()
        let account = SecretKey.getPubKey secret
        let state, _ = createConnectedState [testUri1] |> withFilter hideAll |> update (AddAccount account)

        let _, effects = update (EventReceived (testUri1, "feed", noteBy secret "mine")) state

        passedOn effects |> should equal true

    [<Fact>]
    let ``What a subscription asks for by id or author is not judged`` () =
        let byId = createTestEvent DateTime.UtcNow "asked by id"
        let authorSecret = SecretKey.createNewRandom ()
        let byAuthor = noteBy authorSecret "asked by author"
        let state =
            { createConnectedState [testUri1] with
                Subscriptions =
                    Map.ofList [
                        "lookup", appSubscription [ Nostra.Client.Request.Filter.all |> Nostra.Client.Request.Filter.ids [ byId.Id ] ]
                        "author", appSubscription [ Nostra.Client.Request.Filter.all |> Nostra.Client.Request.Filter.authors [ SecretKey.getPubKey authorSecret ] ] ] }
            |> withFilter hideAll

        let _, lookupEffects = update (EventReceived (testUri1, "lookup", byId)) state
        let _, authorEffects = update (EventReceived (testUri1, "author", byAuthor)) state
        let _, otherEffects = update (EventReceived (testUri1, "lookup", byAuthor)) state

        passedOn lookupEffects |> should equal true
        passedOn authorEffects |> should equal true
        passedOn otherEffects |> should equal false

    [<Fact>]
    let ``A filter that fails hides the event`` () =
        let state = createConnectedState [testUri1] |> withFilter (fun _ _ -> failwith "broken")

        let newState, effects = update (EventReceived (testUri1, "feed", createTestEvent DateTime.UtcNow "x")) state

        passedOn effects |> should equal false
        newState.Hidden |> List.map _.Reason |> should equal [ "the spam filter failed: broken" ]

    [<Fact>]
    let ``Follows are trusted, strangers need proof of work`` () =
        let accountSecret = SecretKey.createNewRandom ()
        let account = SecretKey.getPubKey accountSecret
        let friendSecret = SecretKey.createNewRandom ()
        let filter =
            spamRules """
accept: author.followed
hide "proof of work under 16 bits":
    event.kind == 1 && event.pow < 16
"""
        let state, _ =
            createConnectedState [testUri1]
            |> withFilter filter
            |> updateAll [
                AddAccount account
                EventReceived (testUri1, "metadata", createContactsEvent accountSecret [ SecretKey.getPubKey friendSecret ]) ]
        let passes event = update (EventReceived (testUri1, "mentions", event)) state |> snd |> passedOn

        passes (noteBy friendSecret "from a friend") |> should equal true
        passes (createTestEvent DateTime.UtcNow "from a stranger") |> should equal false
        passes (noteWithWork 15) |> should equal false
        passes (noteWithWork 16) |> should equal true
        passes (createProfileEvent (SecretKey.createNewRandom ()) "Stranger" "not a note") |> should equal true

    [<Fact>]
    let ``Mentions and content rules give their reason`` () =
        let mentions = [ for _ in 1 .. 4 -> SecretKey.createNewRandom () |> SecretKey.getPubKey ]
        let massMention =
            { Event.createNote "hi" with Tags = mentions |> List.map (fun p -> Tag.create "p" [ Nostra.Utils.toHex (AuthorId.toBytes p) ]) }
            |> Event.sign (SecretKey.createNewRandom ())
        let filter =
            spamRules """
hide "mentions over 3 authors": event.mentions.size() > 3
hide "content says airdrop": event.content.matches("(?i)airdrop")
"""
        let state = createConnectedState [testUri1] |> withFilter filter

        let hidden, _ =
            updateAll [
                EventReceived (testUri1, "feed", massMention)
                EventReceived (testUri1, "feed", createTestEvent DateTime.UtcNow "Free AIRDROP") ] state

        hidden.Hidden |> List.map _.Reason |> should equal [ "content says airdrop"; "mentions over 3 authors" ]

    [<Fact>]
    let ``A hidden event is heard again when something asks for it by id`` () =
        let spam = createTestEvent DateTime.UtcNow "buy now"
        // A relay that answers every subscription with the same event, then EOSE
        let relay : ConnectToRelay =
            fun _ _ -> async {
                let listener : (Result<Nostra.Client.Response.RelayMessage, string> -> unit) option ref = ref None
                let waiting = Collections.Generic.List<Nostra.Client.Response.RelayMessage>()
                let gate = obj ()
                let send message =
                    lock gate (fun () ->
                        match listener.Value with
                        | Some listen -> listen (Ok message)
                        | None -> waiting.Add message)
                return {
                    publish = fun _ -> ()
                    subscribe = fun subId _ ->
                        send (Nostra.Client.Response.RMEvent (subId, spam))
                        send (Nostra.Client.Response.RMEOSE subId)
                    unsubscribe = fun _ -> ()
                    authenticate = fun _ -> ()
                    startListening = fun onMessage _ -> async {
                        lock gate (fun () ->
                            for message in waiting do onMessage (Ok message)
                            waiting.Clear ()
                            listener.Value <- Some onMessage)
                        do! Async.Sleep Threading.Timeout.Infinite }
                    disconnect = fun () -> async { () } } }
        let heard = Collections.Concurrent.ConcurrentQueue<string>()
        let library =
            Library.create relay (Path.GetTempPath ()) EventStore.noOp
                Library.noOpAllEoseHandler Library.noOpSubscriptionClosedHandler Threading.CancellationToken.None
        library.AddEventListener (fun _ subId _ -> heard.Enqueue subId) |> ignore
        library.SetSpamFilter hideAll
        library.Connect testUri1
        let waitFor condition =
            let deadline = DateTime.UtcNow.AddSeconds 10.0
            while not (condition ()) && DateTime.UtcNow < deadline do
                Threading.Thread.Sleep 20

        library.Subscribe Application "feed" [ Nostra.Client.Request.Filter.all ]
        waitFor (fun () -> not (List.isEmpty (library.GetHidden ())))
        library.Subscribe Application "lookup" [ Nostra.Client.Request.Filter.all |> Nostra.Client.Request.Filter.ids [ spam.Id ] ]
        waitFor (fun () -> not heard.IsEmpty)

        library.GetHidden () |> List.map _.SubscriptionId |> should equal [ "feed" ]
        List.ofSeq heard |> should equal [ "lookup" ]

    [<Fact>]
    let ``Hashtags are counted once whatever their case`` () =
        let tagged hashtags =
            { Event.createNote "#nostr" with Tags = hashtags |> List.map (fun t -> Tag.create "t" [ t ]) }
            |> Event.sign (SecretKey.createNewRandom ())
        let filter = spamRules """hide "over 2 hashtags": event.hashtags.size() > 2"""
        let context : SpamFilter.FilterContext = { Relay = testUri1; SubscriptionId = "feed"; Accounts = []; FollowsOf = (fun _ -> []); FollowersAmongFollows = (fun _ -> 0); ProfileOf = (fun _ -> None) }

        filter context (tagged [ "nostr"; "Nostr"; "art" ]) |> should equal SpamFilter.Accept
        filter context (tagged [ "nostr"; "art"; "photo" ]) |> should equal (SpamFilter.Hide "over 2 hashtags")

    [<Fact>]
    let ``Notes dated ahead of the margin are hidden`` () =
        let now = DateTime(2026, 12, 24, 12, 0, 0, DateTimeKind.Utc)
        let filter = spamRulesAt (fun () -> now) """hide "dated in the future": event.created_at > now + duration("15m")"""
        let context : SpamFilter.FilterContext = { Relay = testUri1; SubscriptionId = "feed"; Accounts = []; FollowsOf = (fun _ -> []); FollowersAmongFollows = (fun _ -> 0); ProfileOf = (fun _ -> None) }

        filter context (createTestEvent (now.AddMinutes 14.0) "soon") |> should equal SpamFilter.Accept
        filter context (createTestEvent (DateTime(2030, 1, 1)) "pinned") |> should equal (SpamFilter.Hide "dated in the future")


type ``The accounts' web of trust``() =

    let newAuthor () =
        let secret = SecretKey.createNewRandom ()
        secret, SecretKey.getPubKey secret

    let followersOf (author: AuthorId) (state: LibraryState) =
        state.FollowersAmongFollows |> Map.tryFind (AuthorId.toBytes author) |> Option.defaultValue 0

    let follows (secret: SecretKey) (authors: AuthorId list) =
        EventReceived (testUri1, "follows", createContactsEvent secret authors)

    let noteBy (secret: SecretKey) =
        Event.createNote "hello" |> Event.sign secret

    let passedOn (event: Event) effects =
        effects |> List.exists (function NotifyEventListeners (_, _, e, _) -> e.Id = event.Id | _ -> false)

    // The accounts, the authors they follow, and those that `followers` of these follow
    let webOfTrust (followers: int) =
        spamRules $"""
accept: author.followed
hide "outside the web of trust": author.followers < {followers}
"""

    [<Fact>]
    let ``Counts how many followed authors follow each author`` () =
        let accountSecret, account = newAuthor ()
        let aliceSecret, alice = newAuthor ()
        let bobSecret, bob = newAuthor ()
        let strangerSecret, _ = newAuthor ()
        let _, x = newAuthor ()
        let _, y = newAuthor ()

        let state, _ =
            createConnectedState [testUri1]
            |> updateAll [
                AddAccount account
                follows accountSecret [ alice; bob ]
                follows aliceSecret [ x ]
                follows bobSecret [ x; y; y ]
                follows strangerSecret [ y ] ]

        (followersOf x state, followersOf y state) |> should equal (2, 1)

        let afterChange, _ = updateAll [ follows aliceSecret [ y ] ] state
        (followersOf x afterChange, followersOf y afterChange) |> should equal (1, 2)

        let afterUnfollow, _ = updateAll [ follows accountSecret [ alice ] ] afterChange
        (followersOf x afterUnfollow, followersOf y afterUnfollow) |> should equal (0, 1)

        let afterRemoval, _ = update (RemoveAccount account) afterUnfollow
        afterRemoval.FollowersAmongFollows |> should be Empty

    [<Fact>]
    let ``Follow lists stored before the account is added count`` () =
        let accountSecret, account = newAuthor ()
        let aliceSecret, alice = newAuthor ()
        let _, x = newAuthor ()

        let state, _ =
            createConnectedState [testUri1]
            |> updateAll [ follows accountSecret [ alice ]; follows aliceSecret [ x ]; AddAccount account ]

        followersOf x state |> should equal 1

    [<Fact>]
    let ``The web of trust rule accepts follows and their follows, and hides the rest`` () =
        let accountSecret, account = newAuthor ()
        let aliceSecret, alice = newAuthor ()
        let bobSecret, bob = newAuthor ()
        let friendOfOneSecret, friendOfOne = newAuthor ()
        let friendOfTwoSecret, friendOfTwo = newAuthor ()
        let strangerSecret, _ = newAuthor ()
        let state, _ =
            createConnectedState [testUri1]
            |> updateAll [
                AddAccount account
                follows accountSecret [ alice; bob ]
                follows aliceSecret [ friendOfOne; friendOfTwo ]
                follows bobSecret [ friendOfTwo ] ]
        let verdict followers (secret: SecretKey) =
            let filtered, effects = update (EventReceived (testUri1, "thread", noteBy secret)) (update (SetSpamFilter (webOfTrust followers)) state |> fst)
            if effects |> List.exists (function NotifyEventListeners _ -> true | _ -> false) then "accepted"
            else filtered.Hidden |> List.head |> _.Reason

        verdict 1 aliceSecret |> should equal "accepted"
        verdict 1 friendOfOneSecret |> should equal "accepted"
        verdict 1 strangerSecret |> should equal "outside the web of trust"
        verdict 2 friendOfOneSecret |> should equal "outside the web of trust"
        verdict 2 friendOfTwoSecret |> should equal "accepted"

    [<Fact>]
    let ``A note hidden before the follow lists came shows up when they do`` () =
        let accountSecret, account = newAuthor ()
        let aliceSecret, alice = newAuthor ()
        let friendSecret, friend = newAuthor ()
        let note = noteBy friendSecret
        let state, _ =
            createConnectedState [testUri1]
            |> updateAll [
                AddAccount account
                SetSpamFilter (webOfTrust 1)
                follows accountSecret [ alice ]
                EventReceived (testUri1, "thread", note) ]
        state.Hidden |> List.length |> should equal 1

        let released, effects = update (follows aliceSecret [ friend ]) state

        released.Hidden |> should be Empty
        passedOn note effects |> should equal true
        effects |> List.exists (function MarkSeen (uri, id) -> uri = testUri1 && id = note.Id | _ -> false) |> should equal true
        EventIndex.contains note.Id released.Events |> should equal true

    [<Fact>]
    let ``A new filter judges the hidden notes again`` () =
        let note = createTestEvent DateTime.UtcNow "hello"
        let state, _ =
            createConnectedState [testUri1]
            |> updateAll [ SetSpamFilter (fun _ _ -> SpamFilter.Hide "spam"); EventReceived (testUri1, "thread", note) ]

        let released, effects = update (SetSpamFilter SpamFilter.acceptAll) state

        released.Hidden |> should be Empty
        passedOn note effects |> should equal true

    [<Fact>]
    let ``A note hidden before its author's profile came is judged again when it does`` () =
        let authorSecret, _ = newAuthor ()
        let note = noteBy authorSecret
        let otherNote = noteBy (SecretKey.createNewRandom ())
        let profile = { Event.createNote """{"name":"alice"}""" with Kind = Kind.Metadata } |> Event.sign authorSecret
        let state, _ =
            createConnectedState [testUri1]
            |> updateAll [
                SetSpamFilter (spamRules """hide "no name": author.name == "" """)
                EventReceived (testUri1, "thread", note)
                EventReceived (testUri1, "thread", otherNote) ]
        state.Hidden |> List.length |> should equal 2

        let released, effects = update (EventReceived (testUri1, "profiles", profile)) state

        passedOn profile effects |> should equal true
        passedOn note effects |> should equal true
        passedOn otherNote effects |> should equal false
        released.Hidden |> List.map _.Event.Id |> should equal [ otherNote.Id ]

    [<Fact>]
    let ``Events Ndk holds can be judged again by the filter as it is now`` () =
        let accountSecret, account = newAuthor ()
        let aliceSecret, alice = newAuthor ()
        let friendSecret, friend = newAuthor ()
        let strangerNote = noteBy (SecretKey.createNewRandom ())
        let friendNote = noteBy friendSecret
        let ownNote = noteBy accountSecret
        let state, _ =
            createConnectedState [testUri1]
            |> updateAll [
                AddAccount account
                SetSpamFilter (webOfTrust 1)
                follows accountSecret [ alice ]
                follows aliceSecret [ friend ] ]

        [ strangerNote; friendNote; ownNote ]
        |> List.map (fun event -> judgeHeld event state)
        |> should equal [ SpamFilter.Hide "outside the web of trust"; SpamFilter.Accept; SpamFilter.Accept ]

type ``Profile pictures are replaced, never removed``() =

    let cache () = ImageCache.create (Path.Combine(Path.GetTempPath(), $"nostra-ndk-images-{Guid.NewGuid():N}"))
    let author = AuthorId.toBytes (SecretKey.getPubKey (SecretKey.createNewRandom ()))

    [<Fact>]
    let ``A saved picture is the one at its URL only`` () =
        let images = cache ()

        ImageCache.save author "https://a.example/old.jpg" [| 1uy |] images |> should equal true

        ImageCache.isCurrent author "https://a.example/old.jpg" images |> should equal true
        ImageCache.tryLoadCurrent author "https://a.example/old.jpg" images |> should equal (Some [| 1uy |])
        ImageCache.isCurrent author "https://a.example/new.jpg" images |> should equal false
        ImageCache.tryLoadCurrent author "https://a.example/new.jpg" images |> should equal None

    [<Fact>]
    let ``A new picture replaces the old one`` () =
        let images = cache ()
        ImageCache.save author "https://a.example/old.jpg" [| 1uy |] images |> ignore

        ImageCache.save author "https://a.example/new.jpg" [| 2uy; 3uy |] images |> should equal true

        ImageCache.tryLoadCurrent author "https://a.example/new.jpg" images |> should equal (Some [| 2uy; 3uy |])
        ImageCache.isCurrent author "https://a.example/old.jpg" images |> should equal false
        Directory.GetFiles images.CacheDir |> Array.map Path.GetExtension |> Array.sort |> should equal [| ".jpg"; ".url" |]

    [<Fact>]
    let ``A picture changed since it was saved is to be downloaded, and the same picture is not`` () =
        let images = cache ()
        ImageCache.save author "https://a.example/old.jpg" [| 1uy |] images |> ignore

        ImageCache.getStatus author "https://a.example/old.jpg" images |> should equal ImageCache.Fetched
        ImageCache.getStatus author "https://a.example/new.jpg" images |> should equal ImageCache.NotFetched

    [<Fact>]
    let ``A picture saved before URLs were recorded is kept but is not current`` () =
        let images = cache ()
        File.WriteAllBytes(Path.Combine(images.CacheDir, $"{Nostra.Utils.toHex author}.jpg"), [| 9uy |])

        ImageCache.tryLoad author images |> should equal (Some [| 9uy |])
        ImageCache.tryLoadCurrent author "https://a.example/any.jpg" images |> should equal None
        ImageCache.getStatus author "https://a.example/any.jpg" images |> should equal ImageCache.NotFetched

    [<Fact>]
    let ``Only what a crash left half written is removed when the cache opens`` () =
        let images = cache ()
        ImageCache.save author "https://a.example/old.jpg" [| 1uy |] images |> ignore
        let leftover = Path.Combine(images.CacheDir, "left.jpg.0123.tmp")
        File.WriteAllBytes(leftover, [| 0uy |])
        File.SetLastWriteTimeUtc(leftover, DateTime.UtcNow.AddDays -1.0)
        File.SetLastWriteTimeUtc(Path.Combine(images.CacheDir, $"{Nostra.Utils.toHex author}.jpg"), DateTime.UtcNow.AddYears -3)

        let reopened = ImageCache.create images.CacheDir

        File.Exists leftover |> should equal false
        ImageCache.tryLoadCurrent author "https://a.example/old.jpg" reopened |> should equal (Some [| 1uy |])


type ``Relays are connected again when they fail or lose their connection``() =

    let feed = [Nostra.Client.Request.Filter.all]

    /// The application chose these relays, each one is connected, and it subscribed to "feed"
    let chosen (relays: Uri list) =
        let state, _ = updateAll [ for relay in relays -> ConnectToRelay relay ] (State.empty dummyConnector)
        let connectedState, _ = connected relays state
        update (Subscribe (Application, "feed", feed)) connectedState |> fst

    let clientOf (relay: Uri) (state: LibraryState) =
        (RelayPool.tryGetRelay relay state.RelayPool).Value.Client.Value

    let statusOf (relay: Uri) (state: LibraryState) =
        RelayPool.tryGetRelay relay state.RelayPool |> Option.map _.Status

    let retries effects =
        effects |> List.choose (function DispatchAfter (delay, RetryRelay (uri, failures)) -> Some (uri, failures, delay) | _ -> None)

    let allEose effects = effects |> List.choose (function AllEoseReceived id -> Some id | _ -> None)

    let ackEffects effects =
        effects |> List.choose (function NotifyAckListeners (uri, eventId, accepted, _, _) -> Some (uri, eventId, accepted) | _ -> None)

    /// The relay's connection broke
    let drop (relay: Uri) (state: LibraryState) =
        update (RelayDisconnected (relay, clientOf relay state, "reset")) state

    /// The relay lost its connection, was tried again and connected
    let reconnected (relay: Uri) (state: LibraryState) =
        let dropped, _ = drop relay state
        let retried, _ = update (RetryRelay (relay, 1)) dropped
        connected [relay] retried

    [<Fact>]
    let ``A relay that loses its connection is marked failed and tried again a second later`` () =
        let dropped, effects = drop testUri1 (chosen [testUri1])

        statusOf testUri1 dropped |> should equal (Some (Failed "connection lost: reset"))
        retries effects |> should equal [testUri1, 1, TimeSpan.FromSeconds 1.0]

    [<Fact>]
    let ``A relay tried again connects and gets its subscriptions again`` () =
        let dropped, _ = drop testUri1 (chosen [testUri1])

        let retried, retryEffects = update (RetryRelay (testUri1, 1)) dropped
        let finalState, effects = connected [testUri1] retried

        connectEffects retryEffects |> should equal [testUri1]
        subscribedOn "feed" finalState effects |> should equal [string testUri1]
        effects |> List.exists (function StartListeningEffect _ -> true | _ -> false) |> should equal true

    [<Fact>]
    let ``The end of a connection that another replaced changes nothing`` () =
        let state = chosen [testUri1]
        let old = clientOf testUri1 state
        let replaced, _ = reconnected testUri1 state

        let finalState, effects = update (RelayDisconnected (testUri1, old, "reset")) replaced

        effects |> should be Empty
        statusOf testUri1 finalState |> should equal (Some Connected)

    [<Fact>]
    let ``The end of a connection Ndk closed changes nothing`` () =
        let state = chosen [testUri1]
        let client = clientOf testUri1 state
        let closed, _ = update (DisconnectFromRelay testUri1) state

        let finalState, effects = update (RelayDisconnected (testUri1, client, "aborted")) closed

        effects |> should be Empty
        RelayPool.hasRelay testUri1 finalState.RelayPool |> should equal false

    [<Fact>]
    let ``Each failure in a row doubles the wait, up to a minute`` () =
        [1; 2; 3; 4; 7; 20] |> List.map (retryDelay >> _.TotalSeconds) |> should equal [1.0; 2.0; 4.0; 8.0; 60.0; 60.0]

    [<Fact>]
    let ``A relay that fails to connect again waits longer`` () =
        let dropped, _ = drop testUri1 (chosen [testUri1])
        let retried, _ = update (RetryRelay (testUri1, 1)) dropped

        let _, effects = update (RelayFailed (testUri1, "refused")) retried

        retries effects |> should equal [testUri1, 2, TimeSpan.FromSeconds 2.0]

    [<Fact>]
    let ``A relay that drops a new connection at once waits longer`` () =
        let flapping, _ = reconnected testUri1 (chosen [testUri1])

        let _, effects = drop testUri1 flapping

        retries effects |> should equal [testUri1, 2, TimeSpan.FromSeconds 2.0]

    [<Fact>]
    let ``A relay forgets its failures once a connection lasts`` () =
        let steady, effects = reconnected testUri1 (chosen [testUri1])
        let client = clientOf testUri1 steady
        effects
        |> List.exists (function
            | DispatchAfter (delay, RelayStayedConnected (uri, c)) -> delay = steadyAfter && uri = testUri1 && obj.ReferenceEquals (c, client)
            | _ -> false)
        |> should equal true

        let lasted, _ = update (RelayStayedConnected (testUri1, client)) steady
        let _, dropEffects = drop testUri1 lasted

        lasted.RelayFailures |> should be Empty
        retries dropEffects |> should equal [testUri1, 1, TimeSpan.FromSeconds 1.0]

    [<Fact>]
    let ``A retry for an older failure is ignored`` () =
        let dropped, _ = drop testUri1 (chosen [testUri1])
        let retried, _ = update (RetryRelay (testUri1, 1)) dropped
        let failedAgain, _ = update (RelayFailed (testUri1, "refused")) retried

        let _, effects = update (RetryRelay (testUri1, 1)) failedAgain

        connectEffects effects |> should be Empty

    [<Fact>]
    let ``A relay of an account is tried again`` () =
        let _, account, listed = accountListing [testUri2] (State.empty dummyConnector)
        let added, _ = update (AddAccount account) listed

        let _, effects = update (RelayFailed (testUri2, "refused")) added

        retries effects |> should equal [testUri2, 1, TimeSpan.FromSeconds 1.0]

    [<Fact>]
    let ``A relay open only for a subscription that names it is not tried again`` () =
        let hinted = Uri "wss://hinted.example.com"
        let named, _ = update (SubscribeOn (Application, "find", [hinted], feed)) (chosen [testUri1])

        let _, effects = update (RelayFailed (hinted, "refused")) named

        retries effects |> should be Empty

    [<Fact>]
    let ``A change of network tries the failed relays at once`` () =
        let dropped, _ = drop testUri1 (chosen [testUri1])

        let _, effects = update RetryFailedRelays dropped

        connectEffects effects |> should equal [testUri1]

    [<Fact>]
    let ``The failures of a relay nothing needs are forgotten`` () =
        let dropped, _ = drop testUri1 (chosen [testUri1])

        let finalState, _ = update (DisconnectFromRelay testUri1) dropped

        finalState.RelayFailures |> should be Empty
        RelayPool.hasRelay testUri1 finalState.RelayPool |> should equal false

    [<Fact>]
    let ``The events a relay had not answered are refused when it loses its connection`` () =
        let event = createTestEvent DateTime.UtcNow "hello"
        let published, _ = update (PublishTo ([testUri1], event)) (chosen [testUri1])

        let dropped, effects = drop testUri1 published
        let _, timeoutEffects = update (PublishTimedOut (testUri1, event.Id)) dropped

        ackEffects effects |> should equal [testUri1, event.Id, false]
        dropped.AwaitingOk |> should be Empty
        timeoutEffects |> should be Empty

    [<Fact>]
    let ``A subscription stops waiting for a relay that lost its connection`` () =
        let answered, _ = update (RelayMessageReceived (testUri1, Nostra.Client.Response.RMEOSE "feed")) (chosen [testUri1; testUri2])

        let _, effects = drop testUri2 answered

        allEose effects |> should equal ["feed"]

    [<Fact>]
    let ``A named relay tried again is not waited for again`` () =
        let named, _ = update (SubscribeOn (Application, "find", [testUri2], feed)) (chosen [testUri1; testUri2])
        let answered, _ = update (RelayMessageReceived (testUri1, Nostra.Client.Response.RMEOSE "find")) named
        let dropped, dropEffects = drop testUri2 answered
        let retried, _ = update (RetryRelay (testUri2, 1)) dropped

        let _, effects = update (RelayFailed (testUri2, "refused")) retried

        allEose dropEffects |> should equal ["find"]
        allEose effects |> should be Empty

    [<Fact>]
    let ``Ndk connects again to a relay that closed the connection`` () =
        let connections = ref 0
        // A relay that closes the first connection at once, and keeps the next
        let closingOnce : ConnectToRelay =
            fun _ _ -> async {
                let connection = Threading.Interlocked.Increment &connections.contents
                return
                    { createMockClient () with
                        startListening = fun _ _ -> async {
                            if connection > 1 then do! Async.Sleep Threading.Timeout.Infinite } } }
        let library =
            Library.create closingOnce (Path.GetTempPath ()) EventStore.noOp
                Library.noOpAllEoseHandler Library.noOpSubscriptionClosedHandler Threading.CancellationToken.None
        let status () = RelayPool.tryGetRelay testUri1 (library.GetRelayPool ()) |> Option.map _.Status

        library.Connect testUri1
        let deadline = DateTime.UtcNow.AddSeconds 10.0
        while (connections.Value < 2 || status () <> Some Connected) && DateTime.UtcNow < deadline do
            Threading.Thread.Sleep 20

        connections.Value |> should equal 2
        status () |> should equal (Some Connected)

    [<Fact>]
    let ``A connection that broke says why, and one that stopped answering says so`` () =
        let broken = AggregateException (Net.WebSockets.WebSocketException "The remote party closed the WebSocket connection")
        let silent = AggregateException (Threading.Tasks.TaskCanceledException ())

        EffectExecutor.listeningError broken |> should equal "The remote party closed the WebSocket connection"
        EffectExecutor.listeningError silent |> should equal "the relay stopped answering"


type ``The subscriptions a relay gets``() =

    let feed = [Nostra.Client.Request.Filter.all]

    /// The application chose these relays, each one is connected, and it subscribed to "feed"
    let chosen (relays: Uri list) =
        let state, _ = updateAll [ for relay in relays -> ConnectToRelay relay ] (State.empty dummyConnector)
        let connectedState, _ = connected relays state
        update (Subscribe (Application, "feed", feed)) connectedState |> fst

    let received (relay: Uri) message (state: LibraryState) =
        update (RelayMessageReceived (relay, message)) state |> fst

    let progress (relay: Uri) (state: LibraryState) =
        subscriptionsOn relay state |> List.map (fun subscription -> subscription.Id, subscription.Progress)

    let clientOf (relay: Uri) (state: LibraryState) =
        (RelayPool.tryGetRelay relay state.RelayPool).Value.Client.Value

    [<Fact>]
    let ``A connected relay lists the subscriptions it gets, sending until its EOSE`` () =
        let state = chosen [testUri1; testUri2]

        let answered = received testUri1 (Nostra.Client.Response.RMEOSE "feed") state

        progress testUri1 answered |> should equal ["feed", Live]
        progress testUri2 answered |> should equal ["feed", Sending]
        (subscriptionsOn testUri1 answered |> List.exactlyOne).Subscription.Filters |> should equal feed

    [<Fact>]
    let ``A relay that ends a subscription says why, until the subscription is sent again`` () =
        let state = chosen [testUri1; testUri2]

        let closed = received testUri1 (Nostra.Client.Response.RMClosed ("feed", "auth-required: log in first")) state
        let resent, _ = update (Subscribe (Application, "feed", feed)) closed

        progress testUri1 closed |> should equal ["feed", Closed "auth-required: log in first"]
        progress testUri2 closed |> should equal ["feed", Sending]
        progress testUri1 resent |> should equal ["feed", Sending]

    [<Fact>]
    let ``What a relay said of a subscription is forgotten once it loses its connection, or the subscription closes`` () =
        let closed = received testUri1 (Nostra.Client.Response.RMClosed ("feed", "rate-limited")) (chosen [testUri1])

        let dropped, _ = update (RelayDisconnected (testUri1, clientOf testUri1 closed, "reset")) closed
        let unsubscribed, _ = update (Unsubscribe "feed") closed

        subscriptionsOn testUri1 dropped |> should be Empty
        dropped.ClosedByRelay |> should be Empty
        unsubscribed.ClosedByRelay |> should be Empty

    [<Fact>]
    let ``A relay a subscription names lists it as named`` () =
        let named, _ = update (SubscribeOn (NamedRelaysOnly, "relay-notes", [testUri2], feed)) (chosen [testUri1])

        let connectedState, _ = connected [testUri2] named

        subscriptionsOn testUri2 connectedState |> List.map (fun s -> s.Id, s.Named) |> should equal ["relay-notes", true]
        subscriptionsOn testUri1 connectedState |> List.map (fun s -> s.Id, s.Named) |> should equal ["feed", false]


type ``An author's profile, follow list and relay list are the newest received``() =

    let secret = SecretKey.createNewRandom ()
    let author = SecretKey.getPubKey secret
    let someone () = SecretKey.getPubKey (SecretKey.createNewRandom ())

    let signedAt (createdAt: DateTime) kind tags content =
        Event.sign secret { Event.create kind tags content with CreatedAt = createdAt }

    let minutesAgo (minutes: float) = DateTime.UtcNow.AddMinutes -minutes

    let followList (createdAt: DateTime) (follows: AuthorId list) =
        signedAt createdAt Kind.Contacts [ for follow in follows -> Tag ("p", [ AuthorId.toHex follow ]) ] ""

    let receiveAll (events: Event list) =
        updateAll [ for event in events -> EventReceived (testUri1, "metadata", event) ] (State.empty dummyConnector) |> fst

    let userOf (state: LibraryState) = state.Users.[AuthorId.toBytes author]

    let followsOf (state: LibraryState) = (userOf state).Contacts |> List.map AuthorId.toHex

    [<Fact>]
    let ``An older follow list a relay sends after a newer one changes nothing`` () =
        let alice, bob = someone (), someone ()
        let newer = followList (minutesAgo 1.0) [ alice; bob ]
        let older = followList (minutesAgo 60.0) [ alice ]

        let state = receiveAll [ newer; older ]

        followsOf state |> should equal [ AuthorId.toHex alice; AuthorId.toHex bob ]
        holdsUserMetadata newer state |> should equal true
        holdsUserMetadata older state |> should equal false

    [<Fact>]
    let ``A newer follow list replaces an older one`` () =
        let alice, bob = someone (), someone ()

        let state = receiveAll [ followList (minutesAgo 60.0) [ alice ]; followList (minutesAgo 1.0) [ alice; bob ] ]

        followsOf state |> should equal [ AuthorId.toHex alice; AuthorId.toHex bob ]

    [<Fact>]
    let ``An older profile or relay list changes nothing either`` () =
        let state =
            receiveAll [
                signedAt (minutesAgo 1.0) Kind.Metadata [] """{"name":"new"}"""
                signedAt (minutesAgo 60.0) Kind.Metadata [] """{"name":"old"}"""
                signedAt (minutesAgo 1.0) Kind.RelayList [ Tag ("r", [ "wss://new.example" ]) ] ""
                signedAt (minutesAgo 60.0) Kind.RelayList [ Tag ("r", [ "wss://old.example" ]) ] "" ]

        (userOf state).Profile.Value.Name |> should equal "new"
        (userOf state).Relays |> List.map fst |> should equal [ Uri "wss://new.example" ]

    [<Fact>]
    let ``Of two follow lists made in the same second, the one with the lower id is kept`` () =
        let createdAt = DateTime.UtcNow
        let one = followList createdAt [ someone () ]
        let other = followList createdAt [ someone () ]
        let lower, higher = if EventId.toHex one.Id < EventId.toHex other.Id then one, other else other, one

        holdsUserMetadata lower (receiveAll [ lower; higher ]) |> should equal true
        holdsUserMetadata lower (receiveAll [ higher; lower ]) |> should equal true


open Nostra.Client.Response

type ``Logging in on relays that want a login (NIP-42)``() =

    let filters = [ Nostra.Client.Request.Filter.all |> Nostra.Client.Request.Filter.kinds [ Kind.GiftWrap ] ]

    /// An account Ndk has and can sign for, testUri1 chosen and connected, and the account's
    /// "messages" subscription on it
    let loggedOut () =
        let secret = SecretKey.createNewRandom ()
        let account = SecretKey.getPubKey secret
        let state, _ =
            updateAll [ ConnectToRelay testUri1; AddAccount account; SetSigner (account, Some (Event.sign secret)) ] (State.empty dummyConnector)
        let connectedState, _ = connected [ testUri1 ] state
        let subscribed, _ = update (Subscribe (Account account, "messages", filters)) connectedState
        secret, account, subscribed

    let received message (state: LibraryState) = update (RelayMessageReceived (testUri1, message)) state

    let clientOf (state: LibraryState) = (RelayPool.tryGetRelay testUri1 state.RelayPool).Value.Client.Value

    /// What signing the logins these effects ask for gives, as the executor would
    let signed effects =
        effects
        |> List.choose (function
            | SignAuthenticationEffect (uri, client, challenge, _, signer) ->
                Some (AuthenticationSigned (uri, client, challenge, Event.createAuthentication uri challenge |> signer))
            | _ -> None)

    let loginsSent effects =
        effects |> List.choose (function AuthenticateOnRelayEffect (_, event) -> Some event | _ -> None)

    let signingAs effects =
        effects |> List.choose (function SignAuthenticationEffect (_, _, _, account, _) -> Some (AuthorId.toHex account) | _ -> None)

    let closedSubscriptions effects =
        effects |> List.choose (function SubscriptionClosed (_, subId, message) -> Some (subId, message) | _ -> None)

    let allEose effects =
        effects |> List.choose (function AllEoseReceived subId -> Some subId | _ -> None)

    let acks effects =
        effects |> List.choose (function NotifyAckListeners (_, id, accepted, message, _) -> Some (EventId.toHex id, accepted, message) | _ -> None)

    let published effects =
        effects |> List.choose (function PublishToRelayEffect (_, event) -> Some (EventId.toHex event.Id) | _ -> None)

    let progress (state: LibraryState) =
        subscriptionsOn testUri1 state |> List.map (fun subscription -> subscription.Id, subscription.Progress)

    let statuses (state: LibraryState) = authenticationsOn testUri1 state |> List.map snd

    /// The relay sends its challenge and ends "messages" for want of a login, which is signed
    /// and sent: the state, and the login sent
    let refusedThenSigned (state: LibraryState) =
        let challenged, _ = received (RMAuth "challenge") state
        let closed, closedEffects = received (RMClosed ("messages", "auth-required: messages are private")) challenged
        let sent, sentEffects = updateAll (signed closedEffects) closed
        sent, loginsSent sentEffects |> List.exactlyOne

    [<Fact>]
    let ``A subscription a relay ends for want of a login is sent again once the account logged in`` () =
        let _, account, state = loggedOut ()
        let challenged, challengeEffects = received (RMAuth "challenge") state
        let closed, closedEffects = received (RMClosed ("messages", "auth-required: messages are private")) challenged
        let sent, sentEffects = updateAll (signed closedEffects) closed
        let login = loginsSent sentEffects |> List.exactlyOne
        let answered, answerEffects = received (RMACK (login.Id, true, "")) sent

        // Ndk logs in only when a relay wants it to
        challengeEffects |> should be Empty
        statuses challenged |> should be Empty
        // Not closed meanwhile: the relay has not answered
        closedSubscriptions closedEffects |> should be Empty
        allEose closedEffects |> should be Empty
        progress closed |> should equal [ "messages", AwaitingAuthentication ]
        signingAs closedEffects |> should equal [ AuthorId.toHex account ]
        statuses sent |> should equal [ Authenticating (Some login.Id) ]
        login.Kind |> should equal Kind.ClientAuthentication
        AuthorId.toHex login.PubKey |> should equal (AuthorId.toHex account)
        login.Tags |> should equal [ Tag ("relay", [ testUri1.AbsoluteUri ]); Tag ("challenge", [ "challenge" ]) ]
        Event.verify login |> should equal true
        // The answer to the login is not an event the app published
        acks answerEffects |> should be Empty
        subscribedOn "messages" answered answerEffects |> should equal [ string testUri1 ]
        statuses answered |> should equal [ Authenticated ]
        progress answered |> should equal [ "messages", Sending ]

    [<Fact>]
    let ``A subscription is closed for good when the relay refuses the login, with what the relay said of it`` () =
        let _, account, state = loggedOut ()
        let sent, login = refusedThenSigned state
        let refused, effects = received (RMACK (login.Id, false, "restricted: not a member")) sent
        // Made again, it is not logged in for again on this connection
        let again, _ = update (Subscribe (Account account, "messages", filters)) refused
        let _, againEffects = received (RMClosed ("messages", "auth-required: messages are private")) again

        closedSubscriptions effects |> should equal [ "messages", "auth-required: messages are private" ]
        allEose effects |> should equal [ "messages" ]
        statuses refused |> should equal [ AuthenticationFailed "restricted: not a member" ]
        progress refused |> should equal [ "messages", Closed "auth-required: messages are private" ]
        signed againEffects |> should be Empty
        closedSubscriptions againEffects |> should equal [ "messages", "auth-required: messages are private" ]

    [<Fact>]
    let ``A login waits for the relay's challenge, for a while`` () =
        let _, account, state = loggedOut ()
        let closed, closedEffects = received (RMClosed ("messages", "auth-required: log in")) state
        let challenged, challengeEffects = received (RMAuth "late") closed
        let waitedTooLong = AuthenticationTimedOut (testUri1, clientOf closed, account, AwaitingChallenge)
        let timedOut, timeoutEffects = update waitedTooLong closed

        signed closedEffects |> should be Empty
        closedEffects
        |> List.exists (function
            | DispatchAfter (delay, AuthenticationTimedOut (uri, _, waiting, AwaitingChallenge)) ->
                delay = authTimeout && uri = testUri1 && AuthorId.equals waiting account
            | _ -> false)
        |> should equal true
        statuses closed |> should equal [ AwaitingChallenge ]
        signingAs challengeEffects |> should equal [ AuthorId.toHex account ]
        statuses challenged |> should equal [ Authenticating None ]
        // Once the challenge came, the wait for it is over
        update waitedTooLong challenged |> fst |> statuses |> should equal [ Authenticating None ]
        statuses timedOut |> should equal [ AuthenticationFailed "the relay wants a login but sent no challenge" ]
        closedSubscriptions timeoutEffects |> should equal [ "messages", "auth-required: log in" ]

    [<Fact>]
    let ``A login the relay does not answer in time fails`` () =
        let _, account, state = loggedOut ()
        let sent, _ = refusedThenSigned state
        let timedOut, effects = update (AuthenticationTimedOut (testUri1, clientOf sent, account, Authenticating None)) sent

        statuses timedOut |> should equal [ AuthenticationFailed "timed out: the relay did not answer the login" ]
        closedSubscriptions effects |> should equal [ "messages", "auth-required: messages are private" ]

    [<Fact>]
    let ``A login signed for an older challenge is signed again for the relay's latest`` () =
        let _, account, state = loggedOut ()
        let challenged, _ = received (RMAuth "first") state
        let closed, closedEffects = received (RMClosed ("messages", "auth-required: log in")) challenged
        let rechallenged, _ = received (RMAuth "second") closed
        let _, effects = updateAll (signed closedEffects) rechallenged

        loginsSent effects |> should be Empty
        effects
        |> List.choose (function SignAuthenticationEffect (_, _, challenge, signer, _) -> Some (challenge, AuthorId.toHex signer) | _ -> None)
        |> should equal [ "second", AuthorId.toHex account ]

    [<Fact>]
    let ``An event a relay refuses for want of a login is published again once its author logged in`` () =
        let secret, _, state = loggedOut ()
        let note = Event.createNote "hello" |> Event.sign secret
        let publishing, _ = update (PublishTo ([ testUri1 ], note)) state
        let challenged, _ = received (RMAuth "challenge") publishing
        let refused, refusedEffects = received (RMACK (note.Id, false, "auth-required: members only")) challenged
        let sent, sentEffects = updateAll (signed refusedEffects) refused
        let login = loginsSent sentEffects |> List.exactlyOne
        let loggedIn, loginEffects = received (RMACK (login.Id, true, "")) sent
        let _, answerEffects = received (RMACK (note.Id, true, "")) loggedIn

        // The app hears only the relay's last word
        acks refusedEffects |> should be Empty
        acks loginEffects |> should be Empty
        published loginEffects |> should equal [ EventId.toHex note.Id ]
        acks answerEffects |> should equal [ EventId.toHex note.Id, true, "" ]

    [<Fact>]
    let ``A gift wrap a relay refuses for want of a login logs in as the account, not as the key that signed it`` () =
        let secret, account, state = loggedOut ()
        let recipient = SecretKey.getPubKey (SecretKey.createNewRandom ())
        let wrap =
            PrivateMessage.create account [ recipient ] DateTime.UtcNow None None "hello"
            |> GiftWrap.create secret recipient DateTime.UtcNow
        let publishing, _ = update (PublishTo ([ testUri1 ], wrap)) state
        let challenged, _ = received (RMAuth "challenge") publishing
        let refused, refusedEffects = received (RMACK (wrap.Id, false, "auth-required: log in to send messages")) challenged
        let sent, sentEffects = updateAll (signed refusedEffects) refused
        let login = loginsSent sentEffects |> List.exactlyOne
        let loggedIn, loginEffects = received (RMACK (login.Id, true, "")) sent

        signingAs refusedEffects |> should equal [ AuthorId.toHex account ]
        AuthorId.toHex login.PubKey |> should equal (AuthorId.toHex account)
        acks refusedEffects |> should be Empty
        published loginEffects |> should equal [ EventId.toHex wrap.Id ]
        let _, answerEffects = received (RMACK (wrap.Id, true, "")) loggedIn
        acks answerEffects |> should equal [ EventId.toHex wrap.Id, true, "" ]

    [<Fact>]
    let ``An event refused when the login failed reaches the app with what the relay said of it`` () =
        let secret, _, state = loggedOut ()
        let note = Event.createNote "hello" |> Event.sign secret
        let publishing, _ = update (PublishTo ([ testUri1 ], note)) state
        let challenged, _ = received (RMAuth "challenge") publishing
        let refused, refusedEffects = received (RMACK (note.Id, false, "auth-required: members only")) challenged
        let sent, sentEffects = updateAll (signed refusedEffects) refused
        let login = loginsSent sentEffects |> List.exactlyOne
        let _, effects = received (RMACK (login.Id, false, "invalid: bad challenge")) sent

        acks effects |> should equal [ EventId.toHex note.Id, false, "auth-required: members only" ]

    [<Fact>]
    let ``A relay open to publish an event stays open while the event waits for a login`` () =
        let secret, _, state = loggedOut ()
        let note = Event.createNote "hello" |> Event.sign secret
        let publishing, _ = update (PublishTo ([ testUri2 ], note)) state
        let connectedState, _ = connected [ testUri2 ] publishing
        let refused, effects = update (RelayMessageReceived (testUri2, RMACK (note.Id, false, "auth-required: members only"))) connectedState

        disconnectEffects effects |> should be Empty
        RelayPool.isConnected testUri2 refused.RelayPool |> should equal true

    [<Fact>]
    let ``Without a signer for its account, a subscription a relay ends for want of a login is closed`` () =
        let account = SecretKey.getPubKey (SecretKey.createNewRandom ())
        let state, _ = updateAll [ ConnectToRelay testUri1; AddAccount account ] (State.empty dummyConnector)
        let connectedState, _ = connected [ testUri1 ] state
        let subscribed, _ = updateAll [ Subscribe (Account account, "messages", filters); RelayMessageReceived (testUri1, RMAuth "challenge") ] connectedState
        let _, effects = received (RMClosed ("messages", "auth-required: log in")) subscribed

        signed effects |> should be Empty
        closedSubscriptions effects |> should equal [ "messages", "auth-required: log in" ]

    [<Fact>]
    let ``The application's subscriptions log in as the first account Ndk can sign for`` () =
        let readOnly = SecretKey.getPubKey (SecretKey.createNewRandom ())
        let secret = SecretKey.createNewRandom ()
        let account = SecretKey.getPubKey secret
        let state, _ =
            updateAll [ ConnectToRelay testUri1; AddAccount readOnly; AddAccount account; SetSigner (account, Some (Event.sign secret)) ] (State.empty dummyConnector)
        let connectedState, _ = connected [ testUri1 ] state
        let subscribed, _ = updateAll [ Subscribe (Application, "feed", filters); RelayMessageReceived (testUri1, RMAuth "challenge") ] connectedState
        let _, effects = received (RMClosed ("feed", "auth-required: log in")) subscribed

        signingAs effects |> should equal [ AuthorId.toHex account ]

    [<Fact>]
    let ``What a relay refuses again after the login is sent again once, then refused`` () =
        let secret, account, state = loggedOut ()
        let note = Event.createNote "hello" |> Event.sign secret
        let others, _ = updateAll [ Subscribe (Account account, "notifications", filters); PublishTo ([ testUri1 ], note) ] state
        let sent, login = refusedThenSigned others
        let loggedIn, _ = received (RMACK (login.Id, true, "")) sent
        // The relay answers what it got before the login after it took the login
        let late, lateEffects = updateAll [ RelayMessageReceived (testUri1, RMClosed ("notifications", "auth-required: log in")); RelayMessageReceived (testUri1, RMACK (note.Id, false, "auth-required: log in")) ] loggedIn
        let _, finalEffects = updateAll [ RelayMessageReceived (testUri1, RMClosed ("notifications", "auth-required: log in")); RelayMessageReceived (testUri1, RMACK (note.Id, false, "auth-required: log in")) ] late

        subscribedOn "notifications" late lateEffects |> should equal [ string testUri1 ]
        published lateEffects |> should equal [ EventId.toHex note.Id ]
        acks lateEffects |> should be Empty
        closedSubscriptions finalEffects |> should equal [ "notifications", "auth-required: log in" ]
        acks finalEffects |> should equal [ EventId.toHex note.Id, false, "auth-required: log in" ]

    [<Fact>]
    let ``A lost connection forgets its logins, and refuses the events that waited for one`` () =
        let secret, _, state = loggedOut ()
        let note = Event.createNote "hello" |> Event.sign secret
        let publishing, _ = update (PublishTo ([ testUri1 ], note)) state
        let refused, _ = received (RMACK (note.Id, false, "auth-required: members only")) publishing
        let lost, effects = update (RelayDisconnected (testUri1, clientOf refused, "reset")) refused

        acks effects |> should equal [ EventId.toHex note.Id, false, "connection lost: reset" ]
        lost.Authentication |> should be Empty

    [<Fact>]
    let ``A subscription made again forgets that it waited for a login`` () =
        let _, account, state = loggedOut ()
        let sent, login = refusedThenSigned state
        let again, _ = update (Subscribe (Account account, "messages", filters)) sent
        let _, effects = received (RMACK (login.Id, true, "")) again

        progress again |> should equal [ "messages", Sending ]
        subscribedOn "messages" again effects |> should be Empty

    [<Fact>]
    let ``Subscriptions ended for want of a login before Ndk could sign for their account are sent again once it can`` () =
        let secret = SecretKey.createNewRandom ()
        let account = SecretKey.getPubKey secret
        let state, _ = updateAll [ ConnectToRelay testUri1; AddAccount account ] (State.empty dummyConnector)
        let connectedState, _ = connected [ testUri1 ] state
        let subscribed, _ = updateAll [ Subscribe (Account account, "messages", filters); RelayMessageReceived (testUri1, RMAuth "challenge") ] connectedState
        let closed, _ = received (RMClosed ("messages", "auth-required: log in")) subscribed
        let signing, signerEffects = update (SetSigner (account, Some (Event.sign secret))) closed
        let sent, sentEffects = updateAll (signed signerEffects) signing
        let login = loginsSent sentEffects |> List.exactlyOne
        let _, answerEffects = received (RMACK (login.Id, true, "")) sent

        progress closed |> should equal [ "messages", Closed "auth-required: log in" ]
        progress signing |> should equal [ "messages", AwaitingAuthentication ]
        subscribedOn "messages" sent answerEffects |> should equal [ string testUri1 ]

    /// A relay that wants a login for everything: it answers subscriptions and events with
    /// "auth-required:" until a login answers its challenge, and then as relays do. What it sends
    /// before Ndk listens waits for it, as it would in a socket.
    let wantingLogin (logins: Collections.Concurrent.ConcurrentQueue<Event>) : ConnectToRelay =
        fun uri _ -> async {
            let gate = obj ()
            let listener : (Result<RelayMessage, string> -> unit) option ref = ref None
            let waiting = Collections.Generic.List<RelayMessage>()
            let loggedIn = ref false
            let send message =
                lock gate (fun () ->
                    match listener.Value with
                    | Some listen -> listen (Ok message)
                    | None -> waiting.Add message)
            return {
                publish = fun event ->
                    if loggedIn.Value then send (RMACK (event.Id, true, ""))
                    else send (RMACK (event.Id, false, "auth-required: members only"))
                subscribe = fun subId _ ->
                    if loggedIn.Value then
                        send (RMEvent (subId, createTestEvent DateTime.UtcNow subId))
                        send (RMEOSE subId)
                    else
                        send (RMAuth "challenge")
                        send (RMClosed (subId, "auth-required: members only"))
                unsubscribe = fun _ -> ()
                authenticate = fun login ->
                    logins.Enqueue login
                    let answers =
                        login.Kind = Kind.ClientAuthentication
                        && Event.verify login
                        && List.contains (Tag ("challenge", [ "challenge" ])) login.Tags
                        && List.contains (Tag ("relay", [ uri.AbsoluteUri ])) login.Tags
                    loggedIn.Value <- answers
                    send (RMACK (login.Id, answers, if answers then "" else "invalid: not a login"))
                startListening = fun onMessage _ -> async {
                    lock gate (fun () ->
                        for message in waiting do onMessage (Ok message)
                        waiting.Clear ()
                        listener.Value <- Some onMessage)
                    // Listening lasts as long as the connection, which this relay never closes
                    do! Async.Sleep Threading.Timeout.Infinite }
                disconnect = fun () -> async { () } } }

    [<Fact>]
    let ``Ndk logs in on a relay that wants a login, and gets what the relay refused before`` () =
        let logins = Collections.Concurrent.ConcurrentQueue<Event>()
        let allEoses = Collections.Concurrent.ConcurrentQueue<SubscriptionId>()
        let heard = Collections.Concurrent.ConcurrentQueue<SubscriptionId>()
        let answers = Collections.Concurrent.ConcurrentQueue<bool * string>()
        let path = tempStorePath ()
        let library =
            Library.create
                (wantingLogin logins)
                (Path.GetDirectoryName path |> nonNull)
                EventStore.noOp
                allEoses.Enqueue
                Library.noOpSubscriptionClosedHandler
                Threading.CancellationToken.None
        library.AddEventListener (fun _ subId _ -> heard.Enqueue subId) |> ignore
        library.Dispatch (AddAckListener (newListenerId (), fun _ _ accepted message -> answers.Enqueue (accepted, message)))
        let secret = SecretKey.createNewRandom ()
        let account = SecretKey.getPubKey secret
        library.AddAccount account
        library.SetSigner account (Some (Event.sign secret))
        library.Connect testUri1
        library.Subscribe (Account account) "messages" filters
        library.PublishTo [ testUri1 ] (Event.createNote "hello" |> Event.sign secret)

        let deadline = DateTime.UtcNow.AddSeconds 10.0
        while (allEoses.IsEmpty || answers.IsEmpty) && DateTime.UtcNow < deadline do
            Threading.Thread.Sleep 20
        // Nothing more comes
        Threading.Thread.Sleep 100

        List.ofSeq heard |> should equal [ "messages" ]
        List.ofSeq allEoses |> should equal [ "messages" ]
        List.ofSeq answers |> should equal [ true, "" ]
        logins.Count |> should equal 1
        authenticationsOn testUri1 (library.GetState ()) |> List.map snd |> should equal [ Authenticated ]


type ``What a search finds is its own (NIP-50)``() =

    let searching = Request.Filter.all |> Request.Filter.kinds [ Kind.Text ] |> Request.Filter.search "nostr"

    let passedOn (subId: SubscriptionId) effects =
        effects |> List.exists (function NotifyEventListeners (_, id, _, _) -> id = subId | _ -> false)

    [<Fact>]
    let ``A subscription that searches hears an event another subscription brought first`` () =
        let state =
            { createConnectedState [ testUri1 ] with
                Subscriptions = Map.ofList [ "feed", appSubscription [ Request.Filter.all ]; "search-1", appSubscription [ searching ] ] }
        let note = createTestEvent DateTime.UtcNow "a nostr client"
        let received, _ = update (EventReceived (testUri1, "feed", note)) state

        wantsEventsAgain "search-1" received |> should equal true
        let again, effects = update (EventReceivedAgain (testUri1, "search-1", note)) received
        passedOn "search-1" effects |> should equal true
        // Neither stored nor recorded again
        effects |> List.exists (function PersistEvent _ -> true | _ -> false) |> should equal false
        EventIndex.count again.Events |> should equal 1

    [<Fact>]
    let ``Other subscriptions hear an event once`` () =
        let state =
            { createConnectedState [ testUri1 ] with
                Subscriptions = Map.ofList [ "feed", appSubscription [ Request.Filter.all ] ] }
        let note = createTestEvent DateTime.UtcNow "a nostr client"

        wantsEventsAgain "feed" state |> should equal false
        // Nor does a search once it is closed
        wantsEventsAgain "search-1" state |> should equal false
        let _, effects = update (EventReceivedAgain (testUri1, "search-1", note)) state
        passedOn "search-1" effects |> should equal false

    [<Fact>]
    let ``What the spam filter refuses now is not passed on again`` () =
        let state =
            { createConnectedState [ testUri1 ] with
                Subscriptions = Map.ofList [ "search-1", appSubscription [ searching ] ] }
            |> fun state -> update (SetSpamFilter (fun _ _ -> SpamFilter.Hide "spam")) state |> fst
        let note = createTestEvent DateTime.UtcNow "a nostr client"

        let after, effects = update (EventReceivedAgain (testUri1, "search-1", note)) state
        passedOn "search-1" effects |> should equal false
        after.Hidden |> should be Empty
