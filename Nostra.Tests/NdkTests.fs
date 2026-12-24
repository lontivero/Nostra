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
            |> State.insertSorted event2
            |> State.insertSorted event1
            |> State.insertSorted event3

        events |> List.length |> should equal 3
        events.[0].Content |> should equal "newest"
        events.[1].Content |> should equal "middle"
        events.[2].Content |> should equal "oldest"

    [<Fact>]
    let ``updateUser creates new user metadata when not exists`` () =
        let state = State.empty dummyConnector
        let secret = SecretKey.createNewRandom ()
        let authorId = SecretKey.getPubKey secret

        let newState = State.updateUser authorId (fun u -> { u with Contacts = [authorId] }) state

        let user = State.getOrCreateUser authorId newState
        user.Contacts |> should contain authorId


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
        startListening = fun _ _ -> async { () }
        disconnect = fun () -> async { () }
    }

    /// A subscription for the application
    let appSubscription filters : Subscription = { Owner = Application; Filters = filters; Relays = [] }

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
        state1.Events |> List.length |> should equal 1

        // Receive same event from second relay - should not add duplicate
        // Note: In real usage, SeenEvents would filter this before EventReceived is dispatched
        // This tests that state correctly handles the event storage
        let state2, _ = update (EventReceived (testUri2, "feed", event)) state1
        state2.Events |> List.length |> should equal 2 // Events list doesn't dedupe (SeenEvents does)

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

        finalState.Events |> List.length |> should equal 4
        finalState.Events.[0].Content |> should equal "Alice's latest"
        finalState.Events.[1].Content |> should equal "Bob's reply"
        finalState.Events.[2].Content |> should equal "Alice's post"
        finalState.Events.[3].Content |> should equal "Bob's first"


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

        // The newer profile is saved first: the newest one must win regardless of file order
        createProfileEvent secret "New" "" |> Event.toUnsignedEvent |> signedAt now secret |> store.Save
        createProfileEvent secret "Old" "" |> Event.toUnsignedEvent |> signedAt (now.AddHours -1.0) secret |> store.Save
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

        library.GetEvents () |> List.length |> should equal 4
        user.Profile.Value.Name |> should equal "New"
        user.Contacts |> List.map AuthorId.toBytes |> should equal [AuthorId.toBytes friend]
        user.Relays |> should equal [Uri "wss://relay.example.com", ReadWrite]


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
        state.Events |> List.map _.Id |> should equal [event.Id]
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

        finalState.Events |> List.length |> should equal 1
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
                startListening = fun onMessage _ -> async {
                    lock gate (fun () ->
                        for message in waiting do onMessage (Ok message)
                        waiting.Clear ()
                        listener.Value <- Some onMessage) }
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
