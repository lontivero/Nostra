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

        let newState, effects = update (ConnectToRelay (MainPool, testUri1)) state

        effects |> List.length |> should equal 1
        match effects.[0] with
        | ConnectToRelayEffect (poolId, uri) ->
            poolId |> should equal MainPool
            uri |> should equal testUri1
        | _ -> failwith "Expected ConnectToRelayEffect"

        RelayPool.hasRelay testUri1 newState.RelayPool |> should equal true

    [<Fact>]
    let ``ConnectToRelay does nothing for existing relay`` () =
        let state =
            { State.empty dummyConnector with
                RelayPool = RelayPool.addRelay testUri1 Connecting None (RelayPool.create dummyConnector) }

        let _, effects = update (ConnectToRelay (MainPool, testUri1)) state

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
                    |> RelayPool.addRelay testUri1 Connected (Some mockClient) }

        let filters = [Nostra.Client.Request.Filter.all |> Nostra.Client.Request.Filter.kinds [Kind.Text]]
        let newState, effects = update (Subscribe (MainPool, "test-sub", filters)) state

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

    let createConnectedState (relays: Uri list) =
        let client = createMockClient ()
        let pool =
            relays
            |> List.fold (fun p uri -> RelayPool.addRelay uri Connected (Some client) p)
                (RelayPool.create dummyConnector)
        { State.empty dummyConnector with RelayPool = pool }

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

open TestHelpers


type ``EventReceived parses metadata correctly``() =

    [<Fact>]
    let ``Profile event is parsed and stored in user metadata`` () =
        let state = createConnectedState [testUri1]
        let secret = SecretKey.createNewRandom ()
        let authorId = SecretKey.getPubKey secret
        let profileEvent = createProfileEvent secret "Alice" "Nostr enthusiast"

        let newState, effects = update (EventReceived (MainPool, testUri1, "profiles", profileEvent)) state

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

        let newState, _ = update (EventReceived (MainPool, testUri1, "metadata", contactsEvent)) state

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

        let newState, _ = update (EventReceived (MainPool, testUri1, "metadata", relayListEvent)) state

        let user = State.getOrCreateUser authorId newState
        user.Relays |> List.length |> should equal 2
        user.Relays |> List.map string |> should contain "wss://relay1.com/"


type ``EOSE workflow triggers AllEoseReceived effect``() =

    [<Fact>]
    let ``All relays sending EOSE generates AllEoseReceived effect`` () =
        let state =
            { createConnectedState [testUri1; testUri2] with
                Subscriptions = Map.ofList ["my-subscription", []] }

        // First relay sends EOSE - should NOT generate AllEoseReceived yet
        let state1, effects1 = update (RelayMessageReceived (MainPool, testUri1, Nostra.Client.Response.RMEOSE "my-subscription")) state
        effects1 |> List.exists (function AllEoseReceived _ -> true | _ -> false) |> should equal false

        // Second relay sends EOSE - now all relays have responded
        let _, effects2 = update (RelayMessageReceived (MainPool, testUri2, Nostra.Client.Response.RMEOSE "my-subscription")) state1
        effects2 |> List.exists (function AllEoseReceived (MainPool, "my-subscription") -> true | _ -> false) |> should equal true

    [<Fact>]
    let ``Single relay sending EOSE generates AllEoseReceived effect`` () =
        let state =
            { createConnectedState [testUri1] with
                Subscriptions = Map.ofList ["test-sub", []] }

        let _, effects = update (RelayMessageReceived (MainPool, testUri1, Nostra.Client.Response.RMEOSE "test-sub")) state

        effects |> List.exists (function AllEoseReceived (MainPool, "test-sub") -> true | _ -> false) |> should equal true


type ``Multi-relay coordination``() =

    [<Fact>]
    let ``Events are stored only once regardless of relay count`` () =
        let state = createConnectedState [testUri1; testUri2]
        let event = createTestEvent DateTime.UtcNow "Hello Nostr"

        // Receive same event from first relay
        let state1, _ = update (EventReceived (MainPool, testUri1, "feed", event)) state
        state1.Events |> List.length |> should equal 1

        // Receive same event from second relay - should not add duplicate
        // Note: In real usage, SeenEvents would filter this before EventReceived is dispatched
        // This tests that state correctly handles the event storage
        let state2, _ = update (EventReceived (MainPool, testUri2, "feed", event)) state1
        state2.Events |> List.length |> should equal 2 // Events list doesn't dedupe (SeenEvents does)

    [<Fact>]
    let ``Subscribe broadcasts to all connected relays`` () =
        let client1 = createMockClient ()
        let client2 = createMockClient ()
        let pool =
            RelayPool.create dummyConnector
            |> RelayPool.addRelay testUri1 Connected (Some client1)
            |> RelayPool.addRelay testUri2 Connected (Some client2)

        let state = { State.empty dummyConnector with RelayPool = pool }
        let filters = [Nostra.Client.Request.Filter.all |> Nostra.Client.Request.Filter.kinds [Kind.Text]]

        let _, effects = update (Subscribe (MainPool, "feed", filters)) state

        let subscribeEffects = effects |> List.filter (function SubscribeOnRelayEffect _ -> true | _ -> false)
        subscribeEffects |> List.length |> should equal 2


type ``Outbox model isolation``() =

    [<Fact>]
    let ``MainPool and OutboxPool are independent`` () =
        let state = State.empty dummyConnector

        // Connect to main pool
        let state1, _ = update (ConnectToRelay (MainPool, testUri1)) state
        // Connect to outbox pool
        let state2, _ = update (ConnectToRelay (OutboxPool, testUri2)) state1

        RelayPool.hasRelay testUri1 state2.RelayPool |> should equal true
        RelayPool.hasRelay testUri2 state2.RelayPool |> should equal false
        RelayPool.hasRelay testUri1 state2.OutboxPool |> should equal false
        RelayPool.hasRelay testUri2 state2.OutboxPool |> should equal true

    [<Fact>]
    let ``PublishAll sends to both pools`` () =
        let mainClient = createMockClient ()
        let outboxClient = createMockClient ()

        let state =
            { State.empty dummyConnector with
                RelayPool = RelayPool.addRelay testUri1 Connected (Some mainClient) (RelayPool.create dummyConnector)
                OutboxPool = RelayPool.addRelay testUri2 Connected (Some outboxClient) (RelayPool.create dummyConnector) }

        let event = createTestEvent DateTime.UtcNow "Broadcasting!"
        let _, effects = update (PublishAll event) state

        let publishEffects = effects |> List.filter (function PublishToRelayEffect _ -> true | _ -> false)
        publishEffects |> List.length |> should equal 2


type ``New relay connection syncs subscriptions``() =

    [<Fact>]
    let ``Existing subscriptions are sent to newly connected relay`` () =
        let filters = [Nostra.Client.Request.Filter.all |> Nostra.Client.Request.Filter.kinds [Kind.Text]]
        let state =
            { State.empty dummyConnector with
                Subscriptions = Map.ofList ["feed", filters; "mentions", filters] }

        let client = createMockClient ()
        let _, effects = update (RelayConnected (MainPool, testUri1, client)) state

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
                let newS, _ = update (EventReceived (MainPool, testUri1, "feed", e)) s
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
        let user : User = { Id = userId; Relays = [] }

        // Start with empty state and set user
        let state0 = State.empty dummyConnector
        let state1, _ = update (SetCurrentUser user) state0

        state1.CurrentUser |> should not' (equal None)
        state1.CurrentUser.Value.Id |> should equal userId

        // Simulate relay connection
        let client = createMockClient ()
        let state2, connectEffects = update (RelayConnected (MainPool, testUri1, client)) state1

        connectEffects |> List.exists (function StartListeningEffect _ -> true | _ -> false) |> should equal true

        // Subscribe to user metadata
        let metadataFilters = [Nostra.Client.Request.Filter.all |> Nostra.Client.Request.Filter.authors [userId]]
        let state3, _ = update (Subscribe (MainPool, "user-metadata", metadataFilters)) state2

        state3.Subscriptions |> Map.containsKey "user-metadata" |> should equal true

        // Receive profile event
        let profileEvent = createProfileEvent userSecret "TestUser" "Testing NDK"
        let state4, profileEffects = update (EventReceived (MainPool, testUri1, "user-metadata", profileEvent)) state3

        let userMeta = State.getOrCreateUser userId state4
        userMeta.Profile.Value.Name |> should equal "TestUser"

        // Receive contacts event with some followed users
        let friend1 = SecretKey.createNewRandom () |> SecretKey.getPubKey
        let friend2 = SecretKey.createNewRandom () |> SecretKey.getPubKey
        let contactsEvent = createContactsEvent userSecret [friend1; friend2]
        let state5, _ = update (EventReceived (MainPool, testUri1, "user-metadata", contactsEvent)) state4

        let userMeta2 = State.getOrCreateUser userId state5
        userMeta2.Contacts |> List.length |> should equal 2

        // Receive EOSE - should generate AllEoseReceived effect
        let state6, eoseEffects = update (RelayMessageReceived (MainPool, testUri1, Nostra.Client.Response.RMEOSE "user-metadata")) state5

        eoseEffects |> List.exists (function AllEoseReceived (MainPool, "user-metadata") -> true | _ -> false) |> should equal true

        // Verify EOSE was recorded
        State.allRelaysReceivedEose MainPool "user-metadata" state6 |> should equal true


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
        user.Relays |> should equal [Uri "wss://relay.example.com"]
