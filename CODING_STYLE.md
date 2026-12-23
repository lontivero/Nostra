# Nostra Coding Style Guide

This document describes the coding conventions, patterns, and architectural decisions used in the Nostra and Nostra.Relay projects. Follow these guidelines to produce code that is consistent with the existing codebase.

---

## 1. Language and Paradigm

### Primary Language: F#
- **Functional-first approach**: Prefer pure functions, immutability, and composition
- **Avoid object-oriented patterns**: No classes with methods; use modules with functions instead
- **No inheritance**: Use discriminated unions and composition

### When to Use Imperative Code
- I/O operations (database, network, file system)
- Performance-critical sections (rare)
- Interop with .NET libraries that require it

---

## 2. Project and File Organization

### Project Structure
```
Nostra/              # Core library - protocol types and logic
Nostra.Relay/        # Server implementation
Nostra.Client/       # CLI application
Nostra.Desktop/      # GUI application (Avalonia/FuncUI)
Nostra.Tests/        # Unit and integration tests
```

### File Naming
- **PascalCase** for all `.fs` files: `Types.fs`, `Event.fs`, `ClientRegistry.fs`
- **Test files**: Suffix with `Tests.fs`: `Bech32Tests.fs`, `QueryBuildingTests.fs`
- **One module per file** (with rare exceptions for tightly coupled helpers)

### Compilation Order (Critical in F#)
Files are listed in `.fsproj` in dependency order - dependencies must appear before dependents:
```xml
<Compile Include="Utils.fs" />
<Compile Include="Types.fs" />       <!-- depends on Utils -->
<Compile Include="SecretKey.fs" />   <!-- depends on Types -->
<Compile Include="Event.fs" />       <!-- depends on SecretKey, Types -->
```

---

## 3. Namespace and Module Conventions

### Namespace Declaration
- Use single namespace per file at the top
- Core library uses `Nostra` namespace
- Relay uses module-level declarations without namespace

```fsharp
// Core library pattern (Nostra/)
namespace Nostra

open System
open Utils

type EventId = EventId of byte[]

// Relay pattern (Nostra.Relay/)
module Database

open Nostra
open Nostra.Relay
```

### Module Organization
- **RequireQualifiedAccess** for utility modules to avoid name pollution:
```fsharp
[<RequireQualifiedAccess>]
module Option =
    let ofTuple = function
        | true, value -> Some value
        | _ -> None

[<RequireQualifiedAccess>]
module List =
    let ungroup lst = ...
```

- **Companion modules** for types share the type name:
```fsharp
type EventId = EventId of byte[]

module EventId =
    let parse = ...
    let toBytes (EventId eid) = eid
    let toHex (EventId eid) = toHex eid
```

### Nested Modules
Group related functionality with nested modules:
```fsharp
module Relay =
    module Request =
        type Filter = { ... }
        module Decode = ...

    module Response =
        type RelayMessage = ...
        module Encode = ...
```

---

## 4. Type Definitions

### Single-Case Discriminated Unions for Type Safety
Wrap primitive types to prevent mixing them up:
```fsharp
type EventId = EventId of byte[]
type AuthorId = AuthorId of ECXOnlyPubKey
type SecretKey = SecretKey of ECPrivKey
type SchnorrSignature = SchnorrSignature of SecpSchnorrSignature
```

### Type Aliases for Clarity
```fsharp
type ProfileName = string
type SubscriptionId = string
type SerializedEvent = string
```

### Record Types
- Opening brace on same line as type name
- Fields aligned, one per line:
```fsharp
type Event =
    { Id: EventId
      PubKey: AuthorId
      CreatedAt: DateTime
      Kind: Kind
      Tags: Tag list
      Content: string
      Signature: SchnorrSignature }
```

### Struct Enums for Protocol Values
```fsharp
[<Struct>]
type Kind =
    | Metadata = 0
    | Text = 1
    | Recommend = 2
    | Contacts = 3
    | Encrypted = 4
    // Use underscores for readability in large numbers
    | GitPatch = 1_617
    | ReplaceableStart = 10_000
```

### Discriminated Unions for Messages
```fsharp
type ClientMessage =
    | CMEvent of Event
    | CMSubscribe of SubscriptionId * Filter list
    | CMUnsubscribe of SubscriptionId

type RelayMessage =
    | RMEvent of SubscriptionId * SerializedEvent
    | RMNotice of string
    | RMAck of EventId * bool * string
    | RMEOSE of string
```

### Tuples as Types
```fsharp
type Tag = string * (string list)
type SingleTag = string * string
```

---

## 5. Function Patterns

### Function Signatures
- Short functions: inline type annotations
- Complex functions: separate signature or let type inference work

```fsharp
// Short - inline
let toHex (bytes: byte[]) =
    bytes |> Convert.ToHexString |> (fun s -> s.ToLower())

// Type inferred - no annotations needed
let parse = function
    | Base64 64 byteArray -> Ok (EventId byteArray)
    | invalid -> Error $"EventId is invalid..."
```

### Pattern Matching
Prefer `function` keyword for single-argument pattern matching:
```fsharp
let parse = function
    | Base64 64 byteArray ->
        match (ECXOnlyPubKey.TryCreate byteArray) with
        | true, author -> Ok (AuthorId author)
        | _ -> Error "The byte array is not a valid xonly publick key."
    | invalid ->
        Error $"Author is invalid..."
```

### Active Patterns
Use for complex matching logic:
```fsharp
let (|Base64|_|) (len: int) (str: string) =
    let ishexa c =
        (c >= 'a' && c <= 'f') || (c >= '0' && c <= 'f')
    match str with
    | s when s.Length = len && s.ToCharArray() |> Array.forall ishexa ->
        Some (fromHex s)
    | _ -> None
```

### Pipeline Style
Heavy use of pipelines for data transformation:
```fsharp
let serialize event =
    event |> Encode.event |> Encode.toCanonicalForm

let toUnixTime date =
    date - DateTime.UnixEpoch |> (fun t -> t.TotalSeconds) |> uint32

// Multi-step pipelines
let computedId =
    event
    |> toUnsignedEvent
    |> getEventId event.PubKey
```

### Destructuring in Parameters
Extract values from wrapper types directly:
```fsharp
let toBytes (AuthorId ecpk) = ecpk.ToBytes()
let toHex (EventId eid) = toHex eid
let sign content (SecretKey secret) = secret.SignBIP340 content
```

### Partial Application
Build specialized functions from general ones:
```fsharp
let notes filter = { filter with Kinds = [Kind.Text] }
let metadata filter = { filter with Kinds = [Kind.Metadata] }
let since dateTime filter = { filter with Since = Some dateTime }
let limit count filter = { filter with Limit = Some count }
```

---

## 6. Error Handling

### Result Type for Expected Errors
```fsharp
let parse = function
    | Base64 64 byteArray -> Ok (EventId byteArray)
    | invalid -> Error $"EventId is invalid. Length is %i{invalid.Length / 2}"

// Chaining results
let deserialize str =
    Decode.fromString Decode.clientMessage str
```

### Custom Error Types
```fsharp
type EventProcessingError =
    | UnexpectedError of Exception
    | BusinessError of RelayMessage

let ackError eventId error =
    BusinessError (RMAck (eventId, false, error))

let noticeError error =
    BusinessError (RMNotice error)
```

### Computation Expressions for Error Flow
Use `result { }` and `asyncResult { }` from FsToolkit.ErrorHandling:
```fsharp
let canPersistEvent event limits writePolicy sourceInfo = result {
    do! Result.requireTrue (ackError event.Id "invalid: too many tags")
        (event.Tags.Length <= limits.MaxEventTags)
    do! Result.requireTrue (ackError event.Id "invalid: content too large")
        (event.Content.Length <= limits.MaxContentLength)
    do! Result.requireTrue (ackError event.Id "invalid: the signature is incorrect")
        (Event.verify event)
    do! checkWritePolicy event writePolicy sourceInfo
}

let saveEvent connection preprocessedEvent = asyncResult {
    let! ids = connection |> Sql.query "..." |> Sql.executeAsync (...)
    match ids with
    | [] -> return ()
    | id :: _ ->
        if tags.Length > 0 then
            let! _ = connection |> Sql.executeTransactionAsync [...]
            return ()
        return ()
}
```

### Option for Nullable Values
```fsharp
let expirationUnixDateTime (event: Event) =
    event.Tags
    |> Tag.findByKey "expiration"
    |> List.tryHead
    |> Option.bind (Int32.TryParse >> Option.ofTuple)
```

---

## 7. JSON Encoding/Decoding (Thoth.Json.Net)

### Decoder Pattern
```fsharp
module Decode =
    let eventId: Decoder<EventId> =
        Decode.string
        |> Decode.map (fun x -> EventId.parse x)
        |> Decode.andThen ofResult

    let event: Decoder<Event> =
        Decode.object (fun get ->
            { Id = get.Required.Field "id" Decode.eventId
              PubKey = get.Required.Field "pubkey" Decode.authorId
              CreatedAt = get.Required.Field "created_at" Decode.unixDateTime
              Kind = get.Required.Field "kind" Decode.Enum.int
              Tags = get.Required.Field "tags" Tag.Decode.tagList
              Content = get.Required.Field "content" Decode.string
              Signature = get.Required.Field "sig" Decode.schnorrSignature })
```

### Encoder Pattern
```fsharp
module Encode =
    let eventId (EventId id) = Encode.string (toHex id)

    let event (event: Event) =
        Encode.object
            [ "id", Encode.eventId event.Id
              "pubkey", Encode.authorId event.PubKey
              "created_at", Encode.unixDateTime event.CreatedAt
              "kind", Encode.Enum.int event.Kind
              "tags", Tag.Encode.tagList event.Tags
              "content", Encode.string event.Content
              "sig", Encode.schnorrSignature event.Signature ]
```

### Optional Fields with Defaults
```fsharp
let decode : Decoder<RelayConfig> =
    Decode.object (fun get ->
        let defaults = defaults
        { LogLevel = get.Optional.Field "log_level" LogLevel.decode
              |> Option.defaultValue defaults.LogLevel
          DatabasePath = get.Optional.Field "database_path" Decode.string
              |> Option.defaultValue defaults.DatabasePath
          RelayInfo = get.Optional.Field "relay_info" RelayInfo.decode
              |> Option.defaultValue defaults.RelayInfo })
```

---

## 8. Async and Concurrency

### Async Workflows
```fsharp
let connectToRelay uri =
    let ws = new ClientWebSocket()
    async {
        use connectCancellationToken = new CancellationTokenSource(TimeSpan.FromSeconds(3.0))
        let cts = CancellationTokenSource.CreateLinkedTokenSource(
            Async.DefaultCancellationToken, connectCancellationToken.Token)
        do! ws.ConnectAsync (uri, cts.Token) |> Async.AwaitTask
        return { publish = ...; subscribe = ...; ... }
    }
```

### MailboxProcessor for Actor Model
Use for thread-safe state management:
```fsharp
type ClientRegistryAction =
    | Subscribe of ClientId * EventEvaluator
    | Unsubscribe of ClientId
    | NotifyEvent of StoredEvent

[<TailCall>]
let rec processClientRegistrationRequestLoop
        (evaluators: Dictionary<ClientId, EventEvaluator>)
        (notifyToAll: StoredEvent -> unit)
        (inbox: MailboxProcessor<ClientRegistryAction>) = async {
    let! msg = inbox.Receive()
    match msg with
    | Subscribe (clientId, evaluator) -> evaluators.Add(clientId, evaluator)
    | Unsubscribe clientId -> evaluators.Remove(clientId) |> ignore
    | NotifyEvent storedEvent -> notifyToAll storedEvent
    return! processClientRegistrationRequestLoop evaluators notifyToAll inbox
}

let createClientRegistry () =
    let evaluators = Dictionary<ClientId, EventEvaluator>()
    let worker = MailboxProcessor<ClientRegistryAction>.Start(
        processClientRegistrationRequestLoop evaluators notifyToAll)
    {
        subscribe = fun clientId evaluator -> worker.Post (Subscribe (clientId, evaluator))
        unsubscribe = fun clientId -> worker.Post (Unsubscribe clientId)
        notifyEvent = fun storedEvent -> worker.Post (NotifyEvent storedEvent)
    }
```

### TailCall Attribute
Mark recursive async functions with `[<TailCall>]`:
```fsharp
[<TailCall>]
let rec processRelayMessagesLoop (webSocket: WebSocket) (inbox: MailboxProcessor<RelayMessage>) = async {
    let! msg = inbox.Receive()
    let! result = webSocket.send Text (toPayload msg) true
    return! processRelayMessagesLoop webSocket inbox
}
```

---

## 9. Dependency Injection Pattern

### Reader Monad
Use a simple Reader monad for dependency injection:
```fsharp
module Monad =
    type Reader<'environment, 'a> = Reader of ('environment -> 'a)

    let injectedWith environment (Reader action) =
        action environment
```

### Context Records
Bundle dependencies into context records:
```fsharp
type Context = {
    eventStore : EventStore
    clientRegistry : ClientRegistry
    logger: IOLogger
    config: RelayConfig
}

// Usage
let webSocketHandler () =
    Monad.Reader (fun (ctx : Context) -> handle ctx)

// Injection
let wsHandler = Monad.injectedWith env (webSocketHandler ())
```

### Function Records as Interfaces
Instead of interfaces, use records of functions:
```fsharp
type EventStore = {
    saveEvent : StoredEvent -> Async<Result<unit, exn>>
    deleteEvents : AuthorId -> string list -> Async<Result<int list, exn>>
    fetchEvents : Request.Filter list -> DateTime -> Async<Result<SerializedEvent list, exn>>
}

type ClientRegistry = {
    subscribe : ClientId -> EventEvaluator -> unit
    unsubscribe : ClientId -> unit
    notifyEvent : StoredEvent -> unit
}
```

---

## 10. C# Interoperability

### CompiledName Attribute
Add C#-friendly names for public API:
```fsharp
[<CompiledName("EventIdT")>]
type EventId = EventId of byte[]

[<CompiledName("Parse")>]
let parse = function ...

[<CompiledName("ToByteArray")>]
let toBytes (EventId eid) = eid

[<CompiledName("ConnectToRelayAsync")>]
let connectToRelayAsync uri =
    connectToRelay uri |> Async.StartAsTask
```

### Accessor Functions for DUs
Provide extraction functions for C#:
```fsharp
[<CompiledName("GetEvent")>]
let getEvent = function
    | RMEvent(sid, evnt) -> sid, evnt
    | _ -> failwith "Not an event relay message"

[<CompiledName("GetNotice")>]
let getNotice = function
    | RMNotice str -> str
    | _ -> failwith "Not a notice relay message"
```

---

## 11. Database Access (Fumble/SQLite)

### Query Construction
```fsharp
let fetchEvents connection filters =
    let query, parameters = buildQueryForFilters filters
    connection
    |> Sql.query query
    |> Sql.parameters parameters
    |> Sql.executeAsync (fun read -> read.string "serialized_event")
```

### Parameterized Queries
Always use parameterized queries:
```fsharp
connection
|> Sql.query "SELECT id FROM events WHERE author=@author AND kind=@kind"
|> Sql.parameters [
    "@author", Sql.bytes author
    "@kind", Sql.int kind ]
|> Sql.executeAsync (fun read -> read.int64 "id")
```

### Transaction Handling
```fsharp
connection
|> Sql.executeTransactionAsync [
    "INSERT INTO tags(event_id, name, value) VALUES (@event_id, @name, @value)",
    tags |> List.map (fun (key, value) -> [
        "@event_id", Sql.int64 id
        "@name", Sql.string key
        "@value", Sql.string value ])]
```

---

## 12. Testing Conventions

### Test Class Naming with Backticks
Use readable names with spaces:
```fsharp
type ``Nip19 Bech32-Shareable entities``(output:ITestOutputHelper) =

    [<Fact>]
    let ``Encode/Decode nsec`` () = ...

    [<Fact>]
    let ``Encode/Decode npub`` () = ...

type ``Single Filters``(output:ITestOutputHelper) =

    [<Fact>]
    let ``Query Empty`` () = ...
```

### FsUnit Assertions
Use `should equal` for assertions:
```fsharp
[<Fact>]
let ``Query Kinds`` () =
    let filter = createFilter "{ \"kinds\" : [1,2] }"
    let query, parameters = materializeSingleQuery (Database.buildQueryForFilter now filter)

    should equal
        "SELECT ... WHERE ... AND e.kind IN (@s0_e_kind0,@s0_e_kind1) ..."
        query

    should equal [
       "@s0_e_deleted", false :> obj
       "@s0_e_kind0", 1
       "@s0_e_kind1", 2
    ] (parameters |> List.map (fun (k, v) -> k, v.Value))
```

### Helper Functions
Create test helpers for common setup:
```fsharp
let createFilter s =
    let filter = s |> Thoth.Json.Net.Decode.fromString Filter.Decode.filter
    match filter with
    | Result.Error e -> failwith e
    | Ok filter -> filter

let materializeSingleQuery (query: Database.Query) =
    let baseQuery, limitStr, e, _ = Database.materializeQuery defaultLimit maxLimit query 0
    baseQuery + limitStr, e
```

---

## 13. Formatting Rules

### Indentation
- **4 spaces** for indentation (no tabs)
- Continuation lines aligned or indented 4 spaces

### Line Length
- Soft limit: ~100 characters
- Hard limit: ~120 characters

### Blank Lines
- One blank line between top-level definitions
- No blank lines within function bodies (generally)

### Opening Braces
- Record definitions: opening brace on same line
- Module definitions: no brace needed

### List Formatting
```fsharp
// Short lists - inline
[ Kind.Text; Kind.Metadata ]

// Long lists - one per line
[ "id", Encode.eventId event.Id
  "pubkey", Encode.authorId event.PubKey
  "created_at", Encode.unixDateTime event.CreatedAt ]
```

---

## 14. Naming Conventions

### Functions
- **camelCase** for all functions: `parse`, `toHex`, `createNewRandom`
- Verbs for actions: `save`, `delete`, `fetch`, `create`
- Adjectives for predicates: `isExpired`, `isReplaceable`, `isEphemeral`

### Types
- **PascalCase**: `EventId`, `AuthorId`, `RelayMessage`
- Suffix with purpose: `StoredEvent`, `UnsignedEvent`, `SubscriptionFilter`

### Modules
- **PascalCase**: `Database`, `EventStore`, `ClientRegistry`
- Match type name for companion modules: `EventId` type + `EventId` module

### Parameters
- **camelCase**: `eventId`, `authorId`, `subscriptionId`
- Descriptive but concise: `conn` for connection, `env` for environment

### Constants
- **camelCase** in F#: `defaultLimit`, `maxLimit`
- Defined at module level:
```fsharp
let defaultLimit = 50
let maxLimit = 5000
```

---

## 15. Common Patterns Summary

| Pattern | When to Use |
|---------|-------------|
| Single-case DU | Wrapping primitives for type safety |
| `Result<'T, string>` | Operations that can fail with error message |
| `Option<'T>` | Values that may not exist |
| `async { }` | I/O operations |
| `asyncResult { }` | I/O operations that can fail |
| `result { }` | Pure computations that can fail |
| `MailboxProcessor` | Thread-safe stateful components |
| `Reader<'env, 'a>` | Dependency injection |
| Record of functions | Interface alternative |
| Nested modules | Grouping related Encode/Decode functions |
| Pipeline operators | Data transformation chains |
| Pattern matching with `function` | Single-argument branching |

---

## 16. Dependencies

### Core Libraries
- **FSharp.Core**: F# standard library
- **Thoth.Json.Net**: JSON encoding/decoding
- **NBitcoin.Secp256k1**: Cryptographic operations
- **FsToolkit.ErrorHandling**: Result/AsyncResult computation expressions

### Relay-Specific
- **Suave**: HTTP/WebSocket server
- **Fumble**: SQLite data access
- **Microsoft.Data.Sqlite**: SQLite provider

### Testing
- **xUnit**: Test framework
- **FsUnit.Xunit**: F#-friendly assertions