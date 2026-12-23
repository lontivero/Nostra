# Nostr Relay Subscription System Specification

**Version:** 1.0
**Based on:** Amethyst Android/Desktop Client
**Applicable NIPs:** NIP-01, NIP-02, NIP-10, NIP-18, NIP-65

---

## Table of Contents

1. [Overview](#1-overview)
2. [Terminology](#2-terminology)
3. [Data Structures](#3-data-structures)
4. [The Outbox Model (NIP-65)](#4-the-outbox-model-nip-65)
5. [Filter Construction](#5-filter-construction)
6. [Subscription Lifecycle](#6-subscription-lifecycle)
7. [EOSE Management and Cursor Tracking](#7-eose-management-and-cursor-tracking)
8. [Reference Discovery and Fetching](#8-reference-discovery-and-fetching)
9. [Priority Queue System](#9-priority-queue-system)
10. [Relay Hint System](#10-relay-hint-system)
11. [Implementation Pseudocode](#11-implementation-pseudocode)
12. [Performance Considerations](#12-performance-considerations)
13. [Error Handling](#13-error-handling)

---

## 1. Overview

This specification describes a relay subscription system for Nostr clients that efficiently fetches events from followed authors using the **NIP-65 Outbox Model**. The system:

- Maps authors to their declared write relays instead of broadcasting to all relays
- Constructs optimized filters with appropriate limits and time boundaries
- Tracks subscription state per-relay with EOSE cursors
- Discovers and fetches referenced content (quotes, replies, reposts)
- Prioritizes metadata loading over secondary content

### 1.1 Design Goals

1. **Bandwidth efficiency**: Minimize redundant requests by targeting specific relays
2. **Freshness**: Maintain live subscriptions that receive new events in real-time
3. **Completeness**: Fetch referenced content to provide full context
4. **Responsiveness**: Prioritize visible content and metadata over background data
5. **Resilience**: Handle relay failures and missing NIP-65 data gracefully

---

## 2. Terminology

| Term | Definition |
|------|------------|
| **Outbox Relay** | A relay where an author publishes their events (NIP-65 write relay) |
| **Inbox Relay** | A relay where an author receives mentions/replies (NIP-65 read relay) |
| **EOSE** | "End Of Stored Events" - relay signal that historical events are done |
| **Filter** | A NIP-01 subscription filter object (`{kinds, authors, since, ...}`) |
| **RelayBasedFilter** | A filter paired with its target relay URL |
| **Subscription** | A named channel (`subId`) receiving events matching filters |
| **Reference** | An event ID or address mentioned in another event (via tags) |
| **Index Relay** | A relay that indexes many authors (e.g., `purplepag.es`, `nos.lol`) |

---

## 3. Data Structures

### 3.1 Core Types

```typescript
type HexKey = string;  // 64-character hex pubkey or event ID
type Kind = number;    // Event kind (1, 6, 30023, etc.)
type Timestamp = number; // Unix timestamp in seconds

interface NormalizedRelayUrl {
  url: string;  // Normalized: lowercase, trailing slash stripped, wss://
}

interface Filter {
  ids?: HexKey[];
  authors?: HexKey[];
  kinds?: Kind[];
  tags?: Record<string, string[]>;  // e.g., {"e": ["abc..."], "p": ["def..."]}
  since?: Timestamp;
  until?: Timestamp;
  limit?: number;
  search?: string;  // NIP-50
}

interface RelayBasedFilter {
  relay: NormalizedRelayUrl;
  filter: Filter;
}
```

### 3.2 Author-Relay Mapping

```typescript
// Maps each relay to the set of authors who write to it
type AuthorsPerRelay = Map<NormalizedRelayUrl, Set<HexKey>>;

// A follow list with outbox information
interface FollowListWithOutbox {
  authors: Set<HexKey>;
  authorsPerRelay: AuthorsPerRelay;
}
```

### 3.3 Subscription State

```typescript
interface SubscriptionState {
  subId: string;
  filters: Map<NormalizedRelayUrl, Filter[]>;
  listener: SubscriptionListener;
  eoseReceived: Map<NormalizedRelayUrl, boolean>;
  lastEoseTime: Map<NormalizedRelayUrl, Timestamp>;
}

interface SubscriptionListener {
  onEvent(event: Event, relay: NormalizedRelayUrl, isLive: boolean): void;
  onEose(relay: NormalizedRelayUrl): void;
  onError?(relay: NormalizedRelayUrl, error: Error): void;
}
```

### 3.4 EOSE Tracking

```typescript
// Tracks EOSE times per user, per follow list, per relay
interface EoseTracker {
  // Key: `${userPubkey}:${listIdentifier}:${relayUrl}`
  lastEoseTime: Map<string, Timestamp>;

  recordEose(user: HexKey, list: string, relay: NormalizedRelayUrl, time: Timestamp): void;
  getSince(user: HexKey, list: string, relay: NormalizedRelayUrl): Timestamp | null;
}
```

### 3.5 Priority Queue

```typescript
enum SubscriptionPriority {
  METADATA = 1,    // Author profiles, referenced notes (highest)
  REACTIONS = 2,   // Likes, zaps, reposts
  BACKGROUND = 3,  // WoT calculations, prefetch (lowest)
}

interface QueuedFilter {
  priority: SubscriptionPriority;
  filter: Filter;
  tag: string;  // For debugging/logging
  enqueuedAt: Timestamp;
}
```

---

## 4. The Outbox Model (NIP-65)

### 4.1 Concept

Instead of sending filters with all followed authors to every relay, the outbox model:

1. Looks up each author's **kind 10002** event (`AdvertisedRelayListEvent`)
2. Extracts the author's declared **write relays** (outbox)
3. Groups authors by their write relays
4. Sends relay-specific filters containing only authors who write to that relay

### 4.2 NIP-65 Event Structure

```json
{
  "kind": 10002,
  "pubkey": "<author-pubkey>",
  "tags": [
    ["r", "wss://relay.example.com/", "write"],
    ["r", "wss://inbox.example.com/", "read"],
    ["r", "wss://both.example.com/"]  // No marker = both read and write
  ]
}
```

### 4.3 Outbox Relay Resolution Algorithm

```
FUNCTION resolveOutboxRelays(authorPubkey: HexKey, cache: Cache) -> Set<NormalizedRelayUrl>:

    // 1. Check for kind 10002 event
    kind10002 = cache.getAddressableEvent(kind=10002, pubkey=authorPubkey)

    IF kind10002 EXISTS:
        relays = extractWriteRelays(kind10002)
        IF relays IS NOT EMPTY:
            RETURN filterBlockedRelays(relays)

    // 2. Fallback: Check relay hints from previous events
    hints = cache.relayHints.getHintsForPubkey(authorPubkey)
    IF hints IS NOT EMPTY:
        RETURN filterBlockedRelays(hints)

    // 3. Final fallback: Use index relays
    RETURN INDEX_RELAYS  // e.g., ["wss://purplepag.es", "wss://nos.lol"]
```

### 4.4 Building Authors-Per-Relay Map

```
FUNCTION buildAuthorsPerRelay(authors: Set<HexKey>, cache: Cache) -> AuthorsPerRelay:

    result = new Map<NormalizedRelayUrl, Set<HexKey>>()

    FOR EACH author IN authors:
        relays = resolveOutboxRelays(author, cache)

        FOR EACH relay IN relays:
            // Skip known problematic relays
            IF isBlockedRelay(relay):
                CONTINUE

            IF NOT result.has(relay):
                result.set(relay, new Set())

            result.get(relay).add(author)

    RETURN result
```

### 4.5 Blocked Relay List

Certain relays should be excluded from outbox resolution:

```typescript
const BLOCKED_OUTBOX_RELAYS = [
  "wss://feeds.nostr.band",    // Aggregator, not a true relay
  "wss://filter.nostr.wine",   // Filtering proxy
  "wss://nwc.primal.net",      // NWC-specific
  "wss://relay.getalby.com",   // Wallet-specific
];
```

---

## 5. Filter Construction

### 5.1 Event Kind Groups

Events are grouped by type for different subscription strategies:

#### 5.1.1 Primary Thread Kinds (High Priority)

```typescript
const HOME_POSTS_NEW_THREAD_KINDS_PRIMARY = [
  1,      // TextNoteEvent - Short text notes
  6,      // RepostEvent - Reposts
  16,     // GenericRepostEvent - Generic reposts
  20,     // PictureEvent - Pictures
  21,     // VideoNormalEvent - Videos
  1018,   // PollEvent - Polls
  6969,   // ZapPollEvent - Zap polls
  9802,   // HighlightEvent - Highlights
  30023,  // LongTextNoteEvent - Long-form articles
  30402,  // ClassifiedsEvent - Classifieds/marketplace
  30818,  // WikiNoteEvent - Wiki articles
];
```

#### 5.1.2 Secondary Thread Kinds (Lower Frequency)

```typescript
const HOME_POSTS_NEW_THREAD_KINDS_SECONDARY = [
  64,     // ChessGameEvent
  2469,   // LiveChessGameChallengeEvent
  2470,   // LiveChessGameEndEvent
  2003,   // TorrentEvent
  // ... other experimental/rare kinds
];
```

#### 5.1.3 Conversation Kinds (Replies/Interactions)

```typescript
const HOME_POSTS_CONVERSATION_KINDS = [
  1111,   // CommentEvent - NIP-22 comments
  1311,   // LiveActivitiesChatMessageEvent
  30311,  // LiveActivitiesEvent
  // Voice messages, poll responses, etc.
];
```

### 5.2 Filter Generation Algorithm

```
FUNCTION generateHomeFilters(
    relay: NormalizedRelayUrl,
    authors: Set<HexKey>,
    sinceNewThreads: Timestamp?,
    sinceConversations: Timestamp?
) -> List<RelayBasedFilter>:

    authorList = authors.toSortedList()  // Deterministic ordering

    filters = []

    // Filter 1: Primary thread kinds
    filters.push(RelayBasedFilter(
        relay = relay,
        filter = Filter(
            kinds = HOME_POSTS_NEW_THREAD_KINDS_PRIMARY,
            authors = authorList,
            limit = min(authorList.length * 10, 500),
            since = sinceNewThreads
        )
    ))

    // Filter 2: Secondary thread kinds (smaller limit)
    filters.push(RelayBasedFilter(
        relay = relay,
        filter = Filter(
            kinds = HOME_POSTS_NEW_THREAD_KINDS_SECONDARY,
            authors = authorList,
            limit = min(authorList.length * 10, 5),
            since = sinceNewThreads
        )
    ))

    // Filter 3: Conversation kinds
    filters.push(RelayBasedFilter(
        relay = relay,
        filter = Filter(
            kinds = HOME_POSTS_CONVERSATION_KINDS,
            authors = authorList,
            limit = min(authorList.length * 10, 500),
            since = sinceConversations
        )
    ))

    RETURN filters
```

### 5.3 Limit Calculation

The `limit` parameter balances completeness against bandwidth:

```
FUNCTION calculateLimit(authorCount: number, kindGroup: KindGroup) -> number:

    baseMultiplier = 10  // Events per author

    maxLimit = CASE kindGroup OF:
        PRIMARY_THREADS -> 500
        SECONDARY_THREADS -> 5
        CONVERSATIONS -> 500
        METADATA -> authorCount  // 1:1 for kind 0
        REACTIONS -> 1000

    RETURN min(authorCount * baseMultiplier, maxLimit)
```

### 5.4 Since Boundary Calculation

The `since` parameter uses two sources:

1. **EOSE cursor**: Last EOSE time from previous subscription to this relay
2. **Feed state**: Timestamp of the oldest fully-loaded note in the feed

```
FUNCTION calculateSince(
    eoseTracker: EoseTracker,
    feedState: FeedState,
    user: HexKey,
    list: string,
    relay: NormalizedRelayUrl
) -> Timestamp?:

    // Priority 1: Use relay-specific EOSE cursor
    eoseSince = eoseTracker.getSince(user, list, relay)
    IF eoseSince IS NOT NULL:
        RETURN eoseSince

    // Priority 2: Use feed's last loaded note timestamp
    feedSince = feedState.lastNoteCreatedAtIfFilled()
    IF feedSince IS NOT NULL:
        RETURN feedSince

    // No boundary - fetch historical
    RETURN NULL
```

---

## 6. Subscription Lifecycle

### 6.1 Subscription Manager

The subscription manager maintains active subscriptions and coordinates updates:

```typescript
interface SubscriptionManager {
  // Active subscriptions by ID
  subscriptions: Map<string, SubscriptionState>;

  // Pending filter updates (debounced)
  pendingUpdates: Map<string, RelayBasedFilter[]>;

  // Methods
  subscribe(subId: string, filters: Map<NormalizedRelayUrl, Filter[]>, listener: SubscriptionListener): void;
  unsubscribe(subId: string): void;
  updateFilters(subId: string, filters: Map<NormalizedRelayUrl, Filter[]>): void;
}
```

### 6.2 Subscription Creation Flow

```
FUNCTION createSubscription(
    subId: string,
    authorsPerRelay: AuthorsPerRelay,
    eoseTracker: EoseTracker,
    feedState: FeedState
):

    // 1. Generate per-relay filters
    filtersPerRelay = new Map<NormalizedRelayUrl, Filter[]>()

    FOR EACH (relay, authors) IN authorsPerRelay:
        sinceNew = calculateSince(eoseTracker, feedState.newThreads, relay)
        sinceReply = calculateSince(eoseTracker, feedState.replies, relay)

        filters = generateHomeFilters(relay, authors, sinceNew, sinceReply)
        filtersPerRelay.set(relay, filters.map(f => f.filter))

    // 2. Create subscription state
    state = SubscriptionState(
        subId = subId,
        filters = filtersPerRelay,
        listener = createListener(subId, eoseTracker),
        eoseReceived = new Map(),
        lastEoseTime = new Map()
    )

    // 3. Send REQ to each relay
    FOR EACH (relay, filters) IN filtersPerRelay:
        sendREQ(relay, subId, filters)

    RETURN state
```

### 6.3 Filter Change Detection

Before sending an updated REQ, compare against current filters:

```
FUNCTION needsResendRequest(
    oldFilters: Filter[]?,
    newFilters: Filter[]?
) -> boolean:

    IF oldFilters IS NULL AND newFilters IS NULL:
        RETURN false

    IF oldFilters IS NULL OR newFilters IS NULL:
        RETURN true

    IF oldFilters.length != newFilters.length:
        RETURN true

    // Deep compare each filter
    FOR i IN 0..oldFilters.length:
        IF NOT filtersEqual(oldFilters[i], newFilters[i]):
            RETURN true

    RETURN false
```

### 6.4 Reactive Invalidation Triggers

Subscriptions should be re-evaluated when:

| Trigger | Debounce | Action |
|---------|----------|--------|
| Follow list changes | 1000ms | Rebuild authors-per-relay, regenerate filters |
| Selected feed changes | Immediate | Switch subscription filters |
| Feed type toggle (enable/disable kinds) | Immediate | Add/remove kinds from filters |
| Feed fills up (more notes loaded) | 5000ms | Adjust `since` cursor forward |
| Relay connection restored | Immediate | Resync subscription state |

```
FUNCTION setupReactiveInvalidation(subscription: SubscriptionState, account: Account):

    // Watch follow list changes
    account.followList.observe()
        .debounce(1000ms)
        .onEach { invalidateFilters(subscription) }

    // Watch feed type toggles
    account.settings.enabledHomeFeedTypes.observe()
        .skip(1)  // Ignore initial value
        .onEach { invalidateFilters(subscription) }

    // Watch feed state for cursor advancement
    feedState.lastNoteCreatedAt.observe()
        .sample(5000ms)
        .onEach { invalidateFilters(subscription) }
```

### 6.5 Subscription Closure

```
FUNCTION closeSubscription(subId: string):

    state = subscriptions.get(subId)
    IF state IS NULL:
        RETURN

    // Send CLOSE to each relay
    FOR EACH relay IN state.filters.keys():
        sendCLOSE(relay, subId)

    // Cancel reactive watchers
    cancelWatchers(subId)

    // Remove from active subscriptions
    subscriptions.delete(subId)
```

---

## 7. EOSE Management and Cursor Tracking

### 7.1 EOSE Semantics

When a relay sends EOSE for a subscription:

1. All **stored events** matching the filter have been sent
2. The subscription transitions to **live mode** - only new events will arrive
3. The client should record the EOSE timestamp as a cursor

### 7.2 Per-Relay EOSE Tracking

```
CLASS EoseAccountKey<UserKey>:

    // Structure: Map<UserKey, Map<ListName, Map<RelayUrl, Timestamp>>>
    data: Map<UserKey, Map<string, Map<NormalizedRelayUrl, Timestamp>>>

    FUNCTION newEose(user: UserKey, list: string, relay: NormalizedRelayUrl, time: Timestamp):
        IF NOT data.has(user):
            data.set(user, new Map())
        IF NOT data.get(user).has(list):
            data.get(user).set(list, new Map())

        data.get(user).get(list).set(relay, time)

    FUNCTION getSince(user: UserKey, list: string, relay: NormalizedRelayUrl) -> Timestamp?:
        RETURN data.get(user)?.get(list)?.get(relay)

    FUNCTION clearForUser(user: UserKey):
        data.delete(user)
```

### 7.3 EOSE Listener Implementation

```
FUNCTION createEoseListener(
    subscriptionKey: SubscriptionKey,
    eoseTracker: EoseTracker,
    onInvalidate: () -> void
) -> SubscriptionListener:

    RETURN SubscriptionListener(

        onEvent = (event, relay, isLive) => {
            // Live events also advance the cursor
            IF isLive:
                eoseTracker.recordEose(
                    subscriptionKey.user,
                    subscriptionKey.list,
                    relay,
                    currentTime()
                )
        },

        onEose = (relay) => {
            eoseTracker.recordEose(
                subscriptionKey.user,
                subscriptionKey.list,
                relay,
                currentTime()
            )

            // Optionally invalidate to use new cursor
            IF shouldInvalidateAfterEose:
                onInvalidate()
        }
    )
```

### 7.4 Multi-Relay EOSE Aggregation

For batched requests that span multiple relays, track EOSE completion:

```
CLASS BatchEoseGate:

    targetCount: number
    seenRelays: Set<NormalizedRelayUrl>
    completionPromise: Promise<number>

    CONSTRUCTOR(targetRelayCount: number):
        this.targetCount = targetRelayCount
        this.seenRelays = new Set()
        this.completionPromise = new Promise()

    FUNCTION notifyEose(relay: NormalizedRelayUrl):
        IF seenRelays.add(relay):  // Returns true if newly added
            IF seenRelays.size >= targetCount:
                completionPromise.resolve(seenRelays.size)

    ASYNC FUNCTION awaitAll(timeoutMs: number) -> number:
        result = await Promise.race([
            completionPromise,
            sleep(timeoutMs).then(() => seenRelays.size)
        ])
        RETURN result
```

---

## 8. Reference Discovery and Fetching

### 8.1 Reference Types

Events contain references to other events that should be fetched:

| Reference Type | Tag | Example |
|---------------|-----|---------|
| Reply parent | `e` with `reply` marker | Thread parent note |
| Root | `e` with `root` marker | Thread root note |
| Quote | `q` tag or unmarked `e` | Quoted/embedded note |
| Reposted event | First `e` tag in kind 6/16 | Original reposted content |
| Mentioned event | `e` tag | Any referenced note |
| Addressable reference | `a` tag | kind:pubkey:d-tag |

### 8.2 Reference Extraction Algorithm

```
FUNCTION extractReferences(notes: List<Note>) -> ReferenceSet:

    result = ReferenceSet(
        eventIds = new Set<HexKey>(),
        addresses = new Set<AddressPointer>()
    )

    FOR EACH note IN notes:
        event = note.event
        IF event IS NULL:
            CONTINUE

        // 1. Extract reposted event IDs (kind 6, 16)
        IF event.kind == 6 OR event.kind == 16:
            repostedNote = note.replyTo?.last()
            IF repostedNote IS NOT NULL AND repostedNote.event IS NULL:
                result.eventIds.add(repostedNote.idHex)

        // 2. Extract quoted notes via e-tags
        FOR EACH tag IN event.tags:
            IF tag[0] == "e" AND tag.length >= 2:
                eventId = tag[1]
                IF isValidHexKey(eventId):
                    result.eventIds.add(eventId)

            IF tag[0] == "q" AND tag.length >= 2:
                eventId = tag[1]
                IF isValidHexKey(eventId):
                    result.eventIds.add(eventId)

            IF tag[0] == "a" AND tag.length >= 2:
                address = parseAddressPointer(tag[1])
                IF address IS NOT NULL:
                    result.addresses.add(address)

    RETURN result
```

### 8.3 Relay Selection for Missing Events

Finding where to fetch a missing event requires multiple heuristics:

```
FUNCTION potentialRelaysToFindEvent(note: Note, cache: Cache) -> Set<NormalizedRelayUrl>:

    relays = new Set<NormalizedRelayUrl>()

    // 1. Relay hints stored when reference was seen
    relays.addAll(cache.relayHints.getHintsForEvent(note.idHex))

    // 2. Author's outbox relays (if author is known)
    IF note.author IS NOT NULL:
        authorOutbox = resolveOutboxRelays(note.author.pubkey, cache)
        relays.addAll(authorOutbox)

    // 3. Channel relays (for channel messages)
    channel = cache.getChannelForNote(note)
    IF channel IS NOT NULL:
        relays.addAll(channel.relays)

    // 4. Parent note's relays and author's inbox
    FOR EACH parent IN note.replyTo:
        relays.addAll(parent.seenOnRelays)

        channel = cache.getChannelForNote(parent)
        IF channel IS NOT NULL:
            relays.addAll(channel.relays)

        IF parent.author IS NOT NULL:
            relays.addAll(resolveInboxRelays(parent.author.pubkey, cache))

    // 5. Child note's relays (replies that reference this)
    FOR EACH child IN note.replies:
        relays.addAll(child.seenOnRelays)

        IF child.author IS NOT NULL:
            relays.addAll(resolveOutboxRelays(child.author.pubkey, cache))

    // 6. Reaction/boost author relays
    FOR EACH reaction IN note.reactions:
        relays.addAll(reaction.seenOnRelays)
        IF reaction.author IS NOT NULL:
            relays.addAll(resolveOutboxRelays(reaction.author.pubkey, cache))

    // 7. Gatherer relays (notes that cite this one)
    FOR EACH gatherer IN note.inGatherers:
        IF gatherer IS Note:
            relays.addAll(gatherer.seenOnRelays)
            IF gatherer.author IS NOT NULL:
                relays.addAll(resolveOutboxRelays(gatherer.author.pubkey, cache))
                relays.addAll(resolveInboxRelays(gatherer.author.pubkey, cache))

            // Also check pubkeys mentioned in the gatherer
            FOR EACH mentionedPubkey IN gatherer.event.linkedPubKeys():
                relays.addAll(resolveOutboxRelays(mentionedPubkey, cache))
                relays.addAll(resolveInboxRelays(mentionedPubkey, cache))

    RETURN relays
```

### 8.4 Building Reference Fetch Filters

```
FUNCTION buildReferenceFetchFilters(
    references: ReferenceSet,
    cache: Cache,
    defaultRelays: Set<NormalizedRelayUrl>
) -> List<RelayBasedFilter>:

    // Group event IDs by relay
    eventsPerRelay = new Map<NormalizedRelayUrl, Set<HexKey>>()

    FOR EACH eventId IN references.eventIds:
        // Skip if already loaded
        note = cache.getNote(eventId)
        IF note IS NOT NULL AND note.event IS NOT NULL:
            CONTINUE

        // Find potential relays
        relays = potentialRelaysToFindEvent(note, cache)
        IF relays.isEmpty():
            relays = defaultRelays

        FOR EACH relay IN relays:
            IF NOT eventsPerRelay.has(relay):
                eventsPerRelay.set(relay, new Set())
            eventsPerRelay.get(relay).add(eventId)

    // Build filters
    filters = []
    FOR EACH (relay, eventIds) IN eventsPerRelay:
        IF eventIds.size > 0:
            filters.push(RelayBasedFilter(
                relay = relay,
                filter = Filter(ids = eventIds.toSortedList())
            ))

    RETURN filters
```

---

## 9. Priority Queue System

### 9.1 Queue Structure

The priority queue ensures metadata loads before secondary content:

```typescript
interface PrioritizedSubscriptionQueue {
  queues: Map<SubscriptionPriority, QueuedFilter[]>;
  processing: boolean;

  enqueue(priority: SubscriptionPriority, filter: Filter, tag: string): void;
  clear(): void;
  start(executor: (filter: Filter) => Promise<void>): void;
}
```

### 9.2 Priority Levels

| Priority | Level | Use Case | Typical Timeout |
|----------|-------|----------|-----------------|
| METADATA | 1 | Author profiles (kind 0), referenced notes | 5000ms |
| REACTIONS | 2 | Likes, zaps, reposts | 3000ms |
| BACKGROUND | 3 | WoT calculations, prefetch | 10000ms |

### 9.3 Queue Processing Algorithm

```
CLASS PrioritizedSubscriptionQueue:

    queues: Map<SubscriptionPriority, List<QueuedFilter>>
    processing: boolean = false
    executor: (Filter) -> Promise<void>

    FUNCTION enqueue(priority: SubscriptionPriority, filter: Filter, tag: string):
        IF NOT queues.has(priority):
            queues.set(priority, [])

        queues.get(priority).push(QueuedFilter(
            priority = priority,
            filter = filter,
            tag = tag,
            enqueuedAt = currentTime()
        ))

        IF NOT processing:
            processNext()

    ASYNC FUNCTION processNext():
        processing = true

        WHILE hasItems():
            // Process highest priority first
            FOR priority IN [METADATA, REACTIONS, BACKGROUND]:
                queue = queues.get(priority)
                IF queue IS NOT NULL AND queue.length > 0:
                    item = queue.shift()

                    TRY:
                        await executor(item.filter)
                    CATCH error:
                        log("Filter execution failed", item.tag, error)

                    BREAK  // Re-check priorities after each item

        processing = false

    FUNCTION clear():
        FOR EACH queue IN queues.values():
            queue.clear()
```

### 9.4 Deduplication

Track queued items to avoid duplicate requests:

```
CLASS FeedMetadataCoordinator:

    queuedPubkeys: Set<HexKey>      // Authors whose metadata was requested
    queuedNoteIds: Set<HexKey>      // Notes whose reactions were requested
    queuedBoostedIds: Set<HexKey>   // Referenced notes that were requested
    inFlightBatched: Set<HexKey>    // Currently in-flight batched requests

    FUNCTION loadMetadataForNotes(notes: List<Note>):

        // 1. Extract referenced notes (reposts + quotes)
        repostBoostedIds = notes
            .filter(n => n.event.kind IN [6, 16])
            .map(n => n.replyTo?.last())
            .filter(n => n IS NOT NULL AND n.event IS NULL)
            .map(n => n.idHex)

        quotedNoteIds = notes
            .flatMap(n => n.event?.tags ?? [])
            .filter(tag => tag[0] == "e")
            .map(tag => tag[1])

        allReferencedIds = (repostBoostedIds + quotedNoteIds)
            .filter(id => id NOT IN queuedBoostedIds)
            .distinct()

        IF allReferencedIds.isNotEmpty():
            queuedBoostedIds.addAll(allReferencedIds)
            priorityQueue.enqueue(
                METADATA,
                Filter(ids = allReferencedIds),
                "feed-referenced-notes"
            )

        // 2. Queue author metadata
        authors = notes
            .map(n => n.author?.pubkey)
            .filter(p => p IS NOT NULL AND p NOT IN queuedPubkeys)
            .distinct()

        IF authors.isNotEmpty():
            queuedPubkeys.addAll(authors)
            priorityQueue.enqueue(
                METADATA,
                Filter(kinds = [0], authors = authors, limit = authors.size),
                "feed-metadata"
            )

        // 3. Queue reactions (lower priority)
        noteIds = notes
            .map(n => n.idHex)
            .filter(id => id NOT IN queuedNoteIds)
            .distinct()

        IF noteIds.isNotEmpty():
            queuedNoteIds.addAll(noteIds)
            priorityQueue.enqueue(
                REACTIONS,
                Filter(kinds = [7], tags = {"e": noteIds}),
                "feed-reactions"
            )
```

---

## 10. Relay Hint System

### 10.1 Hint Storage

Relay hints are suggestions about where to find events/users:

```typescript
interface RelayHintStore {
  // Event ID -> Set of relays where this event was seen or hinted
  eventHints: Map<HexKey, Set<NormalizedRelayUrl>>;

  // Pubkey -> Set of relays where this user's events were seen
  pubkeyHints: Map<HexKey, Set<NormalizedRelayUrl>>;

  addEventHint(eventId: HexKey, relay: NormalizedRelayUrl): void;
  addPubkeyHint(pubkey: HexKey, relay: NormalizedRelayUrl): void;

  getHintsForEvent(eventId: HexKey): Set<NormalizedRelayUrl>;
  getHintsForPubkey(pubkey: HexKey): Set<NormalizedRelayUrl>;
}
```

### 10.2 Hint Collection

Hints are collected from multiple sources:

```
FUNCTION collectRelayHints(event: Event, sourceRelay: NormalizedRelayUrl, hintStore: RelayHintStore):

    // 1. Record where this event was seen
    hintStore.addEventHint(event.id, sourceRelay)
    hintStore.addPubkeyHint(event.pubkey, sourceRelay)

    // 2. Extract hints from tags
    FOR EACH tag IN event.tags:

        // e-tag with relay hint: ["e", "<id>", "<relay-url>", ...]
        IF tag[0] == "e" AND tag.length >= 3:
            eventId = tag[1]
            relayHint = normalizeRelayUrl(tag[2])
            IF relayHint IS NOT NULL:
                hintStore.addEventHint(eventId, relayHint)

        // p-tag with relay hint: ["p", "<pubkey>", "<relay-url>", ...]
        IF tag[0] == "p" AND tag.length >= 3:
            pubkey = tag[1]
            relayHint = normalizeRelayUrl(tag[2])
            IF relayHint IS NOT NULL:
                hintStore.addPubkeyHint(pubkey, relayHint)

        // a-tag with relay hint: ["a", "<kind:pubkey:d>", "<relay-url>"]
        IF tag[0] == "a" AND tag.length >= 3:
            address = parseAddressPointer(tag[1])
            relayHint = normalizeRelayUrl(tag[2])
            IF address IS NOT NULL AND relayHint IS NOT NULL:
                hintStore.addPubkeyHint(address.pubkey, relayHint)
```

### 10.3 Hint Expiration

Hints should expire to avoid stale relay information:

```
CONST HINT_TTL_MS = 7 * 24 * 60 * 60 * 1000  // 7 days

CLASS TimedRelayHintStore:

    eventHints: Map<HexKey, Map<NormalizedRelayUrl, Timestamp>>

    FUNCTION addEventHint(eventId: HexKey, relay: NormalizedRelayUrl):
        IF NOT eventHints.has(eventId):
            eventHints.set(eventId, new Map())
        eventHints.get(eventId).set(relay, currentTime())

    FUNCTION getHintsForEvent(eventId: HexKey) -> Set<NormalizedRelayUrl>:
        hints = eventHints.get(eventId)
        IF hints IS NULL:
            RETURN emptySet()

        now = currentTime()
        validHints = new Set()

        FOR EACH (relay, timestamp) IN hints:
            IF now - timestamp < HINT_TTL_MS:
                validHints.add(relay)
            ELSE:
                hints.delete(relay)  // Cleanup expired

        RETURN validHints
```

---

## 11. Implementation Pseudocode

### 11.1 Complete Home Feed Subscription Flow

```
CLASS HomeFeedSubscriptionManager:

    client: NostrClient
    cache: Cache
    eoseTracker: EoseTracker
    metadataCoordinator: FeedMetadataCoordinator
    activeSubscription: SubscriptionState?

    FUNCTION start(account: Account):

        // 1. Get initial follow list
        follows = account.followList.getCurrentValue()

        // 2. Build authors-per-relay mapping
        authorsPerRelay = buildAuthorsPerRelay(follows.authors, cache)

        // 3. Create subscription
        subId = generateSubscriptionId("home")

        filtersPerRelay = new Map()
        FOR EACH (relay, authors) IN authorsPerRelay:
            sinceNew = eoseTracker.getSince(account.pubkey, "home", relay)
            sinceReply = eoseTracker.getSince(account.pubkey, "home-replies", relay)

            filters = generateHomeFilters(relay, authors, sinceNew, sinceReply)
            filtersPerRelay.set(relay, filters)

        // 4. Create listener
        listener = SubscriptionListener(

            onEvent = (event, relay, isLive) => {
                // Store in cache
                cache.consume(event, relay)

                // Update EOSE cursor on live events
                IF isLive:
                    eoseTracker.recordEose(account.pubkey, "home", relay, currentTime())

                // Queue metadata loading
                note = cache.getNote(event.id)
                IF note IS NOT NULL:
                    metadataCoordinator.loadMetadataForNotes([note])
            },

            onEose = (relay) => {
                eoseTracker.recordEose(account.pubkey, "home", relay, currentTime())
            }
        )

        // 5. Subscribe
        activeSubscription = client.subscribe(subId, filtersPerRelay, listener)

        // 6. Setup reactive invalidation
        setupReactiveInvalidation(account)

    FUNCTION setupReactiveInvalidation(account: Account):

        // Watch follow list
        account.followList.observe()
            .debounce(1000ms)
            .onEach {
                invalidateFilters()
            }

        // Watch feed type toggles
        account.settings.enabledHomeFeedTypes.observe()
            .skip(1)
            .onEach {
                invalidateFilters()
            }

    FUNCTION invalidateFilters():
        IF activeSubscription IS NULL:
            RETURN

        // Rebuild with current state
        follows = account.followList.getCurrentValue()
        authorsPerRelay = buildAuthorsPerRelay(follows.authors, cache)

        newFilters = new Map()
        FOR EACH (relay, authors) IN authorsPerRelay:
            sinceNew = eoseTracker.getSince(account.pubkey, "home", relay)
            filters = generateHomeFilters(relay, authors, sinceNew, null)
            newFilters.set(relay, filters)

        // Apply filter changes
        FOR EACH relay IN (activeSubscription.filters.keys() UNION newFilters.keys()):
            oldFilters = activeSubscription.filters.get(relay)
            newRelayFilters = newFilters.get(relay)

            IF needsResendRequest(oldFilters, newRelayFilters):
                IF newRelayFilters IS NULL OR newRelayFilters.isEmpty():
                    client.closeSubscriptionForRelay(activeSubscription.subId, relay)
                ELSE:
                    client.updateSubscriptionFilters(activeSubscription.subId, relay, newRelayFilters)

        activeSubscription.filters = newFilters

    FUNCTION stop():
        IF activeSubscription IS NOT NULL:
            client.unsubscribe(activeSubscription.subId)
            activeSubscription = null
```

### 11.2 Reference Loading Flow

```
FUNCTION loadReferencesForVisibleNotes(notes: List<Note>):

    // 1. Extract all references
    references = extractReferences(notes)

    // 2. Filter to unloaded references
    missingEventIds = references.eventIds
        .filter(id => {
            note = cache.getNote(id)
            RETURN note IS NULL OR note.event IS NULL
        })

    IF missingEventIds.isEmpty():
        RETURN

    // 3. Build per-relay filters
    filters = buildReferenceFetchFilters(
        ReferenceSet(eventIds = missingEventIds),
        cache,
        account.defaultRelays
    )

    // 4. Execute via priority queue
    FOR EACH filter IN filters:
        metadataCoordinator.priorityQueue.enqueue(
            METADATA,
            filter.filter,
            "referenced-notes"
        )
```

---

## 12. Performance Considerations

### 12.1 Subscription Count Limits

Most relays limit concurrent subscriptions per connection (typically 10-20):

```
CONST MAX_SUBSCRIPTIONS_PER_RELAY = 10

FUNCTION canCreateSubscription(relay: NormalizedRelayUrl) -> boolean:
    activeCount = countActiveSubscriptions(relay)
    RETURN activeCount < MAX_SUBSCRIPTIONS_PER_RELAY
```

### 12.2 Filter Size Limits

Relays may reject filters with too many authors/IDs:

```
CONST MAX_AUTHORS_PER_FILTER = 1000
CONST MAX_IDS_PER_FILTER = 500

FUNCTION chunkFilter(filter: Filter) -> List<Filter>:

    IF filter.authors IS NOT NULL AND filter.authors.length > MAX_AUTHORS_PER_FILTER:
        RETURN filter.authors
            .chunked(MAX_AUTHORS_PER_FILTER)
            .map(chunk => filter.copy(authors = chunk))

    IF filter.ids IS NOT NULL AND filter.ids.length > MAX_IDS_PER_FILTER:
        RETURN filter.ids
            .chunked(MAX_IDS_PER_FILTER)
            .map(chunk => filter.copy(ids = chunk))

    RETURN [filter]
```

### 12.3 Debouncing and Sampling

Avoid excessive subscription updates:

```
// Follow list changes: 1 second debounce
followListFlow.debounce(1000ms)

// Relay list changes: 1 second sample
relayListFlow.sample(1000ms)

// Feed cursor advancement: 5 second sample
feedLastNoteTimestamp.sample(5000ms)
```

### 12.4 Connection Pooling

Reuse WebSocket connections across subscriptions:

```
CLASS RelayPool:

    connections: Map<NormalizedRelayUrl, WebSocket>
    pendingSubscriptions: Map<NormalizedRelayUrl, List<PendingSubscription>>

    FUNCTION getOrCreateConnection(relay: NormalizedRelayUrl) -> WebSocket:
        IF connections.has(relay):
            conn = connections.get(relay)
            IF conn.isOpen():
                RETURN conn

        conn = createWebSocket(relay)
        connections.set(relay, conn)

        conn.onOpen = () => {
            // Send pending subscriptions
            pending = pendingSubscriptions.get(relay) ?? []
            FOR EACH sub IN pending:
                sendREQ(conn, sub.subId, sub.filters)
            pendingSubscriptions.delete(relay)
        }

        RETURN conn
```

---

## 13. Error Handling

### 13.1 Relay Connection Failures

```
FUNCTION handleRelayConnectionFailure(relay: NormalizedRelayUrl, error: Error):

    // 1. Log the failure
    log("Relay connection failed", relay, error)

    // 2. Mark relay as temporarily unavailable
    relayStatus.markUnavailable(relay, duration = 30_SECONDS)

    // 3. Reschedule pending subscriptions to other relays
    FOR EACH sub IN getSubscriptionsForRelay(relay):
        // Find alternative relays for the authors
        FOR EACH author IN sub.authors:
            altRelays = resolveOutboxRelays(author, cache)
                .filter(r => r != relay AND relayStatus.isAvailable(r))

            IF altRelays.isNotEmpty():
                redistributeAuthor(sub, author, altRelays.first())
```

### 13.2 EOSE Timeout

If EOSE doesn't arrive within a reasonable time:

```
CONST EOSE_TIMEOUT_MS = 30_000

FUNCTION handleEoseTimeout(subId: string, relay: NormalizedRelayUrl):

    // 1. Log warning
    log("EOSE timeout", subId, relay)

    // 2. Mark subscription as "live" anyway to receive new events
    subscriptionState.markAsLive(relay)

    // 3. Don't update EOSE cursor (will retry historical on next subscription)
```

### 13.3 Filter Rejection

```
FUNCTION handleFilterRejected(relay: NormalizedRelayUrl, filter: Filter, reason: string):

    IF reason.contains("too many authors"):
        // Chunk and retry
        chunks = chunkFilter(filter)
        FOR EACH chunk IN chunks:
            retrySubscription(relay, chunk)

    ELSE IF reason.contains("rate limit"):
        // Backoff and retry
        scheduleRetry(relay, filter, delay = 5_SECONDS)

    ELSE:
        // Log and skip
        log("Filter rejected", relay, filter, reason)
```

### 13.4 Missing Author NIP-65

When an author has no kind 10002:

```
FUNCTION handleMissingNip65(author: HexKey):

    // 1. Try to fetch kind 10002 from index relays
    filters = [Filter(kinds = [10002], authors = [author], limit = 1)]

    FOR EACH indexRelay IN INDEX_RELAYS:
        result = await fetchWithTimeout(indexRelay, filters, timeout = 5000ms)
        IF result IS NOT NULL:
            cache.consume(result)
            RETURN

    // 2. Fall back to relay hints
    hints = cache.relayHints.getHintsForPubkey(author)
    IF hints.isNotEmpty():
        RETURN  // Will use hints in outbox resolution

    // 3. Final fallback: use index relays as outbox
    // (handled in resolveOutboxRelays)
```

---

## Appendix A: Constants

```typescript
// Index relays for discovery
const INDEX_RELAYS = [
  "wss://purplepag.es",
  "wss://user.kindpag.es",
  "wss://relay.nos.social",
];

// Default event finder relays (fallback)
const EVENT_FINDER_RELAYS = [
  "wss://relay.damus.io",
  "wss://relay.nostr.band",
  "wss://nos.lol",
];

// Blocked outbox relays
const BLOCKED_OUTBOX_RELAYS = [
  "wss://feeds.nostr.band",
  "wss://filter.nostr.wine",
  "wss://nwc.primal.net",
  "wss://relay.getalby.com",
];

// Limits
const MAX_AUTHORS_PER_FILTER = 1000;
const MAX_IDS_PER_FILTER = 500;
const MAX_SUBSCRIPTIONS_PER_RELAY = 10;
const DEFAULT_LIMIT_MULTIPLIER = 10;
const MAX_PRIMARY_THREAD_LIMIT = 500;
const MAX_SECONDARY_THREAD_LIMIT = 5;

// Timeouts
const EOSE_TIMEOUT_MS = 30000;
const BATCHED_METADATA_TIMEOUT_MS = 5000;
const REFERENCE_FETCH_TIMEOUT_MS = 10000;

// Debounce/Sample intervals
const FOLLOW_LIST_DEBOUNCE_MS = 1000;
const RELAY_LIST_SAMPLE_MS = 1000;
const FEED_CURSOR_SAMPLE_MS = 5000;
```

---

## Appendix B: Event Kind Reference

| Kind | Name | Category |
|------|------|----------|
| 0 | Metadata | Profile |
| 1 | TextNote | Thread |
| 3 | ContactList | Follow |
| 6 | Repost | Thread |
| 7 | Reaction | Interaction |
| 16 | GenericRepost | Thread |
| 20 | Picture | Thread |
| 21 | Video | Thread |
| 1018 | Poll | Thread |
| 1111 | Comment | Conversation |
| 1311 | LiveActivitiesChat | Conversation |
| 6969 | ZapPoll | Thread |
| 9802 | Highlight | Thread |
| 10002 | RelayList | NIP-65 |
| 30023 | LongTextNote | Thread |
| 30311 | LiveActivities | Conversation |
| 30402 | Classifieds | Thread |
| 30818 | WikiNote | Thread |

---

---

## 14. Outbox Dispatcher — Multi-Phase Metadata Fetch

The Outbox Dispatcher is a specialized component for fetching kind-0 (profile metadata) and kind-3 (contact list) events using the NIP-65 outbox model with a three-phase approach.

### 14.1 Purpose

When following a large number of users, the client needs their:
- **Kind 0 (Metadata)**: Display names, avatars, about text
- **Kind 3 (Contact List)**: Who they follow (for WoT calculations)

Rather than asking all relays for all users, the dispatcher:
1. Discovers each user's write relays (kind 10002)
2. Fetches metadata from each user's outbox relays specifically
3. Falls back to index relays for users without NIP-65 data

### 14.2 Three-Phase Pipeline

```
┌─────────────────────────────────────────────────────────────────────┐
│                         PHASE 1: DISCOVERY                          │
│  Ask index relays for kind-10002 (relay lists) of all authors      │
│  Merge with already-cached 10002s from local storage               │
└─────────────────────────────────────────────────────────────────────┘
                                  │
                                  ▼
┌─────────────────────────────────────────────────────────────────────┐
│                      PHASE 2: OUTBOX FETCH                          │
│  For authors WITH 10002:                                            │
│  - Run RelayListRecommendationProcessor to get minimal relay set    │
│  - Subscribe per-relay with that relay's authors for kind-0/kind-3 │
└─────────────────────────────────────────────────────────────────────┘
                                  │
                                  ▼
┌─────────────────────────────────────────────────────────────────────┐
│                      PHASE 3: FALLBACK                              │
│  For authors WITHOUT 10002:                                         │
│  - Use index relays as fallback                                     │
│  - Same filter pattern but broadcast to discovery relays           │
└─────────────────────────────────────────────────────────────────────┘
```

### 14.3 Dispatcher State

```typescript
interface OutboxDispatcher {
  // Session deduplication - authors already fetched successfully
  kind3Succeeded: Set<HexKey>;
  kind0Succeeded: Set<HexKey>;

  // In-flight tracking - prevents rapid re-fire
  kind3InFlight: Set<HexKey>;
  kind0InFlight: Set<HexKey>;

  // Configuration
  perRelayTimeoutMs: number;   // Default: 4000ms
  overallTimeoutMs: number;    // Default: 20000ms
  maxOutboxRelaysPerAuthor: number;  // Default: 5
}

interface DispatcherResult {
  authorsRequested: number;
  kind10002Received: number;  // NIP-65 relay lists discovered
  kind3Received: number;      // Contact lists fetched
  kind0Received: number;      // Profiles fetched
  outboxCoveredAuthors: number;  // Authors with working outbox
  fallbackAuthors: number;    // Authors using index relay fallback
}
```

### 14.4 Phase 1: Discovery Algorithm

```
ASYNC FUNCTION runPhase1(
    pubkeys: Set<HexKey>,
    indexRelays: Set<NormalizedRelayUrl>
) -> Map<HexKey, List<(AdvertisedRelayListEvent, Relay)>>:

    // Build chunked filters (relays cap authors per filter)
    filters = pubkeys.chunked(100).map { chunk =>
        Filter(
            kinds = [10002],
            authors = chunk,
            limit = chunk.size
        )
    }

    // Subscribe to all index relays in parallel
    filterMap = indexRelays.associateWith { filters }

    received = Map<HexKey, List<(Event, Relay)>>()
    gate = BatchEoseGate(target = indexRelays.size)

    listener = SubscriptionListener(
        onEvent = (event, relay) => {
            IF event.kind == 10002 AND event.pubkey IN pubkeys:
                received.getOrPut(event.pubkey, []).add((event, relay))
        },
        onEose = (relay) => gate.notifyEose(relay)
    )

    subId = generateSubId()
    client.subscribe(subId, filterMap, listener)

    // Wait for all relays or timeout
    eosedCount = gate.awaitAll(perRelayTimeoutMs)
    client.unsubscribe(subId)

    RETURN received
```

### 14.5 Phase 2: Per-Outbox Fetch Algorithm

```
ASYNC FUNCTION runPhase2(
    outboxMap: Map<HexKey, Set<NormalizedRelayUrl>>,
    newForKind3: Set<HexKey>,
    newForKind0: Set<HexKey>
):

    // Get minimal relay set that covers all authors
    recommendations = RelayListRecommendationProcessor.reliableRelaySetFor(outboxMap)

    // Build per-relay filter map
    phase2FilterMap = Map<Relay, List<Filter>>()

    FOR EACH rec IN recommendations:
        // Intersect with what we actually need
        authorsForThisRelay = rec.users.intersect(newForKind3 + newForKind0)

        IF authorsForThisRelay.isEmpty():
            CONTINUE

        // Determine which kinds to fetch for this relay's authors
        kinds = []
        IF authorsForThisRelay.any { it IN newForKind0 }:
            kinds.add(0)  // Metadata
        IF authorsForThisRelay.any { it IN newForKind3 }:
            kinds.add(3)  // Contact list

        IF kinds.isEmpty():
            CONTINUE

        // Chunk authors (relay caps)
        filters = authorsForThisRelay.chunked(100).map { chunk =>
            Filter(
                kinds = kinds,
                authors = chunk,
                limit = chunk.size * kinds.size
            )
        }

        phase2FilterMap.set(rec.relay, filters)

    // Subscribe and wait
    runPhaseSubscription(phase2FilterMap)
```

### 14.6 Phase 3: Fallback Algorithm

```
ASYNC FUNCTION runPhase3(
    fallbackAuthors: Set<HexKey>,
    indexRelays: Set<NormalizedRelayUrl>,
    newForKind3: Set<HexKey>,
    newForKind0: Set<HexKey>
):

    IF fallbackAuthors.isEmpty():
        RETURN

    // Determine which kinds to fetch
    kinds = []
    IF fallbackAuthors.any { it IN newForKind0 }:
        kinds.add(0)
    IF fallbackAuthors.any { it IN newForKind3 }:
        kinds.add(3)

    IF kinds.isEmpty():
        RETURN

    // Build filters
    filters = fallbackAuthors.chunked(100).map { chunk =>
        Filter(
            kinds = kinds,
            authors = chunk,
            limit = chunk.size * kinds.size
        )
    }

    // Broadcast to all index relays
    filterMap = indexRelays.associateWith { filters }

    runPhaseSubscription(filterMap)
```

### 14.7 Entry Points

```
// Fetch kind-3 only (for WoT calculations)
dispatcher.fetchKind3Only(authors: Set<HexKey>) -> Result

// Fetch both kind-0 and kind-3 (for follow list display)
dispatcher.fetchKind0And3(authors: Set<HexKey>) -> Result

// Fetch kind-0 only (for profile preloading)
dispatcher.fetchKind0Only(authors: Set<HexKey>) -> Result

// Clear dedup state (on account switch)
dispatcher.clear()
```

---

## 15. Relay Recommendation Algorithm

The relay recommendation algorithm solves the "set cover" problem: given a set of authors and their respective write relays, find the minimum number of relay connections needed to cover all authors.

### 15.1 Problem Statement

```
Input:
  - Map<Author, Set<Relay>> — each author's declared write relays

Output:
  - Set<RelayRecommendation> — minimal relay set where:
    - Every author is covered by at least 1 relay (required)
    - Every author is covered by at least 2 relays (preferred, for redundancy)
```

### 15.2 Greedy Set Cover Algorithm

```
FUNCTION reliableRelaySetFor(
    usersAndRelays: Map<HexKey, Set<NormalizedRelayUrl>>,
    relaysToIgnore: Set<NormalizedRelayUrl> = emptySet()
) -> Set<RelayRecommendation>:

    selected = relaysToIgnore.toMutableSet()
    result = Set<RelayRecommendation>()

    // Users not yet covered by selected relays
    uncovered = usersAndRelays.filter { (user, relays) =>
        relays.none { it IN selected }
    }.toMutableMap()

    // ROUND 1: Ensure every user has at least 1 relay
    WHILE uncovered.isNotEmpty():

        // Transpose: Map<Relay, Set<Users>>
        popularity = transpose(uncovered, ignore = selected)

        IF popularity.isEmpty():
            BREAK  // Some users have no valid relay options

        // Greedy: pick the relay covering the most uncovered users
        mostPopular = popularity.maxBy { it.value.size }

        selected.add(mostPopular.key)
        result.add(RelayRecommendation(
            relay = mostPopular.key,
            requiredToNotMissEvents = true,  // First-round relay
            users = mostPopular.value
        ))

        // Remove now-covered users
        mostPopular.value.forEach { uncovered.remove(it) }

    // ROUND 2: Ensure every user has at least 2 relays (redundancy)
    needsSecondRelay = usersAndRelays.filter { (user, relays) =>
        relays.count { it IN selected } < 2
    }.toMutableMap()

    WHILE needsSecondRelay.isNotEmpty():

        popularity = transpose(needsSecondRelay, ignore = selected)

        IF popularity.isEmpty():
            BREAK

        mostPopular = popularity.maxBy { it.value.size }

        selected.add(mostPopular.key)
        result.add(RelayRecommendation(
            relay = mostPopular.key,
            requiredToNotMissEvents = false,  // Redundancy relay
            users = mostPopular.value
        ))

        mostPopular.value.forEach { needsSecondRelay.remove(it) }

    RETURN result
```

### 15.3 Transpose Helper

```
FUNCTION transpose(
    userList: Map<HexKey, Set<NormalizedRelayUrl>>,
    ignore: Set<NormalizedRelayUrl>
) -> Map<NormalizedRelayUrl, Set<HexKey>>:

    result = Map<Relay, Set<HexKey>>()

    FOR EACH (user, relays) IN userList:
        FOR EACH relay IN relays:
            IF relay NOT IN ignore:
                result.getOrPut(relay, Set()).add(user)

    RETURN result
```

### 15.4 Relay Filtering

Before processing, filter out invalid relays:

```
FUNCTION filterValidRelays(
    userList: Map<HexKey, Set<NormalizedRelayUrl>>,
    hasOnionConnection: boolean
) -> Map<HexKey, Set<NormalizedRelayUrl>>:

    RETURN userList.mapValues { (user, relays) =>
        relays.filter { relay =>
            // Exclude localhost
            NOT relay.isLocalHost() AND
            // Exclude onion unless Tor is available
            (hasOnionConnection OR NOT relay.isOnion())
        }
    }
```

### 15.5 Result Structure

```typescript
interface RelayRecommendation {
  relay: NormalizedRelayUrl;
  // True if this relay is essential (first round)
  // False if this relay is for redundancy (second round)
  requiredToNotMissEvents: boolean;
  // The users this relay covers
  users: Set<HexKey>;
}
```

---

## 16. Thread Assembly

Thread assembly reconstructs the full conversation tree from a set of notes, handling both upward traversal (to find the root) and downward traversal (to find all replies).

### 16.1 Thread Structure

```typescript
interface ThreadInfo {
  root: Note;                    // The thread root (may be the note itself)
  allNotes: ImmutableSet<Note>;  // All notes in the thread
}
```

### 16.2 Root Search Algorithm

Finding the root of a thread requires traversing `replyTo` references upward:

```
FUNCTION searchRoot(
    note: Note,
    visited: MutableSet<Note> = Set()
) -> Note?:

    // Base case: no parents = this is root
    IF note.replyTo IS NULL OR note.replyTo.isEmpty():
        RETURN note

    event = note.event

    // Reposts are their own root
    IF event.kind == 6 OR event.kind == 16:
        RETURN note

    // Reactions/zaps anchor their own thread (don't traverse into target)
    IF event.anchorsItsOwnThread():
        RETURN note

    visited.add(note)

    // Check for explicit "root" marker in e-tags (NIP-10)
    markedRoot = event.tags
        .find { tag => tag[0] == "e" AND tag.length > 3 AND tag[3] == "root" }
        ?.get(1)

    IF markedRoot IS NOT NULL:
        rootNote = cache.getNote(markedRoot)
        // Verify the marked root actually has no parents
        IF rootNote?.replyTo?.isEmpty() == true:
            RETURN cache.getOrCreateNote(markedRoot)

    // Check if any parent has no replyTo (is a root)
    directRoot = note.replyTo.find { it.replyTo?.isEmpty() == true }
    IF directRoot IS NOT NULL:
        RETURN directRoot

    // Recursive: search parents
    FOR EACH parent IN note.replyTo:
        IF parent NOT IN visited:
            found = searchRoot(parent, visited)
            IF found IS NOT NULL:
                RETURN found

    RETURN NULL
```

### 16.3 Thread Loading

```
FUNCTION findThreadFor(noteId: string) -> ThreadInfo?:

    note = cache.getOrCreateNote(noteId)
    IF note IS NULL:
        RETURN NULL

    IF note.event IS NULL:
        // Event not loaded yet - return minimal thread
        RETURN ThreadInfo(root = note, allNotes = Set(note))

    thread = OnlyLatestVersionSet()  // Dedupes addressable events

    IF note.event.anchorsItsOwnThread():
        // Reaction/zap: only load its own subtree
        loadDown(note, thread)
    ELSE:
        // Normal note: load full thread
        threadRoot = searchRoot(note, thread) OR note

        loadUp(note, thread)         // Traverse to ancestors
        loadDown(threadRoot, thread) // Traverse all descendants

        // Ensure note's direct replies are included
        FOR EACH reply IN note.replies:
            loadDown(reply, thread)

    RETURN ThreadInfo(root = note, allNotes = thread.toImmutableSet())
```

### 16.4 Bidirectional Traversal

```
FUNCTION loadUp(note: Note, thread: MutableSet<Note>):
    IF note IN thread:
        RETURN

    thread.add(note)

    // Stop at thread boundary (reactions/zaps)
    IF NOT note.event.anchorsItsOwnThread():
        FOR EACH parent IN (note.replyTo OR []):
            loadUp(parent, thread)


FUNCTION loadDown(note: Note, thread: MutableSet<Note>):
    IF note IN thread:
        RETURN

    thread.add(note)

    FOR EACH reply IN note.replies:
        loadDown(reply, thread)
```

### 16.5 Addressable Event Deduplication

For addressable events (kind 30000+), only keep the latest version:

```
CLASS OnlyLatestVersionSet IMPLEMENTS MutableSet<Note>:

    // Address -> createdAt of the version we're keeping
    versionMap: Map<Address, Timestamp>
    innerSet: Set<Note>

    FUNCTION add(note: Note) -> boolean:
        createdAt = note.createdAt()
        address = note.address() OR (note.event AS AddressableEvent)?.address()

        IF address IS NOT NULL AND createdAt IS NOT NULL:
            existing = versionMap.get(address)

            IF existing IS NULL OR createdAt > existing:
                versionMap.set(address, createdAt)
                RETURN innerSet.add(note)
            ELSE:
                RETURN false  // Older version, skip

        RETURN innerSet.add(note)
```

### 16.6 Thread Boundary Events

Certain event types anchor their own thread rather than connecting to a parent thread:

```
FUNCTION anchorsItsOwnThread(event: Event?) -> boolean:
    RETURN event IS ONE OF:
        - ReactionEvent (kind 7)
        - LnZapEvent (kind 9735)
        - NutzapEvent
        - OnchainZapEvent
        - Bolt12ZapEvent
```

These events have `replyTo` pointing at the note they reacted to, but that's a cross-reference, not a thread parent. The reaction's "thread" is itself plus any replies to the reaction.

### 16.7 Filter Construction for Missing Thread Events

```
FUNCTION filterMissingEventsForThread(
    threadInfo: ThreadInfo,
    defaultRelays: Set<NormalizedRelayUrl>
) -> List<RelayBasedFilter>:

    missingPerRelay = Map<Relay, Set<HexKey>>()

    // Check if root is missing
    IF threadInfo.root.event IS NULL:
        relays = potentialRelaysToFindEvent(cache, threadInfo.root)
        IF relays.isEmpty():
            relays = defaultRelays

        FOR EACH relay IN relays:
            missingPerRelay.getOrPut(relay, Set()).add(threadInfo.root.idHex)

    // Check all thread notes
    FOR EACH note IN threadInfo.allNotes:
        IF note.event IS NULL:
            relays = potentialRelaysToFindEvent(cache, note)
            IF relays.isEmpty():
                relays = defaultRelays

            FOR EACH relay IN relays:
                missingPerRelay.getOrPut(relay, Set()).add(note.idHex)

    RETURN filterMissingEvents(missingPerRelay)
```

---

## 17. Wire Protocol Details

### 17.1 REQ Message Format (NIP-01)

```json
["REQ", "<subscription_id>", <filter1>, <filter2>, ...]
```

Example for home feed:
```json
["REQ", "home-abc123",
  {
    "kinds": [1, 6, 16, 20, 30023],
    "authors": ["pubkey1...", "pubkey2...", "pubkey3..."],
    "since": 1704067200,
    "limit": 500
  },
  {
    "kinds": [1111, 1311],
    "authors": ["pubkey1...", "pubkey2...", "pubkey3..."],
    "since": 1704067200,
    "limit": 500
  }
]
```

### 17.2 CLOSE Message Format

```json
["CLOSE", "<subscription_id>"]
```

### 17.3 EVENT Response

```json
["EVENT", "<subscription_id>", <event_object>]
```

### 17.4 EOSE Response

```json
["EOSE", "<subscription_id>"]
```

### 17.5 Subscription ID Generation

```
FUNCTION generateSubscriptionId(prefix: string = "") -> string:
    timestamp = currentTimeMillis()
    random = secureRandom(8)  // 8 random bytes
    RETURN "${prefix}-${timestamp}-${hexEncode(random)}"

// Example: "home-1704067200000-a1b2c3d4e5f6"
```

### 17.6 Per-Relay Filter Mapping

The client sends different filters to different relays based on the outbox model:

```typescript
// Internal representation
type SubscriptionFilters = Map<NormalizedRelayUrl, Filter[]>;

// When subscribing, iterate and send REQ to each relay
for (const [relay, filters] of subscriptionFilters) {
  sendREQ(relay, subId, ...filters);
}
```

### 17.7 Connection State Machine

```
                    ┌──────────────┐
                    │ DISCONNECTED │
                    └──────┬───────┘
                           │ connect()
                           ▼
                    ┌──────────────┐
         timeout    │  CONNECTING  │
        ┌───────────│              │───────────┐
        │           └──────┬───────┘           │
        │                  │ onOpen            │ onError
        ▼                  ▼                   ▼
┌──────────────┐    ┌──────────────┐    ┌──────────────┐
│   BACKOFF    │    │  CONNECTED   │    │    ERROR     │
│              │◄───│              │◄───│              │
└──────┬───────┘    └──────────────┘    └──────────────┘
       │                   │
       │ retry             │ onClose / onError
       └───────────────────┘
```

### 17.8 Subscription Sync on Reconnect

When a relay reconnects, resend all active subscriptions:

```
FUNCTION syncStateOnReconnect(relay: NormalizedRelayUrl):

    FOR EACH (subId, filtersPerRelay) IN activeSubscriptions:
        filters = filtersPerRelay.get(relay)

        IF filters IS NOT NULL AND filters.isNotEmpty():
            sendREQ(relay, subId, ...filters)
```

---

## 18. Index Relays Configuration

### 18.1 Default Index Relays

Index relays are specialized relays that aggregate metadata from many users:

```typescript
const DEFAULT_INDEX_RELAYS = [
  "wss://purplepag.es",      // Purple Pages - metadata aggregator
  "wss://user.kindpag.es",   // Kind Pages - NIP-05 directory
  "wss://relay.nos.social",  // nos.social index
];
```

### 18.2 Event Finder Relays

Fallback relays for finding arbitrary events:

```typescript
const EVENT_FINDER_RELAYS = [
  "wss://relay.damus.io",
  "wss://relay.nostr.band",
  "wss://nos.lol",
  "wss://relay.primal.net",
];
```

### 18.3 Relay Health Checking

```
FUNCTION isRelayHealthy(relay: NormalizedRelayUrl) -> boolean:
    status = relayStatusCache.get(relay)

    IF status IS NULL:
        RETURN true  // Assume healthy if unknown

    IF status.lastError IS NOT NULL:
        timeSinceError = currentTime() - status.lastErrorTime
        IF timeSinceError < RELAY_BACKOFF_DURATION:
            RETURN false

    RETURN status.isConnected OR status.connectionAttempts < MAX_RETRY_ATTEMPTS
```

---

## 19. Cache Integration

### 19.1 Cache Interface

The subscription system interacts with a local cache for:
- Storing received events
- Looking up existing events before fetching
- Storing relay hints

```typescript
interface ICacheProvider {
  // Event storage
  getNote(id: HexKey): Note | null;
  getNoteIfExists(id: HexKey): Note | null;
  checkGetOrCreateNote(id: HexKey): Note | null;

  // User storage
  getUser(pubkey: HexKey): User | null;
  checkGetOrCreateUser(pubkey: HexKey): User | null;

  // Addressable events
  getOrCreateAddressableNote(address: Address): AddressableNote;
  getAddressableNoteIfExists(address: Address): AddressableNote | null;

  // Relay hints
  relayHints: RelayHintStore;

  // Channels
  getAnyChannel(note: Note): Channel | null;
}
```

### 19.2 Event Consumption

```
FUNCTION consumeEvent(event: Event, sourceRelay: NormalizedRelayUrl):

    // 1. Validate event signature
    IF NOT event.isValid():
        RETURN

    // 2. Check if we already have a newer version
    existing = cache.getNote(event.id)
    IF existing?.event IS NOT NULL:
        IF event.createdAt <= existing.event.createdAt:
            RETURN  // Already have this or newer

    // 3. Store in cache
    note = cache.getOrCreateNote(event.id)
    note.loadEvent(event, sourceRelay)

    // 4. Index relay hints from tags
    collectRelayHints(event, sourceRelay, cache.relayHints)

    // 5. Update relationships (replyTo, replies, etc.)
    updateNoteRelationships(note, event)

    // 6. Notify listeners
    notifyEventReceived(event, sourceRelay)
```

### 19.3 Outbox Cache Gateway

Interface between the outbox dispatcher and the cache:

```typescript
interface OutboxCacheGateway {
  // Get cached kind-10002 for an author
  cachedOutbox(pubkey: HexKey): AdvertisedRelayListEvent | null;

  // Called when a new 10002 is discovered
  onOutboxDiscovered(event: AdvertisedRelayListEvent, relay: NormalizedRelayUrl): void;

  // Called when any event is received during outbox fetch
  onDiscoveredEvent(event: Event, relay: NormalizedRelayUrl): void;
}
```

---

## 20. Complete System Integration

### 20.1 Initialization Sequence

```
FUNCTION initializeSubscriptionSystem(account: Account):

    // 1. Create core components
    client = NostrClient()
    cache = LocalCache()
    eoseTracker = EoseTracker()

    // 2. Create outbox dispatcher for metadata
    outboxDispatcher = OutboxDispatcher(
        client = client,
        scope = account.scope,
        indexRelays = () => account.settings.indexRelays,
        gateway = OutboxCacheGateway(cache)
    )

    // 3. Create metadata coordinator for feeds
    metadataCoordinator = FeedMetadataCoordinator(
        client = client,
        scope = account.scope,
        indexRelays = account.settings.indexRelays,
        preloader = MetadataPreloader(outboxDispatcher),
        onEvent = (event, relay) => cache.consume(event, relay)
    )
    metadataCoordinator.start()

    // 4. Create home feed subscription manager
    homeManager = HomeFeedSubscriptionManager(
        client = client,
        cache = cache,
        eoseTracker = eoseTracker,
        metadataCoordinator = metadataCoordinator
    )

    // 5. Start reactive subscriptions
    homeManager.start(account)
```

### 20.2 Event Flow Diagram

```
┌─────────────────────────────────────────────────────────────────────────┐
│                           USER'S FOLLOW LIST                            │
│                         (kind 3 ContactListEvent)                       │
└─────────────────────────────────────┬───────────────────────────────────┘
                                      │
                                      ▼
┌─────────────────────────────────────────────────────────────────────────┐
│                        OUTBOX RELAY LOADER                              │
│  For each followed author:                                              │
│  1. Look up kind 10002 (cached or fetch)                               │
│  2. Extract write relays                                                │
│  3. Group authors by relay                                              │
└─────────────────────────────────────┬───────────────────────────────────┘
                                      │
                                      ▼
┌─────────────────────────────────────────────────────────────────────────┐
│                         FILTER GENERATION                               │
│  For each relay:                                                        │
│  - Build filters with that relay's authors                             │
│  - Apply kinds, since cursor, limits                                   │
│  - Remove disabled feed types                                          │
└─────────────────────────────────────┬───────────────────────────────────┘
                                      │
                                      ▼
┌─────────────────────────────────────────────────────────────────────────┐
│                         NOSTR CLIENT                                    │
│  - Manages relay connections (pool)                                    │
│  - Sends REQ messages per relay                                        │
│  - Receives EVENT/EOSE responses                                       │
└─────────────────────────────────────┬───────────────────────────────────┘
                                      │
                    ┌─────────────────┼─────────────────┐
                    │                 │                 │
                    ▼                 ▼                 ▼
            ┌─────────────┐   ┌─────────────┐   ┌─────────────┐
            │   Relay 1   │   │   Relay 2   │   │   Relay N   │
            └──────┬──────┘   └──────┬──────┘   └──────┬──────┘
                   │                 │                 │
                   └─────────────────┼─────────────────┘
                                     │
                                     ▼
┌─────────────────────────────────────────────────────────────────────────┐
│                         EVENT PROCESSING                                │
│  1. Validate signature                                                 │
│  2. Store in LocalCache                                                │
│  3. Extract relay hints                                                │
│  4. Update note relationships                                          │
└─────────────────────────────────────┬───────────────────────────────────┘
                                      │
                                      ▼
┌─────────────────────────────────────────────────────────────────────────┐
│                    FEED METADATA COORDINATOR                            │
│  For visible notes:                                                    │
│  1. Queue referenced note fetches (METADATA priority)                  │
│  2. Queue author profile fetches (METADATA priority)                   │
│  3. Queue reaction fetches (REACTIONS priority)                        │
└─────────────────────────────────────┬───────────────────────────────────┘
                                      │
                                      ▼
┌─────────────────────────────────────────────────────────────────────────┐
│                      PRIORITY QUEUE EXECUTOR                            │
│  Process filters by priority:                                          │
│  1. METADATA (profiles, referenced notes)                              │
│  2. REACTIONS (likes, zaps)                                            │
│  3. BACKGROUND (WoT, prefetch)                                         │
└─────────────────────────────────────────────────────────────────────────┘
```

### 20.3 Shutdown Sequence

```
FUNCTION shutdownSubscriptionSystem():

    // 1. Cancel all reactive watchers
    cancelAllWatchers()

    // 2. Close all active subscriptions
    FOR EACH (subId, state) IN activeSubscriptions:
        FOR EACH relay IN state.filters.keys():
            sendCLOSE(relay, subId)

    // 3. Clear coordinator state
    metadataCoordinator.clear()
    outboxDispatcher.clear()

    // 4. Close all relay connections
    client.disconnectAll()
```

---

*End of Specification*
