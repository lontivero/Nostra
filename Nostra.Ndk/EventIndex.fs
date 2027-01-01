namespace Nostra.Ndk

open System
open System.Collections.Generic
open Nostra
open Nostra.Client
open Nostra.Client.Request
open Nostra.Client.Communication
open Nostra.Client.Response

// ============================================================================
// EVENT INDEX - The events Ndk holds, found as relays find them for a filter
// ============================================================================
/// The events Ndk holds, newest first, found by their id, author, kind and single-letter tags,
/// as a relay finds them for a filter (NIP-01). It is immutable: the state published after each
/// message holds its own, which readers query while the agent goes on.
///
/// The tags of follow lists (kind 3) are not indexed: each names hundreds of authors, and
/// 1,813 of them held 1,085,000 of the 1,195,000 tags of a store of 24,700 events. A filter by
/// tag that does not leave kind 3 out looks through the follow lists as well.
module EventIndex =

    /// Events, newest first, and how many
    type Bucket = { Count: int; Events: Event list }

    type EventIndex =
        private
            { ById: Map<string, Event>
              All: Bucket
              ByAuthor: Map<string, Bucket>
              ByKind: Map<Kind, Bucket>
              /// By the tag's name, then its first value
              ByTag: Map<string, Map<string, Bucket>> }

    let private emptyBucket = { Count = 0; Events = [] }

    let empty =
        { ById = Map.empty; All = emptyBucket; ByAuthor = Map.empty; ByKind = Map.empty; ByTag = Map.empty }

    /// Puts an event among events newest first, after those of its time. An event newer than
    /// all, as most are, goes first at once.
    let insertSorted (event: Event) (events: Event list) =
        let rec insert (newer: Event list) (rest: Event list) =
            match rest with
            | head :: tail when head.CreatedAt >= event.CreatedAt -> insert (head :: newer) tail
            | _ -> List.fold (fun events newer -> newer :: events) (event :: rest) newer
        insert [] events

    let private insert (event: Event) (bucket: Bucket option) =
        let bucket = bucket |> Option.defaultValue emptyBucket
        Some { Count = bucket.Count + 1; Events = insertSorted event bucket.Events }

    /// The tags of an event the index finds it by: each single-letter name and first value once,
    /// none of a follow list's
    let private indexedTags (event: Event) =
        if event.Kind = Kind.Contacts then []
        else
            event.Tags
            |> List.choose (function Tag (name, value :: _) when name.Length = 1 -> Some (name, value) | _ -> None)
            |> List.distinct

    let tryFind (eventId: EventId) (index: EventIndex) =
        index.ById |> Map.tryFind (EventId.toHex eventId)

    let contains (eventId: EventId) (index: EventIndex) =
        index.ById.ContainsKey (EventId.toHex eventId)

    /// How many events it holds
    let count (index: EventIndex) = index.All.Count

    /// Every event it holds, newest first
    let toList (index: EventIndex) = index.All.Events

    /// Adds an event. An event it holds already is not added again.
    let add (event: Event) (index: EventIndex) =
        let id = EventId.toHex event.Id
        if index.ById.ContainsKey id then index
        else
            { ById = index.ById |> Map.add id event
              All = (insert event (Some index.All)).Value
              ByAuthor = index.ByAuthor |> Map.change (AuthorId.toHex event.PubKey) (insert event)
              ByKind = index.ByKind |> Map.change event.Kind (insert event)
              ByTag =
                indexedTags event
                |> List.fold (fun byTag (name, value) ->
                    byTag |> Map.change name (fun byValue ->
                        byValue |> Option.defaultValue Map.empty |> Map.change value (insert event) |> Some))
                    index.ByTag }

    /// An index of these events. Added oldest first, each goes first in its lists at once.
    let ofList (events: Event list) =
        events |> List.sortBy _.CreatedAt |> List.fold (fun index event -> add event index) empty

    /// Two lists of events newest first made one, newest first
    let private mergeTwo (first: Event list) (second: Event list) =
        let rec merge (first: Event list) (second: Event list) (merged: Event list) =
            match first, second with
            | [], rest | rest, [] -> List.fold (fun rest event -> event :: rest) rest merged
            | a :: firstRest, b :: secondRest ->
                if a.CreatedAt >= b.CreatedAt then merge firstRest second (a :: merged)
                else merge first secondRest (b :: merged)
        merge first second []

    /// Events of several lists newest first, each once, newest first. They are merged two by
    /// two: each event is compared about log2(lists) times.
    let private merge (lists: Event list list) =
        let rec rounds (lists: Event list list) =
            match lists with
            | [] -> []
            | [ events ] -> events
            | lists ->
                lists
                |> List.chunkBySize 2
                |> List.map (function [ first; second ] -> mergeTwo first second | chunk -> List.concat chunk)
                |> rounds
        match lists with
        | [ events ] -> events
        | lists ->
            // An event is in several lists when it has several of the tags asked for
            let seen = HashSet<Event>(HashIdentity.Reference)
            rounds lists |> List.filter seen.Add

    /// The events that may match a filter, newest first: the ones of its ids, or else of the
    /// fewest among those of its authors, of its kinds and of each tag it names. Each holds every
    /// event that matches, so the choice changes only how many are looked through. A filter of
    /// thousands of authors (a feed's) does not look them up when its kinds or a tag hold fewer
    /// events than it names authors: the lookups would cost more.
    let private candidates (filter: SubscriptionFilter) (index: EventIndex) : Event list =
        if not filter.Ids.IsEmpty then
            filter.Ids
            |> List.choose (fun eventId -> tryFind eventId index)
            |> List.distinctBy (fun event -> EventId.toHex event.Id)
            |> List.sortByDescending _.CreatedAt.Ticks
        else
            let bucketsOf (keys: 'key list) (map: Map<'key, Bucket>) = keys |> List.distinct |> List.choose (fun key -> Map.tryFind key map)
            let followLists = lazy (bucketsOf [ Kind.Contacts ] index.ByKind)
            let size (buckets: Bucket list) = List.sumBy _.Count buckets
            let others =
                [ if not filter.Kinds.IsEmpty then bucketsOf filter.Kinds index.ByKind
                  for name, values in Filter.tagConditions filter do
                      if name.Length = 1 then
                          let tagged = index.ByTag |> Map.tryFind name |> Option.map (bucketsOf values) |> Option.defaultValue []
                          if filter.Kinds.IsEmpty || List.contains Kind.Contacts filter.Kinds then tagged @ followLists.Value else tagged ]
            let byAuthors =
                if filter.Authors.IsEmpty || others |> List.exists (fun buckets -> size buckets <= filter.Authors.Length) then []
                else [ bucketsOf (filter.Authors |> List.map AuthorId.toHex) index.ByAuthor ]
            match byAuthors @ others with
            | [] -> index.All.Events
            | sources -> sources |> List.minBy size |> List.map _.Events |> merge

    /// The events of one filter, newest first, at most its limit
    let private ofFilter (filter: SubscriptionFilter) (index: EventIndex) =
        let matches = Filter.matches filter
        let candidates = candidates filter index
        match filter.Limit with
        // Up to the limit, looking no further
        | Some limit -> candidates |> Seq.filter matches |> Seq.truncate limit |> List.ofSeq
        | None -> candidates |> List.filter matches

    /// The events that match any of these filters (`Filter.matches`, NIP-01), newest first, each
    /// once: what a relay holding them would send, each filter's limit applied to what it matches
    let query (filters: SubscriptionFilter list) (index: EventIndex) =
        filters |> List.map (fun filter -> ofFilter filter index) |> merge

    /// The newest version it holds of a replaceable or addressable event, by its kind, author
    /// and "d" ("" for a replaceable kind), as `Event.replaces` judges: relays send older
    /// versions too, and two may be of the same second
    let tryLatest (kind: Kind) (author: AuthorId) (identifier: string) (index: EventIndex) =
        query [ Filter.all |> Filter.address kind author identifier ] index |> Event.newestVersion
