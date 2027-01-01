namespace Nostra.Ndk

open System
open System.Net.WebSockets
open Nostra
open Nostra.Client
open Nostra.Client.Request
open Nostra.Client.Communication
open Nostra.Client.Response

// ============================================================================
// OUTBOX - Where events belong under the outbox model (NIP-65)
// ============================================================================
module Outbox =
    open State

    /// The relays an event should be published to: its author's write relays, and the read
    /// relays of every other author it tags, so it reaches their inbox. Authors whose relay
    /// list is unknown add nothing. A profile or a list (a replaceable kind: a follow list, a
    /// mute list...) goes to its author's write relays only: its "p" tags are not addressed to
    /// those authors, a follow list names hundreds, and a mute list must not reach the muted.
    let publishTargets (users: Map<byte[], UserMetadata>) (event: Event) : Uri list =
        let relaysOf select (author: AuthorId) =
            users
            |> Map.tryFind (AuthorId.toBytes author)
            |> Option.map select
            |> Option.defaultValue []
        let taggedAuthors =
            if Event.isReplaceable event then []
            else
                Tag.findAuthors event.Tags
                |> List.filter (fun author -> not (AuthorId.equals author event.PubKey))
        relaysOf UserMetadata.writeRelays event.PubKey
        @ (taggedAuthors |> List.collect (relaysOf UserMetadata.readRelays))
        |> List.distinctBy RelayPool.relayKey

    /// How many relays of a user's list the outbox model asks, in the list's order: NIP-65 advises
    /// 2 to 4, and some lists name dozens
    let relaysPerUser = 4

    /// How many relays the outbox model adds to one subscription at most
    let maxRoutedRelays = 20

    /// Where the outbox model sends a subscription (`readRoutes`)
    type ReadRoutes = {
        /// The relays, by relay key, each with the part of the filters whose events are there
        Routes: Map<string, Route>
        /// The users whose relay list the routes need, which Ndk does not hold
        Unknown: AuthorId list
    }

    /// The tags that name the events an event answers, quotes or reacts to (NIP-10, NIP-22,
    /// NIP-18, NIP-25), and those that name addressable events by their address
    let private eventTags = [ "e"; "E"; "q" ]
    let private addressTags = [ "a"; "A" ]

    /// The filter asking only for these values of a tag condition (see `Filter.tagConditions`)
    let private restrictTag (name: string) (kept: Set<string>) (filter: SubscriptionFilter) =
        { filter with
            Events = if name = "e" then filter.Events |> List.filter (EventId.toHex >> kept.Contains) else filter.Events
            PubKeys = if name = "p" then filter.PubKeys |> List.filter (AuthorId.toHex >> kept.Contains) else filter.PubKeys
            Tags =
                filter.Tags
                |> List.map (fun (Tag (tagName, values) as tag) ->
                    if tagName = name then Tag (tagName, values |> List.filter kept.Contains) else tag) }

    /// What tells where the events a filter asks for are: each value it names, with the user whose
    /// relays have them and which of their relays, and the relays it was seen on; and the filter
    /// asking for some of those values only. By its authors, their write relays. Otherwise by
    /// the events it names in a tag, the read relays of their authors (what answers an event
    /// tags its author, and goes to their inbox) and the relays they were seen on; by the
    /// addresses, the read relays of their authors; by the users it tags ("p"), their read
    /// relays. None for a filter that names none of them, as one by ids: its events could be anywhere.
    let private routable (authorOf: string -> AuthorId option) (seenOn: Map<string, Uri list>) (filter: SubscriptionFilter) =
        let conditions = Filter.tagConditions filter
        let firstOf names = names |> List.tryPick (fun name -> conditions |> List.tryFind (fst >> (=) name))
        let seen value = seenOn |> Map.tryFind value |> Option.defaultValue []
        if not filter.Authors.IsEmpty then
            let values = [ for author in filter.Authors -> AuthorId.toHex author, Some author, UserMetadata.writeRelays, [] ]
            Some (values, fun (kept: Set<string>) -> { filter with Authors = filter.Authors |> List.filter (AuthorId.toHex >> kept.Contains) })
        else
            let byTag (name, values: string list) (userOf: string -> AuthorId option) (seen: string -> Uri list) =
                Some ([ for value in values -> value, userOf value, UserMetadata.readRelays, seen value ], fun kept -> restrictTag name kept filter)
            match firstOf eventTags, firstOf addressTags, firstOf [ "p" ] with
            | Some condition, _, _ -> byTag condition authorOf seen
            | None, Some condition, _ ->
                byTag condition (Event.parseAddress >> Option.map (fun (_, author, _) -> author)) (fun _ -> [])
            | None, None, Some condition -> byTag condition (AuthorId.parse >> Result.toOption) (fun _ -> [])
            | None, None, None -> None

    /// Where the outbox model (NIP-65) says the events these filters ask for are, besides the
    /// relays the subscription goes to anyway, and the part of the filters each relay gets
    /// (`routable`). `authorOf` finds the author of an event by its id's hex, among the events
    /// Ndk holds; `seenOn` gives the relays an event was seen on, by its id's hex. Every relay
    /// of a value, as its events may be on any of them, up to `relaysPerUser` of a user's
    /// relays and `maxRoutedRelays` relays in all: beyond that, those with the most values the
    /// ones chosen before lack come first. A user without a relay list in `users` adds only
    /// where their events were seen, and is listed in `Unknown`.
    let readRoutes (users: Map<byte[], UserMetadata>) (authorOf: string -> AuthorId option) (seenOn: Map<string, Uri list>) (filters: SubscriptionFilter list) : ReadRoutes =
        let listOf (author: AuthorId) =
            users |> Map.tryFind (AuthorId.toBytes author) |> Option.filter (fun user -> user.RelaysFrom.IsSome)
        let routes = filters |> List.mapi (fun index filter -> index, routable authorOf seenOn filter)
        let wanted =
            [ for index, route in routes do
                match route with
                | Some (values, _) ->
                    for value, user, select, seen in values do
                        let listed =
                            user
                            |> Option.bind listOf
                            |> Option.map (select >> List.filter RelayPool.isWebSocket >> List.truncate relaysPerUser)
                            |> Option.defaultValue []
                        for uri in listed @ (seen |> List.filter RelayPool.isWebSocket) do
                            RelayPool.relayKey uri, uri, (index, value)
                | None -> () ]
        let candidates =
            wanted
            |> List.groupBy (fun (key, _, _) -> key)
            |> List.map (fun (key, entries) ->
                let _, uri, _ = entries.Head
                key, (uri, entries |> List.map (fun (_, _, value) -> value) |> Set.ofList))
            |> Map.ofList
        // Every relay while they fit: a value's events may be on any of its relays. Beyond
        // `maxRoutedRelays`, the relays with values the others lack come first.
        let rec choose (chosen: string list) (covered: Set<int * string>) (left: Map<string, Uri * Set<int * string>>) =
            let best =
                left
                |> Map.toList
                |> List.sortBy (fun (key, (_, values)) -> -(Set.count (Set.difference values covered)), -values.Count, key)
                |> List.tryHead
            match best with
            | Some (key, _) when chosen.Length < maxRoutedRelays ->
                choose (key :: chosen) (Set.union covered (snd left[key])) (Map.remove key left)
            | _ -> chosen
        let routesByRelay =
            choose [] Set.empty candidates
            |> List.map (fun key ->
                let uri, values = candidates[key]
                let filtersThere =
                    routes
                    |> List.choose (fun (index, route) ->
                        route
                        |> Option.bind (fun (_, restrict) ->
                            let kept = values |> Set.filter (fst >> (=) index) |> Set.map snd
                            if kept.IsEmpty then None else Some (restrict kept)))
                key, { Uri = uri; Values = values; Filters = filtersThere })
            |> Map.ofList
        let unknown =
            [ for _, route in routes do
                match route with
                | Some (values, _) ->
                    for _, user, _, _ in values do
                        match user with
                        | Some author when (listOf author).IsNone -> author
                        | _ -> ()
                | None -> () ]
            |> List.distinctBy AuthorId.toHex
        { Routes = routesByRelay; Unknown = unknown }
