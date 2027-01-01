namespace Nostra.Desktop

open System
open Nostra
open Nostra.Client.Request
open Nostra.Desktop.Domain
open Nostra.Desktop.Infrastructure
open Nostra.Desktop.Store

/// Search: codes and NIP-05 addresses looked up on the relays, and searches of words (NIP-50)
module AppSearch =
    open NostrService
    open global.Elmish
    open App

    /// What an account's Search found, opened in Home: a note as its thread, over what Home showed
    let private openFoundNote (account: AuthorId) (model: Model) (what: string) (note: FeedEvent) =
        Cmd.batch [
            Cmd.ofMsg (HomeMsg (Home.FeedMsg (Feed.ThreadNotesReceived [ note ])))
            // Right of Search, which stays to search again
            openFrom account SearchPage (Feed.OpenRight (Feed.ViewThread note))
            Cmd.ofMsg (SearchMsg (account, Search.Shown what))
        ]

    /// A profile an account's Search found, opened in Home as its author's page
    let private openFoundProfile (account: AuthorId) (author: AuthorId) (relays: string list) (model: Model) =
        let name =
            DomainStore.getCachedProfile author model.Store
            |> Option.bind (fun cached -> Domain.Profile.displayName cached.Profile)
            |> Option.map (fun name -> $"{name}'s page")
            |> Option.defaultValue "their page"
        withHints (AuthorId.toHex author) relays model,
        Cmd.batch [
            // Right of Search, which stays to search again
            openFrom account SearchPage (Feed.OpenRight (Feed.ViewAuthor author))
            Cmd.ofMsg (SearchMsg (account, Search.Shown name))
        ]

    /// Asks the relays for what an account's Search names, once: the ones the app reads, the
    /// ones the code named and the author's write relays. A lookup still running is replaced.
    let private lookUp (session: Session) (target: Search.Target) filter (relays: string list) (author: AuthorId option) (model: Model) =
        session.Lookup |> Option.iter (fun lookup -> NdkClient.unsubscribe lookup.Subscription model.Ndk)
        let relays = relays @ writeRelaysOf author model |> List.distinct
        let subscription = subscribeLookup model.Ndk (Some session.Account) relays filter
        withSession { session with Lookup = Some { Subscription = subscription; Target = target; Relays = relays } } model,
        // Relays that never answer would leave Search looking
        UICmd.ofAsyncPerform (fun () -> Async.Sleep 15000) () (fun () -> LookupEnded subscription)

    /// Whether an event is what the lookup is for
    let private isLookedFor (target: Search.Target) (event: Event) =
        match target with
        | Search.Note (eventId, _, _) -> EventId.toBytes event.Id = EventId.toBytes eventId
        | Search.Address (kind, author, identifier, _) -> Event.hasAddress kind author identifier event
        | Search.Profile _ | Search.Nip05 _ | Search.Words _ -> false

    let private handleSearchExternal (account: AuthorId) (extMsg: Search.ExternalMsg) (model: Model) =
        match extMsg, sessionOf account model with
        | Search.NoOp, _ | _, None -> model, Cmd.none
        | Search.Find (Search.Profile (author, relays)), _ ->
            openFoundProfile account author relays model
        | Search.Find (Search.Nip05 identifier), _ ->
            model,
            UICmd.ofAsyncPerform lookupNip05 identifier (function
                | Ok author -> SearchMsg (account, Search.Nip05Resolved (identifier, author))
                | Error error -> SearchMsg (account, Search.SearchFailed error))
        | Search.Find (Search.Address (Kind.Metadata, author, _, relays)), _ ->
            // A profile's address: its page shows it
            openFoundProfile account author relays model
        | Search.Find (Search.Note (eventId, relays, author) as target), Some session ->
            // Ndk does not pass on the events it stored when relays send them again
            match NdkClient.tryEvent eventId model.Ndk with
            | Some event -> withHints (EventId.toHex eventId) relays model, openFoundNote account model "the note" (toFeedEvent (NdkClient.seenOn event.Id model.Ndk) event)
            | None -> lookUp session target (noteFilter eventId) relays author model
        | Search.Find (Search.Address (kind, author, identifier, relays) as target), Some session ->
            // The newest version Ndk holds
            match NdkClient.tryLatest kind author identifier model.Ndk with
            | Some event -> withHints (EventId.toHex event.Id) relays model, openFoundNote account model "the event" (toFeedEvent (NdkClient.seenOn event.Id model.Ndk) event)
            | None -> lookUp session target (addressFilter kind author identifier) relays (Some author) model
        | Search.Find (Search.Words text), Some session ->
            // On the account's search relays (its kind 10007, or the one Ndk stored while the
            // relays answer), else on the configuration's. A search still running is replaced.
            session.WordsSearch |> Option.iter (fun search -> NdkClient.unsubscribe search model.Ndk)
            let relays =
                match RelayTagList.relays session.Settings.SearchRelays with
                | [] -> model.Config.SearchRelays
                | listed -> listed
            let subscription = subscribeSearch model.Ndk (Some account) relays text
            // Before any result arrives
            let search, _ = Search.update (Search.WordsSearched (text, relays)) session.Search
            withSession { session with WordsSearch = Some subscription; Search = search } model,
            // Relays that never answer would leave Search searching
            UICmd.ofAsyncPerform (fun () -> Async.Sleep 15000) () (fun () -> WordsSearchEnded subscription)
        | Search.OpenAuthor (author, opening), _ ->
            model, openFrom account SearchPage (Feed.placed opening (Feed.ViewAuthor author))
        | Search.OpenRelaySettings opening, _ ->
            model,
            Cmd.batch [
                Cmd.ofMsg (SettingsMsg (account, Settings.SwitchTab Settings.RelaysTab))
                showPage account SearchPage opening SettingsPage model ]

    /// This part's messages: `AppUpdate.update` sends it only those
    let update (msg: Msg) (model: Model) : Model * Cmd<Msg> =
        match msg with
        | SearchMsg (account, subMsg) ->
            match sessionOf account model with
            | Some session ->
                let newSearch, extMsg = Search.update subMsg session.Search
                handleSearchExternal account extMsg (withSession { session with Search = newSearch } model)
            | None -> model, Cmd.none
        | LookupEventReceived (subscription, relayUrl, event) ->
            match sessionWith (fun session -> session.Lookup |> Option.exists (fun lookup -> lookup.Subscription = subscription)) model with
            | Some session when isLookedFor session.Lookup.Value.Target event ->
                let lookup = session.Lookup.Value
                NdkClient.unsubscribe subscription model.Ndk
                // Its thread asks the same relays: the code named them, or its author writes there
                withHints (EventId.toHex event.Id) lookup.Relays model |> withSession { session with Lookup = None },
                let what = match lookup.Target with Search.Address _ -> "the event" | _ -> "the note"
                openFoundNote session.Account model what (toFeedEvent [ relayUrl ] event)
            | _ -> model, Cmd.none
        | LookupEnded subscription ->
            match sessionWith (fun session -> session.Lookup |> Option.exists (fun lookup -> lookup.Subscription = subscription)) model with
            | Some session ->
                let lookup = session.Lookup.Value
                NdkClient.unsubscribe subscription model.Ndk
                let asked =
                    match lookup.Relays.Length with
                    | 0 -> "the ones the app reads"
                    | n -> $"the ones the app reads, and {n} more that the code names or its author writes to"
                withSession { session with Lookup = None } model,
                Cmd.ofMsg (SearchMsg (session.Account, Search.SearchFailed $"Not found: none of the relays asked has it. They were {asked}."))
            | _ -> model, Cmd.none
        | SearchNoteFound (subscription, note) ->
            match sessionWith (fun session -> session.WordsSearch = Some subscription) model with
            | Some session ->
                // Cached as a thread's notes are, so that its card draws it and its author is asked for
                model,
                Cmd.batch [
                    Cmd.ofMsg (HomeMsg (Home.FeedMsg (Feed.ThreadNotesReceived [ note ])))
                    Cmd.ofMsg (SearchMsg (session.Account, Search.NoteFound note)) ]
            | None -> model, Cmd.none
        | SearchPersonFound (subscription, author, profile, publishedAt) ->
            match sessionWith (fun session -> session.WordsSearch = Some subscription) model with
            | Some session -> model, Cmd.ofMsg (SearchMsg (session.Account, Search.PersonFound (author, profile, publishedAt)))
            | None -> model, Cmd.none
        | WordsSearchEnded subscription ->
            match sessionWith (fun session -> session.WordsSearch = Some subscription) model with
            | Some session ->
                NdkClient.unsubscribe subscription model.Ndk
                withSession { session with WordsSearch = None } model, Cmd.ofMsg (SearchMsg (session.Account, Search.WordsSearchEnded))
            | None -> model, Cmd.none
        | FromSearch (account, feedMsg) ->
            // What a note's card opens goes right of the column
            model, openFrom account SearchPage feedMsg
        | _ -> model, Cmd.none
