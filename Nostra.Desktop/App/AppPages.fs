namespace Nostra.Desktop

open System
open Nostra
open Nostra.Client.Request
open Nostra.Desktop.Domain
open Nostra.Desktop.Infrastructure
open Nostra.Desktop.Store

/// What the pages of Home's columns ask of the relays: threads, authors' pages, relays' pages
/// and Event Info
module AppPages =
    open NostrService
    open global.Elmish
    open App
    open AppAuthors
    open AppHome
    open AppCounts

    /// Asks a relay for its information document (NIP-11)
    let fetchRelayDocumentOf (relay: string) =
        UICmd.ofAsyncPerform fetchRelayDocument relay (fun result -> RelayDocumentFetched (relay, result))

    /// The profile of a relay's owner, for its page, when it is not known yet
    let private askRelayOwner (relay: string) (model: Model) =
        DomainStore.relayDocument relay model.Store
        |> Option.bind RelayDocument.document
        |> Option.bind _.Pubkey
        |> Option.bind (parseAuthorId >> Result.toOption)
        |> Option.filter (fun owner -> (DomainStore.getCachedProfile owner model.Store).IsNone)
        |> Option.map (fun owner -> handleHomeExternal model (Home.RequestProfile owner))
        |> Option.defaultValue Cmd.none

    /// This part's messages: `AppUpdate.update` sends it only those
    let update (msg: Msg) (model: Model) : Model * Cmd<Msg> =
        match msg with
        | ThreadShown (column, note) ->
            model.ThreadSubscriptions |> Map.tryFind column |> Option.iter (fun subscription -> NdkClient.unsubscribe subscription model.Ndk)
            let root = NdkClient.tryEvent note.Id model.Ndk |> Option.bind (fun event -> ThreadTags.root event.Tags)
            let isParent (eventId: EventId) = note.ReplyTo |> Option.exists (fun parent -> EventId.toBytes parent = EventId.toBytes eventId)
            // An article is named by its address too, in all its versions (NIP-22, NIP-25): by
            // what answers or reacts to it ("a"), and by every comment under it ("A")
            let address = FeedEvent.address note
            let rootAddress = FeedEvent.threadAddress note
            // Ndk does not pass on the events it stored when relays send them again, so what it
            // holds of the thread is read from it, as relays are asked for it (`threadFilters`):
            // what names the note, its address or the thread's root, and the note the shown one
            // replies to. What names them may have been stored before the spam filter, or before
            // its web of trust, so it goes through the filter again; the parent, asked for by its
            // id, does not.
            let parent, named =
                NdkClient.query (threadFilters note.Id root note.ReplyTo address rootAddress) model.Ndk
                |> List.filter (fun event -> EventId.toBytes event.Id <> EventId.toBytes note.Id)
                |> List.partition (fun event -> isParent event.Id)
            let stored =
                parent @ NdkClient.accepted named model.Ndk
                |> List.map (fun event ->
                    match classifyEvent "" event with
                    | NoteEvent stored -> NoteEvent { stored with Relays = NdkClient.seenOn stored.Id model.Ndk }
                    | other -> other)
            let storedNotes = stored |> List.choose (function NoteEvent stored -> Some stored | _ -> None)
            let storedInteractions =
                stored |> List.choose (function NoteEvent _ -> None | other -> threadFeedMsg other)
            let parentToFetch =
                note.ReplyTo
                |> Option.filter (fun parent ->
                    not (model.Home.Feed.EventCache.ContainsKey (EventId.toBytes parent))
                    && not (storedNotes |> List.exists (fun stored -> isParent stored.Id)))
            let subscription =
                subscribeThread model.Ndk (columnAccount column model) (hintsFor (EventId.toHex note.Id) model) note.Id root parentToFetch address rootAddress
            { model with ThreadSubscriptions = model.ThreadSubscriptions |> Map.add column subscription },
            Cmd.batch [
                if not storedNotes.IsEmpty then
                    Cmd.ofMsg (HomeMsg (Home.FeedMsg (Feed.ThreadNotesReceived storedNotes)))
                for msg in storedInteractions do
                    Cmd.ofMsg (HomeMsg (Home.FeedMsg msg))
                Cmd.ofMsg (HomeMsg (Home.ThreadMsg (column, Thread.RelaysSeen (note.Id, NdkClient.seenOn note.Id model.Ndk))))
            ]
        | ThreadClosed column ->
            model.ThreadSubscriptions |> Map.tryFind column |> Option.iter (fun subscription -> NdkClient.unsubscribe subscription model.Ndk)
            { model with ThreadSubscriptions = model.ThreadSubscriptions |> Map.remove column }, Cmd.none
        | EventInfoShown note ->
            model.EventInfoSubscription |> Option.iter (fun subscription -> NdkClient.unsubscribe subscription model.Ndk)
            // The relays that sent it so far, then, as the relays are asked for it again, each
            // that has it: the relay snapshot adds them every second
            let subscription = subscribeSeenOn model.Ndk (cacheOwner model) note.Id
            { model with EventInfoSubscription = Some subscription },
            Cmd.ofMsg (HomeMsg (Home.FeedMsg (Feed.EventInfoRelaysSeen (note.Id, NdkClient.seenOn note.Id model.Ndk))))
        | EventInfoClosed ->
            model.EventInfoSubscription |> Option.iter (fun subscription -> NdkClient.unsubscribe subscription model.Ndk)
            { model with EventInfoSubscription = None }, Cmd.none
        | RelayShown relay ->
            match DomainStore.relayDocument relay model.Store with
            // Asked again, as it is wanted again
            | Some (DocumentFailed _) ->
                { model with Store = DomainStore.setRelayDocument relay DocumentLoading model.Store }, fetchRelayDocumentOf relay
            | _ -> model, askRelayOwner relay model
        | RelayDocumentFetched (relay, result) ->
            let document =
                match result with
                | Ok (document, json) -> DocumentLoaded (document, json)
                | Error reason -> DocumentFailed reason
            let model = { model with Store = DomainStore.setRelayDocument relay document model.Store }
            model, (if Home.showsRelay relay model.Home then askRelayOwner relay model else Cmd.none)
        | AuthorRelayHintsFound (author, relays) ->
            // The newest first: a subscription goes to the first relays it names only
            let key = AuthorId.toHex author
            withHints key (relays @ hintsFor key model) model, Cmd.none
        | AuthorShown (column, author) ->
            model.AuthorSubscriptions |> Map.tryFind column |> Option.iter (fun (_, subscription) -> NdkClient.unsubscribe subscription model.Ndk)
            // What Ndk holds now, then what the relays send: the relay snapshot reads it again
            // every second. Relays that never answer would leave the page waiting.
            let me = columnAccount column model
            let subscription = subscribeAuthorPage model.Ndk me (hintsFor (AuthorId.toHex author) model) author
            { model with AuthorSubscriptions = model.AuthorSubscriptions |> Map.add column (author, subscription) },
            Cmd.batch [
                Cmd.ofMsg (AuthorDetailsFound (column, author, authorDetails author me model))
                if (DomainStore.getCachedProfile author model.Store).IsNone then
                    handleHomeExternal model (Home.RequestProfile author)
                UICmd.ofAsyncPerform (fun () -> Async.Sleep 10000) () (fun () -> AuthorSearchEnded subscription)
            ]
        | AuthorDetailsFound (column, author, details) ->
            // The pictures of the accounts both follow: the profiles not loaded yet are asked for
            let missing =
                details.CommonFollows
                |> List.filter (fun follow -> (DomainStore.getCachedProfile follow model.Store).IsNone)
                |> List.map Home.RequestProfile
            model,
            Cmd.batch [
                Cmd.ofMsg (HomeMsg (Home.AuthorMsg (column, Author.DetailsFound (author, details))))
                if not missing.IsEmpty then
                    handleHomeExternal model (Home.Batch missing)
            ]
        | AuthorSearchEnded subscription ->
            match model.AuthorSubscriptions |> Map.tryFindKey (fun _ (_, shown) -> shown = subscription) with
            | Some column ->
                let author, _ = model.AuthorSubscriptions[column]
                model, Cmd.ofMsg (HomeMsg (Home.AuthorMsg (column, Author.SearchEnded author)))
            | None -> model, Cmd.none
        | AuthorClosed column ->
            model.AuthorSubscriptions |> Map.tryFind column |> Option.iter (fun (_, subscription) -> NdkClient.unsubscribe subscription model.Ndk)
            { model with AuthorSubscriptions = model.AuthorSubscriptions |> Map.remove column }, Cmd.none
        | _ -> model, Cmd.none
