namespace Nostra.Desktop

open System
open Nostra
open Nostra.Client.Request
open Nostra.Desktop.Domain
open Nostra.Desktop.Infrastructure
open Nostra.Desktop.Store

/// Private messages (NIP-17): the gift wraps that arrive, opened, and the messages sent, on the
/// relays each member receives them on
module AppMessages =
    open NostrService
    open global.Elmish
    open App
    open AppPublishing

    /// The relays an author receives private messages on: for an account, its list as its
    /// Settings > Relays has it (changed here at once); for others, the newest Ndk holds. None:
    /// no list is known.
    let private messageRelaysFor (author: AuthorId) (model: Model) =
        match sessionOf author model with
        | Some session -> RelayTagList.known session.Settings.MessageRelays
        | None -> messageRelaysOf author model.Ndk

    /// Makes the account's subscription of gift wraps name `relays`, its relays for private
    /// messages, when they changed: made again with the same id, which Ndk takes as a replacement
    let private followMessageRelays (account: AuthorId) (relays: string list) (model: Model) =
        let keys (urls: string list) = urls |> List.map RelayInformation.normalizeUrl |> Set.ofList
        match sessionOf account model |> Option.bind _.MessagesSubscription with
        | Some (subscription, named) when keys named <> keys relays ->
            subscribeMessages model.Ndk account relays subscription
            mapSession account (fun session -> { session with MessagesSubscription = Some (subscription, relays) }) model
        | _ -> model

    /// Saves what the account read of its private messages
    let saveMessagesRead (account: AuthorId) (read: MessagesRead) (model: Model) =
        if isAccount account model then
            let saved = model.MessagesRead |> Map.add (AuthorId.toHex account) read
            let cmd =
                match MessagesStore.save model.MessagesFile saved with
                | Ok () -> Cmd.none
                | Error error ->
                    let status = $"What was read of the messages could not be saved: {error}"
                    eprintfn "%s" status
                    Cmd.ofMsg (SetStatusMessage status)
            { model with MessagesRead = saved }, cmd
        else
            model, Cmd.none

    /// The account's private messages that Ndk holds in their gift wraps, opened with its secret
    /// key, and how many it could not open (all of them, without the key). Off the UI thread:
    /// each opening takes two key exchanges.
    let storedMessages (account: AuthorId) (secret: SecretKey option) (ndk: NdkClient.NdkClient) = async {
        do! Async.SwitchToThreadPool ()
        let giftWraps = NdkClient.query [ Filter.all |> Filter.kinds [ Kind.GiftWrap ] |> Filter.referenceAuthor [ account ] ] ndk
        return
            match secret with
            | Some secret -> openGiftWraps secret giftWraps
            | None -> [], giftWraps.Length
    }

    /// Asks for the relays these authors receive private messages on, those Ndk has no list of
    /// and that no search asks for already, of the relays they write to too. The others are known.
    let private searchMessageRelays (account: AuthorId) (authors: AuthorId list) (model: Model) =
        let searched = model.MessageRelaysSearches |> Map.values |> Seq.concat |> Seq.map AuthorId.toHex |> Set.ofSeq
        let wanted =
            authors
            |> List.distinctBy AuthorId.toHex
            |> List.filter (fun author -> (messageRelaysFor author model).IsNone && not (searched.Contains (AuthorId.toHex author)))
        if wanted.IsEmpty then
            model, None, Cmd.none
        else
            let relays = wanted |> List.collect (fun author -> writeRelaysOf (Some author) model |> List.truncate 3)
            let subscription = fetchMessageRelays model.Ndk (Some account) wanted relays
            { model with MessageRelaysSearches = Map.add subscription wanted model.MessageRelaysSearches },
            Some subscription,
            // At all-EOSE, or after this
            UICmd.ofAsyncPerform (fun () -> Async.Sleep 8000) () (fun () -> MessageRelaysSearched subscription)

    /// What the Messages page knows of these authors' relays for private messages: those known
    let private knownMessageRelays (authors: AuthorId list) (model: Model) =
        authors |> List.choose (fun author -> messageRelaysFor author model |> Option.map (fun relays -> author, relays))

    /// Seals a private message for each of `members` and sends each gift wrap to the relays that
    /// member receives private messages on, and nowhere else (NIP-17). A member whose relays are
    /// not known yet waits for a search of them, unless `searched`: then they have none.
    let private deliverMessage (pending: PendingMessage) (searched: bool) (model: Model) =
        let messageId = EventId.toHex pending.Rumor.Id
        let isYou (author: AuthorId) = AuthorId.equals author pending.Rumor.PubKey
        let notDelivered (author: AuthorId) (reason: string) =
            Cmd.ofMsg (MessagesMsg (pending.Account, Messages.DeliveryChanged (messageId, AuthorId.toHex author, Messages.NotDelivered reason)))
        let ready, waiting =
            if searched then pending.Members, []
            else pending.Members |> List.partition (fun author -> (messageRelaysFor author model).IsSome)
        let now = DateTime.UtcNow
        let model, cmds =
            ready
            |> List.fold (fun (model: Model, cmds) author ->
                match messageRelaysFor author model |> Option.defaultValue [] with
                | [] ->
                    let reason =
                        if isYou author then "you have no relays for private messages (kind 10050): set them in your Settings > Relays"
                        else "they have no relays for private messages (kind 10050), and cannot receive any yet"
                    model, notDelivered author reason :: cmds
                | relays ->
                    let giftWrap = GiftWrap.create pending.Secret author now pending.Rumor
                    match NdkClient.publishTo relays giftWrap model.Ndk with
                    | [] -> model, notDelivered author "none of their relays for private messages is a relay's address" :: cmds
                    | sentTo ->
                        let wrap = { Account = pending.Account; Message = messageId; Member = AuthorId.toHex author; Relays = Set.ofList sentTo; Refused = Set.empty; LastRefusal = None }
                        { model with MessageWraps = Map.add (EventId.toHex giftWrap.Id) wrap model.MessageWraps }, cmds) (model, [])
        match waiting with
        | [] -> model, Cmd.batch cmds
        | waiting ->
            let model, subscription, searchCmd = searchMessageRelays pending.Account waiting model
            let waitingFor =
                // Asked by a search under way already: the message waits for that one
                subscription
                |> Option.orElse (model.MessageRelaysSearches |> Map.tryFindKey (fun _ authors -> authors |> List.exists (fun author -> waiting |> List.exists (AuthorId.equals author))))
            match waitingFor with
            | Some subscription ->
                let others = model.PendingMessages |> Map.tryFind subscription |> Option.defaultValue []
                { model with PendingMessages = Map.add subscription (others @ [ { pending with Members = waiting } ]) model.PendingMessages },
                Cmd.batch (searchCmd :: cmds)
            | None -> model, Cmd.batch (cmds @ (waiting |> List.map (fun author -> notDelivered author "their relays for private messages could not be asked for")))

    /// Writes a private message from an account to the members of a room
    let private sendMessage (account: AuthorId) (members: AuthorId list) (content: string) (model: Model) =
        match secretOf account model, sessionOf account model with
        | Some secret, Some session ->
            let receivers = ChatMessage.othersFor account members
            let rumor = PrivateMessage.create account receivers DateTime.UtcNow None None content
            match ChatMessage.ofRumor rumor with
            | Some message ->
                // Shown at once, waiting for the relays
                let shown, sent = Messages.update (Messages.Sent message) session.Messages
                let model = withSession { session with Messages = shown } model
                let model, deliverCmd = deliverMessage { Account = account; Rumor = rumor; Secret = secret; Members = message.Members } false model
                // What its content shows, drawn as a note's
                let wanted = Feed.wantedBy [ content ] |> List.map (Home.FeedMsg >> HomeMsg >> Cmd.ofMsg)
                model, sent, Cmd.batch (deliverCmd :: wanted)
            | None -> model, [], Cmd.none
        | _ ->
            model, [], Cmd.ofMsg (SetStatusMessage "Cannot send the message: add the account's secret key in its Settings > Account")

    /// What an account's Messages page asks
    let rec private handleMessagesExternal (account: AuthorId) (model: Model) (extMsg: Messages.ExternalMsg) : Model * Cmd<Msg> =
        let toMessages msg = MessagesMsg (account, msg)
        match extMsg with
        | Messages.SendMessage (members, content) ->
            let model, sent, cmd = sendMessage account members content model
            let model, sentCmd = handleMessagesExternals account sent model
            model, Cmd.batch [ cmd; sentCmd ]
        | Messages.ReadChanged read -> saveMessagesRead account read model
        | Messages.RelaysWanted authors ->
            let known = knownMessageRelays authors model
            let model, _, searchCmd = searchMessageRelays account authors model
            model,
            Cmd.batch [
                if not known.IsEmpty then Cmd.ofMsg (toMessages (Messages.RelaysFound known))
                searchCmd
            ]
        | Messages.ProfilesWanted authors ->
            model, Cmd.ofMsg (HomeMsg (Home.FeedMsg (Feed.ProfilesWanted authors)))
        | Messages.ResolveAddresses addresses ->
            model,
            Cmd.batch [
                for address in addresses ->
                    UICmd.ofAsyncPerform lookupNip05 address (fun found -> toMessages (Messages.AddressResolved (address, found)))
            ]
        | Messages.OpenAuthor (author, opening) -> model, openFrom account MessagesPage (Feed.placed opening (Feed.ViewAuthor author))
        | Messages.OpenRelaySettings opening ->
            model,
            Cmd.batch [
                Cmd.ofMsg (SettingsMsg (account, Settings.SwitchTab Settings.RelaysTab))
                showPage account MessagesPage opening SettingsPage model ]

    and private handleMessagesExternals (account: AuthorId) (extMsgs: Messages.ExternalMsg list) (model: Model) =
        extMsgs
        |> List.fold (fun (model, cmds) extMsg ->
            let model, cmd = handleMessagesExternal account model extMsg
            model, cmd :: cmds) (model, [])
        |> fun (model, cmds) -> model, Cmd.batch (List.rev cmds)

    let private updateMessages (account: AuthorId) (msg: Messages.Msg) (model: Model) =
        match sessionOf account model with
        | Some session ->
            let updated, extMsgs = Messages.update msg session.Messages
            handleMessagesExternals account extMsgs (withSession { session with Messages = updated } model)
        | None -> model, Cmd.none

    /// This part's messages: `AppUpdate.update` sends it only those
    let update (msg: Msg) (model: Model) : Model * Cmd<Msg> =
        match msg with
        | MessagesMsg (account, subMsg) -> updateMessages account subMsg model
        // Opened off the UI thread: each takes two key exchanges, and relays send hundreds at once
        | GiftWrapReceived (account, giftWrap) ->
            if (sessionOf account model).IsSome then
                match secretOf account model with
                | Some secret ->
                    let opened () = async {
                        do! Async.SwitchToThreadPool ()
                        return openGiftWraps secret [ giftWrap ]
                    }
                    model, UICmd.ofAsyncPerform opened () (fun (messages, unopened) -> ChatMessagesOpened (account, messages, unopened, false))
                | None -> model, Cmd.ofMsg (ChatMessagesOpened (account, [], 1, false))
            else
                model, Cmd.none
        | ChatMessagesOpened (account, messages, unopened, stored) ->
            if (sessionOf account model).IsSome then
                let model, receivedCmd = updateMessages account (Messages.Received messages) model
                let model, unopenedCmd = if unopened > 0 then updateMessages account (Messages.NotOpened unopened) model else model, Cmd.none
                let model, loadedCmd = if stored then updateMessages account Messages.Loaded model else model, Cmd.none
                let authors = messages |> List.collect _.Members |> List.distinctBy AuthorId.toHex
                model,
                Cmd.batch [
                    receivedCmd; unopenedCmd; loadedCmd
                    // Their names and pictures, and where to answer them
                    if not authors.IsEmpty then
                        Cmd.ofMsg (HomeMsg (Home.FeedMsg (Feed.ProfilesWanted authors)))
                    // What their contents show, drawn as notes': who they mention, the notes
                    // they quote, the cards of their links
                    yield! Feed.wantedBy (messages |> List.map _.Content) |> List.map (Home.FeedMsg >> HomeMsg >> Cmd.ofMsg)
                    match knownMessageRelays authors model with
                    | [] -> ()
                    | known -> Cmd.ofMsg (MessagesMsg (account, Messages.RelaysFound known))
                ]
            else
                model, Cmd.none
        | MessageRelaysReceived event ->
            let author = event.PubKey
            // Relays send older versions too: the newest Ndk holds, unless this one is newer
            let relays =
                match NdkClient.tryLatest Kind.DirectMessageRelays author "" model.Ndk with
                | Some newest when Event.replaces newest event -> PrivateMessage.Relays.relays newest.Tags
                | _ -> PrivateMessage.Relays.relays event.Tags
            // An account's own: its Settings shows it, and its gift wraps are asked there
            let ofAccount = (sessionOf author model).IsSome
            let model = if ofAccount then followMessageRelays author relays model else model
            model,
            Cmd.batch [
                if ofAccount then
                    Cmd.ofMsg (toMessageRelays author (RelayTagList.ListReceived event))
                toAllMessages (Messages.RelaysFound [ author, relays ]) model
            ]
        | MessageRelaysListed (account, relays) ->
            followMessageRelays account relays model,
            toAllMessages (Messages.RelaysFound [ account, relays ]) model
        | MessageRelaysSearched subscription ->
            match model.MessageRelaysSearches |> Map.tryFind subscription with
            | Some authors ->
                // Closed at all-EOSE already, unless it took too long
                NdkClient.unsubscribe subscription model.Ndk
                let pending = model.PendingMessages |> Map.tryFind subscription |> Option.defaultValue []
                let model =
                    { model with
                        MessageRelaysSearches = Map.remove subscription model.MessageRelaysSearches
                        PendingMessages = Map.remove subscription model.PendingMessages }
                // Those of whom no list came have none
                let found = authors |> List.map (fun author -> author, messageRelaysFor author model |> Option.defaultValue [])
                let model, cmds =
                    pending
                    |> List.fold (fun (model, cmds) message ->
                        let model, cmd = deliverMessage message true model
                        model, cmd :: cmds) (model, [])
                model, Cmd.batch (toAllMessages (Messages.RelaysFound found) model :: cmds)
            | None -> model, Cmd.none
        // A picture, a mention, a hashtag, a quoted note... in a column of Home's, or over them
        | FromMessages (account, feedMsg) -> model, openFrom account MessagesPage feedMsg
        | WriteTo (account, author) ->
            let model, cmd = updateMessages account (Messages.OpenWith [ author ]) model
            model,
            Cmd.batch [
                cmd
                Cmd.ofMsg (HomeMsg (Home.FeedMsg (Feed.ProfilesWanted [ author ]))) ]
        | _ -> model, Cmd.none
