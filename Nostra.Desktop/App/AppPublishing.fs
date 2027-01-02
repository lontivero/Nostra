namespace Nostra.Desktop

open System
open Nostra
open Nostra.Client.Request
open Nostra.Desktop.Domain
open Nostra.Desktop.Infrastructure
open Nostra.Desktop.Store

/// Publishing the accounts' events: proof of work, the client tag, the relays' answers
/// (`Delivery`), told to the lists Settings edits (`deliveryShown`); uploads to media servers
module AppPublishing =
    open NostrService
    open global.Elmish
    open App

    let private deliveryStatus (delivery: Delivery) =
        let answered = delivery.Accepted.Count + delivery.Refused.Count
        if answered = 0 then
            $"{delivery.What} sent to {delivery.Relays.Count} relays"
        else
            let refused =
                match delivery.LastRefusal with
                | Some refusal -> $", refused by {delivery.Refused.Count} ({refusal})"
                | None -> ""
            $"{delivery.What}: accepted by {delivery.Accepted.Count} of {delivery.Relays.Count} relays{refused}"

    /// Sends a signed event to the connected main relays, to the relays the outbox model picks
    /// (NIP-65), and to `extraRelays`. When it cannot be sent, `onFailure` runs.
    let publishEvent (model: Model) (what: string) (event: Event) (extraRelays: string list) (onFailure: Cmd<Msg>) =
        let mainRelays =
            model.AppSettings.Relays.Relays
            |> List.filter (fun relay -> relay.Status = RelayConnected)
            |> List.map _.Url
        let relays = mainRelays @ NdkClient.outboxRelays event model.Ndk @ extraRelays
        match NdkClient.publishTo relays event model.Ndk with
        | [] ->
            Cmd.batch [ onFailure; Cmd.ofMsg (SetStatusMessage $"Cannot publish the {what.ToLower()}: no relay to send it to") ]
        | sentTo ->
            let delivery = { Author = event.PubKey; What = what; Relays = Set.ofList sentTo; Accepted = Set.empty; Refused = Set.empty; LastRefusal = None }
            Cmd.batch [
                Cmd.ofMsg (EventSent (event.Id, delivery))
                // Notes are shown at once (replies and comments only go to the feed's cache), in
                // the feeds that list their author; reposts are not
                if event.Kind = Kind.Text || event.Kind = Kind.Comment then
                    Cmd.ofMsg (HomeMsg (Home.FeedMsg (Feed.EventReceived (toFeedEvent [] event))))
                // An article's new version takes the old one's place at once: in the feed's
                // cache (and its quotes by naddr), its threads and the lists that show it. The
                // relays send it to no list that loaded already.
                if event.Kind = Kind.Article then
                    let article = toFeedEvent [] event
                    Cmd.ofMsg (HomeMsg (Home.FeedMsg (Feed.ThreadNotesReceived [ article ])))
                    Cmd.ofMsg (HomeMsg (Home.ArticleEdited article))
                    for session in model.Sessions.Values do
                        Cmd.ofMsg (ArticlesMsg (session.Account, NoteList.ArticleEdited article))
                // A tag feed's set learns the id it was signed with, which its deletion names
                if event.Kind = Kind.InterestSet then
                    Cmd.ofMsg (SettingsMsg (event.PubKey, Settings.TagFeedsMsg (TagFeeds.SetSigned event)))
                // A reaction and a deletion count at once too: Ndk does not pass on what is
                // published from here
                match classifyEvent "" event with
                | ReactionEvent reaction -> Cmd.ofMsg (HomeMsg (Home.FeedMsg (Feed.ReactionReceived reaction)))
                | DeletionEvent (author, eventIds) -> Cmd.ofMsg (HomeMsg (Home.FeedMsg (Feed.ReactionsDeleted (author, eventIds))))
                | _ -> ()
            ]

    /// The bits of proof of work (NIP-13) an account gives its events (its Settings > Publishing)
    let accountProofOfWork (account: AuthorId) (model: Model) =
        ProofOfWork.ofAccount account model.ProofOfWork

    /// Whether an account's events say they were published with the app (NIP-89's "client" tag,
    /// its Settings > Publishing)
    let private namesClient (account: AuthorId) (model: Model) =
        ClientTagChoice.ofAccount account model.WithoutClientTag

    /// Signs a publication with an account's key, with `proofOfWork` bits of proof of work
    /// (NIP-13) and the app's "client" tag unless the account left it out, and sends it as
    /// `publishEvent` does. Proof of work is computed off the UI thread first (`MinePublication`).
    let publish (model: Model) (account: AuthorId) (what: string) (publication: Publication) (proofOfWork: int) (extraRelays: string list) (onFailure: Cmd<Msg>) =
        match secretOf account model with
        | Some secret when proofOfWork > 0 ->
            Cmd.ofMsg (MinePublication (what, secret, publication, proofOfWork, extraRelays, onFailure))
        | Some secret ->
            let signed = signPublication secret 0 (namesClient account model) Threading.CancellationToken.None publication
            publishEvent model what signed extraRelays onFailure
        | None ->
            Cmd.batch [ onFailure; Cmd.ofMsg (SetStatusMessage "Cannot publish: add the account's secret key in its Settings > Account") ]

    /// Asks for an account's reactions to be deleted (NIP-09), where they went: the relays that
    /// sent them, and those Ndk sends a reaction to (its author's, and the read relays of the
    /// author of the note)
    let deleteReactions (model: Model) (account: AuthorId) (reactions: Reaction list) =
        let relays =
            reactions
            |> List.collect (fun reaction ->
                NdkClient.seenOn reaction.Id model.Ndk
                @ (NdkClient.tryEvent reaction.Id model.Ndk
                   |> Option.map (fun event -> NdkClient.outboxRelays event model.Ndk)
                   |> Option.defaultValue []))
            |> List.distinct
        let deletion = Deletion [ for reaction in reactions -> reaction.Id, Kind.Reaction ]
        publish model account "Deletion" deletion (accountProofOfWork account model) relays Cmd.none

    /// What a delivery of the account's list of media servers is called. Settings > Media shows
    /// what the relays did with it.
    let mediaServersWhat = "The list of media servers"

    // An account's Settings' messages, by list
    let toMediaServers (account: AuthorId) (msg: MediaServers.Msg) =
        SettingsMsg (account, Settings.MediaServersMsg msg)

    /// What a delivery of the account's follow list is called, published or broadcast. Settings >
    /// Follows shows what the relays did with it.
    let followListWhat = "The follow list"

    let toFollows (account: AuthorId) (msg: Follows.Msg) =
        SettingsMsg (account, Settings.FollowsMsg msg)

    /// What a delivery of the account's relay list is called, published or broadcast. Settings >
    /// Relays shows what the relays did with it.
    let relayListWhat = "The relay list"

    let toAccountRelays (account: AuthorId) (msg: AccountRelays.Msg) =
        SettingsMsg (account, Settings.AccountRelaysMsg msg)

    /// What a delivery of the account's profile is called, published or broadcast. Settings >
    /// Account shows what the relays did with it.
    let profileWhat = "The profile"

    let toProfileEditor (account: AuthorId) (msg: ProfileEditor.Msg) =
        SettingsMsg (account, Settings.ProfileEditorMsg msg)

    /// What a delivery of the account's list of relays for private messages is called. Settings >
    /// Relays shows what the relays did with it.
    let messageRelaysWhat = "The list of message relays"

    let toMessageRelays (account: AuthorId) (msg: RelayTagList.Msg) =
        SettingsMsg (account, Settings.MessageRelaysMsg msg)

    /// What a delivery of the account's list of search relays is called. Settings > Relays shows
    /// what the relays did with it.
    let searchRelaysWhat = "The list of search relays"

    let toSearchRelays (account: AuthorId) (msg: RelayTagList.Msg) =
        SettingsMsg (account, Settings.SearchRelaysMsg msg)

    /// What a delivery of the account's mute list is called. Settings > Muted shows what the
    /// relays did with it.
    let muteListWhat = "The mute list"

    let toMutes (account: AuthorId) (msg: MuteEditor.Msg) =
        SettingsMsg (account, Settings.MutesMsg msg)

    /// What a delivery of the account's bookmarks is called. The Bookmarks page shows what the
    /// relays did with them.
    let bookmarksWhat = "The bookmarks"

    /// What a delivery of one of the account's tag feeds is called, changed or deleted. Settings >
    /// Feeds shows what the relays did with it.
    let tagFeedWhat = "The tag feed"

    let toTagFeeds (account: AuthorId) (msg: TagFeeds.Msg) =
        SettingsMsg (account, Settings.TagFeedsMsg msg)

    /// The private items of one of the account's lists (NIP-51), read with its secret key: none
    /// for an empty content, sealed without the key
    let privateItemsOf (secret: SecretKey option) (event: Event) =
        if String.IsNullOrWhiteSpace event.Content then PrivateList.Read []
        else
            match secret with
            | None -> PrivateList.Sealed
            | Some secret ->
                match PrivateItems.decrypt secret event.Content with
                | Ok tags -> PrivateList.Read tags
                | Error reason -> PrivateList.Unreadable reason

    /// Uploads a file to an account's media servers (its Settings > Media), in the order of its
    /// list, off the UI thread, and answers with what the server says of it or why none took it
    let uploadToMediaServers (model: Model) (account: AuthorId) (media: ClipboardMedia.Media) (answer: Result<Blossom.BlobDescriptor, string> -> Msg) =
        let mediaServers = sessionOf account model |> Option.map _.Settings.MediaServers |> Option.defaultValue (MediaServers.init ())
        match secretOf account model, MediaServers.servers mediaServers with
        | None, _ ->
            Cmd.ofMsg (answer (Error "the account has no secret key here, and uploads are signed with it"))
        | Some _, [] when MediaServers.isSearching mediaServers ->
            Cmd.ofMsg (answer (Error "the list of media servers has not come from your relays yet: try again in a moment"))
        | Some _, [] ->
            Cmd.ofMsg (answer (Error "there is no media server to upload it to: add one in Settings > Media"))
        | Some secret, servers ->
            UICmd.ofAsyncEither
                (fun () -> uploadMedia secret servers media.ContentType media.Bytes) ()
                answer
                (fun ex -> answer (Error ex.Message))

    /// The relays answered for the account's lists, or took too long: they can be changed now
    let accountListsSearched (account: AuthorId) =
        Cmd.batch [
            Cmd.ofMsg (toMediaServers account MediaServers.SearchEnded)
            Cmd.ofMsg (toFollows account Follows.SearchEnded)
            Cmd.ofMsg (toAccountRelays account AccountRelays.SearchEnded)
            Cmd.ofMsg (toMessageRelays account RelayTagList.SearchEnded)
            Cmd.ofMsg (toSearchRelays account RelayTagList.SearchEnded)
            Cmd.ofMsg (toMutes account MuteEditor.SearchEnded)
            Cmd.ofMsg (BookmarksMsg (account, Bookmarks.SearchEnded))
            Cmd.ofMsg (toTagFeeds account TagFeeds.SearchEnded)
            Cmd.ofMsg (toProfileEditor account ProfileEditor.SearchEnded)
            Cmd.ofMsg (SettingsMsg (account, Settings.ProfileMsg (Author.SearchEnded account))) ]

    /// What a delivery shows besides the status, on the page of the account that published it:
    /// StatusMessage is not drawn yet
    let private deliveryShown (delivery: Delivery) =
        let account = delivery.Author
        let status = deliveryStatus delivery
        if delivery.What = mediaServersWhat then
            Cmd.ofMsg (toMediaServers account (MediaServers.DeliveryChanged status))
        elif delivery.What = followListWhat then
            Cmd.ofMsg (toFollows account (Follows.DeliveryChanged status))
        elif delivery.What = relayListWhat then
            Cmd.ofMsg (toAccountRelays account (AccountRelays.DeliveryChanged status))
        elif delivery.What = profileWhat then
            Cmd.ofMsg (toProfileEditor account (ProfileEditor.DeliveryChanged status))
        elif delivery.What = messageRelaysWhat then
            Cmd.ofMsg (toMessageRelays account (RelayTagList.DeliveryChanged status))
        elif delivery.What = searchRelaysWhat then
            Cmd.ofMsg (toSearchRelays account (RelayTagList.DeliveryChanged status))
        elif delivery.What = muteListWhat then
            Cmd.ofMsg (toMutes account (MuteEditor.DeliveryChanged status))
        elif delivery.What = bookmarksWhat then
            Cmd.ofMsg (BookmarksMsg (account, Bookmarks.DeliveryChanged status))
        elif delivery.What = tagFeedWhat then
            Cmd.ofMsg (toTagFeeds account (TagFeeds.DeliveryChanged status))
        else
            Cmd.none

    /// Publishes a change of one of the account's lists that hold items privately (NIP-51): its
    /// mute list or its bookmarks, with its private items encrypted for it alone. To the shared
    /// relays and the account's write relays (publishEvent's outbox), where its other clients look
    /// for it. `shown` tells its page what became of it.
    let publishPrivateList (model: Model) (account: AuthorId) (kind: Kind) (what: string) (shown: string -> Msg) (change: PrivateList.Change) =
        match accountOf account model with
        | Some { SecretKey = Some secret } ->
            let enabledRelays = model.AppSettings.Relays.Relays |> List.filter _.Enabled |> List.map _.Url
            let notSent = Cmd.ofMsg (shown "Not published: there is no relay to send it to.")
            let bits = accountProofOfWork account model
            let content = PrivateItems.encrypt secret change.Private
            Cmd.batch [
                if bits > 0 then
                    Cmd.ofMsg (shown $"Computing its proof of work ({bits} bits) before publishing it…")
                publish model account what (ReplaceableList (kind, change.Public, content, change.PublishedAt)) bits enabledRelays notSent
            ]
        | _ ->
            Cmd.ofMsg (shown "Not published: the account has no secret key here.")

    /// This part's messages: `AppUpdate.update` sends it only those
    let update (msg: Msg) (model: Model) : Model * Cmd<Msg> =
        match msg with
        | EventSent (eventId, delivery) ->
            { model with Deliveries = model.Deliveries |> Map.add (EventId.toHex eventId) delivery },
            Cmd.batch [ Cmd.ofMsg (SetStatusMessage (deliveryStatus delivery)); deliveryShown delivery ]
        | MinePublication (what, secret, publication, bits, extraRelays, onFailure) ->
            let id = model.NextMiningId
            let cancellation = new Threading.CancellationTokenSource()
            let work = { Id = id; What = what; Bits = bits; Account = SecretKey.getPubKey secret; Cancellation = cancellation }
            let withClient = namesClient work.Account model
            // The miner waits for its threads: not on the UI thread
            let mine () = async {
                do! Async.SwitchToThreadPool ()
                return
                    try Some (signPublication secret bits withClient cancellation.Token publication)
                    with :? OperationCanceledException -> None
            }
            let mined signed = PublicationMined (id, what, signed, extraRelays, onFailure)
            { model with Mining = model.Mining @ [ work ]; NextMiningId = id + 1 },
            UICmd.ofAsyncEither mine () mined (fun error ->
                eprintfn "The proof of work of a %s failed: %s" (what.ToLower()) error.Message
                mined None)
        | PublicationMined (id, what, signed, extraRelays, onFailure) ->
            let work = model.Mining |> List.tryFind (fun work -> work.Id = id)
            work |> Option.iter (fun work -> work.Cancellation.Dispose())
            let model = { model with Mining = model.Mining |> List.filter (fun work -> work.Id <> id) }
            match signed, work with
            | Some event, _ ->
                model, publishEvent model what event extraRelays onFailure
            // Canceled: a note goes back to the compose box, and a list's page says so
            | None, Some work when isAccount work.Account model ->
                let account = work.Account
                let toMediaServers, toFollows, toAccountRelays, toProfileEditor, toMessageRelays, toSearchRelays =
                    toMediaServers account, toFollows account, toAccountRelays account, toProfileEditor account,
                    toMessageRelays account, toSearchRelays account
                if what = mediaServersWhat then
                    model, Cmd.ofMsg (toMediaServers (MediaServers.DeliveryChanged "Not published: its proof of work was canceled."))
                elif what = followListWhat then
                    model, Cmd.ofMsg (toFollows (Follows.DeliveryChanged "Not published: its proof of work was canceled. Your relays still have the list before this change."))
                elif what = relayListWhat then
                    model, Cmd.ofMsg (toAccountRelays (AccountRelays.DeliveryChanged "Not published: its proof of work was canceled. Your relays still have the list before this change."))
                elif what = messageRelaysWhat then
                    model, Cmd.ofMsg (toMessageRelays (RelayTagList.DeliveryChanged "Not published: its proof of work was canceled. Your relays still have the list before this change."))
                elif what = searchRelaysWhat then
                    model, Cmd.ofMsg (toSearchRelays (RelayTagList.DeliveryChanged "Not published: its proof of work was canceled. Your relays still have the list before this change."))
                elif what = tagFeedWhat then
                    model, Cmd.ofMsg (SettingsMsg (account, Settings.TagFeedsMsg (TagFeeds.DeliveryChanged "Not published: its proof of work was canceled. Your relays still have your tag feeds before this change.")))
                elif what = profileWhat then
                    model, Cmd.ofMsg (toProfileEditor (ProfileEditor.DeliveryChanged "Not published: its proof of work was canceled. Your relays still have your profile before this change."))
                else
                    model, onFailure
            | None, _ ->
                model, Cmd.none
        // A gift wrap of a private message sent from here: delivered once a relay of the member's
        // took it, not delivered once all refused it
        | PublishResult (relayUrl, eventId, accepted, reason) when model.MessageWraps.ContainsKey (EventId.toHex eventId) ->
            let key = EventId.toHex eventId
            let wrap = model.MessageWraps[key]
            let relay = NdkClient.relayKey relayUrl |> Option.defaultValue relayUrl
            let changed delivery = Cmd.ofMsg (MessagesMsg (wrap.Account, Messages.DeliveryChanged (wrap.Message, wrap.Member, delivery)))
            if not (wrap.Relays.Contains relay) then
                model, Cmd.none
            elif accepted then
                { model with MessageWraps = Map.remove key model.MessageWraps }, changed Messages.Delivered
            else
                let refused = { wrap with Refused = wrap.Refused.Add relay; LastRefusal = Some $"{relayUrl}: {reason}" }
                if refused.Refused.Count >= refused.Relays.Count then
                    let reason =
                        if refused.Relays.Count = 1 then $"their relay refused it ({refused.LastRefusal.Value})"
                        else $"their {refused.Relays.Count} relays refused it (last, {refused.LastRefusal.Value})"
                    { model with MessageWraps = Map.remove key model.MessageWraps }, changed (Messages.NotDelivered reason)
                else
                    { model with MessageWraps = Map.add key refused model.MessageWraps }, Cmd.none

        | PublishResult (relayUrl, eventId, accepted, reason) ->
            let key = EventId.toHex eventId
            let relay = NdkClient.relayKey relayUrl |> Option.defaultValue relayUrl
            match model.Deliveries |> Map.tryFind key with
            | Some delivery when delivery.Relays.Contains relay ->
                let answered =
                    if accepted then
                        { delivery with
                            Accepted = delivery.Accepted.Add relay
                            Refused = delivery.Refused.Remove relay }
                    elif delivery.Accepted.Contains relay then
                        delivery
                    else
                        { delivery with
                            Refused = delivery.Refused.Add relay
                            LastRefusal = Some $"{relayUrl}: {reason}" }
                // Forgotten once every relay has answered
                let deliveries =
                    if answered.Accepted.Count + answered.Refused.Count >= answered.Relays.Count then
                        model.Deliveries |> Map.remove key
                    else
                        model.Deliveries |> Map.add key answered
                { model with Deliveries = deliveries },
                Cmd.batch [ Cmd.ofMsg (SetStatusMessage (deliveryStatus answered)); deliveryShown answered ]
            | _ when not accepted ->
                model, Cmd.ofMsg (SetStatusMessage $"[{relayUrl}] Error: {reason}")
            | _ ->
                model, Cmd.none
        | _ -> model, Cmd.none
