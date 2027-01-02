namespace Nostra.Desktop

open System
open Nostra
open Nostra.Client.Request
open Nostra.Desktop.Domain
open Nostra.Desktop.Infrastructure
open Nostra.Desktop.Store

/// What each feed a column shows asks of the relays (`FeedLoad`): metadata first, then the
/// notes of whom its author follows, asked again when the follow list changes
module AppFeeds =
    open NostrService
    open global.Elmish
    open App

    /// How far back a feed asks for the notes of an author: 2 days
    let private feedStart () = DateTime.UtcNow.AddDays(-2.0)

    /// The newest note a feed lists (held back while it is scrolled down too), or `feedStart`:
    /// its subscription asks for what came since, of the authors the relays answered for
    let private latestOf (feed: FeedOf) (model: Model) =
        let newest =
            Feed.feedList feed model.Home.Feed
            |> Option.map (fun list -> [ list.HeldEvents; list.Events ] |> List.choose List.tryHead)
            |> Option.defaultValue []
        match newest with
        | [] -> feedStart ()
        | newest -> newest |> List.map _.CreatedAt |> List.max

    /// Whom a feed's subscriptions are for: the account whose feed it is, which Ndk sends them
    /// to the relays of, or the application for another author's
    let private feedOwner (feedOf: AuthorId) (model: Model) =
        if isAccount feedOf model then Some feedOf else None

    /// Subscribes a feed to the notes and reposts of its author and whom they follow, in place
    /// of the subscription made before: relays would send every note twice. It asks for what came
    /// since the feed's newest note of the authors the relays answered for, and for the last 2
    /// days of the others (`FeedLoad.notesSince`).
    let private subscribeFeedNotes (load: FeedLoad) (model: Model) =
        load.Notes |> Option.iter (fun subscription -> NdkClient.unsubscribe subscription model.Ndk)
        let authors = load |> FeedLoad.notesSince (feedStart ()) (latestOf (Follows load.FeedOf) model)
        { load with Notes = subscribeEventsOnly model.Ndk (feedOwner load.FeedOf model) authors }

    /// Whom an author follows: an account's list as the app has it, else the one Ndk holds
    let private followsOf (author: AuthorId) (model: Model) =
        match accountOf author model with
        | Some account when not account.Following.IsEmpty -> account.Following
        | _ -> NdkClient.tryUser author model.Ndk |> Option.map _.Contacts |> Option.defaultValue []

    /// Fills a feed a column shows with what Ndk stored of its author and whom they follow, and
    /// subscribes it to their notes, metadata first: once Ndk holds their profiles and relay
    /// lists (`MetadataEoseReceived`), or at once when it holds them all. A load made before for
    /// the feed, for an earlier follow list, is closed.
    let private startFeed (feedOf: AuthorId) (contacts: AuthorId list) (model: Model) =
        let key = AuthorId.toHex feedOf
        model.Feeds |> Map.tryFind key |> Option.iter (fun load ->
            load.Notes |> Option.iter (fun subscription -> NdkClient.unsubscribe subscription model.Ndk)
            load.Metadata |> Option.iter (fun subscription -> NdkClient.unsubscribe subscription model.Ndk))
        // Its list lists their notes from now on
        let feed, _ = Feed.update (Feed.FeedAuthors (feedOf, contacts)) model.Home.Feed
        let model = { model with Home = { model.Home with Feed = feed } }
        let users = NdkClient.users model.Ndk
        // The authors whose profile or relay list Ndk does not hold yet
        let authorsNeedingMetadata =
            feedOf :: contacts
            |> List.filter (fun contact ->
                match users |> Map.tryFind (AuthorId.toBytes contact) with
                | Some user -> user.Profile.IsNone || user.Relays.IsEmpty
                | None -> true)
            |> List.distinctBy AuthorId.toBytes
        // The stored notes of the contacts, newest first. The feed does not show replies, so they
        // do not count against the limit. Without contacts, the filter would ask for everyone's.
        let authors = feedOf :: contacts
        let storedNotes =
            NdkClient.query [ Filter.all |> Filter.kinds [ Kind.Text; Kind.Repost ] |> Filter.authors authors ] model.Ndk
            |> List.filter (isReply >> not)
            |> List.truncate 200  // Limit to avoid overwhelming the UI
        let storedNoteCmds =
            storedNotes |> List.map (fun event -> Cmd.ofMsg (HomeMsg (Home.FeedMsg (Feed.EventReceived (toFeedEvent [] event)))))
        // The authors the relays answered for before, still listed: the feed dropped the others' notes
        let listed = authors |> List.map AuthorId.toHex |> Set.ofList
        let answered =
            model.Feeds |> Map.tryFind key |> Option.map _.Answered |> Option.defaultValue []
            |> List.filter (fun author -> listed.Contains (AuthorId.toHex author))
        let load = { FeedOf = feedOf; Follows = contacts; Answered = answered; Notes = None; Metadata = subscribeMetadataOnly model.Ndk (feedOwner feedOf model) authorsNeedingMetadata }
        let load, status =
            if load.Metadata.IsNone then
                subscribeFeedNotes load model,
                $"Loaded {contacts.Length} contacts, {storedNotes.Length} stored notes. Subscribing to new events..."
            else
                load,
                $"Loaded {contacts.Length} contacts, {storedNotes.Length} stored notes. Fetching metadata for {authorsNeedingMetadata.Length} authors..."
        { model with Feeds = model.Feeds |> Map.add key load }, Cmd.batch (storedNoteCmds @ [ Cmd.ofMsg (SetStatusMessage status) ])

    /// The set of one of an account's tag feeds, as its Settings > Feeds has it: None while its
    /// sets have not come, and once it is deleted
    let tagFeedSet (account: AuthorId) (identifier: string) (model: Model) =
        sessionOf account model |> Option.bind (fun session -> TagFeeds.tryFind identifier session.Settings.TagFeeds)

    /// How many notes of a tag feed are shown at first, of those Ndk stored; each relay sends
    /// `tagFeedAsked` at most
    let private tagFeedShown = 200
    let private tagFeedAsked = 100

    /// Fills a tag feed a column shows with the notes Ndk stored that are tagged with its set's
    /// hashtags (the spam filter's accepted, replies left out), and subscribes it to them, for the
    /// last 2 days: a hashtag added has notes older than the feed's newest. Ndk passes on only what
    /// it had not, which the stored notes read here hold. Without its set yet, it lists nothing
    /// until the set comes (`refreshTagFeeds`). A load made before for the feed is closed.
    let private startTagFeed (feed: FeedOf) (account: AuthorId) (identifier: string) (model: Model) =
        let key = FeedOf.key feed
        model.TagFeeds |> Map.tryFind key |> Option.iter (fun load ->
            load.Notes |> Option.iter (fun subscription -> NdkClient.unsubscribe subscription model.Ndk))
        let title, hashtags =
            match tagFeedSet account identifier model with
            | Some set -> set.Title, set.Hashtags
            | None -> identifier, []
        // Its list lists their notes from now on
        let feedModel, _ = Feed.update (Feed.FeedTags (feed, title, hashtags)) model.Home.Feed
        let model = { model with Home = { model.Home with Feed = feedModel } }
        // Without hashtags, the filter would ask for everyone's notes
        let stored =
            if hashtags.IsEmpty then []
            else
                let notes =
                    NdkClient.query [ Filter.all |> Filter.kinds [ Kind.Text ] |> Filter.tags [ Tag ("t", tagFeedValues hashtags) ] |> Filter.limit (2 * tagFeedShown) ] model.Ndk
                    |> List.filter (isReply >> not)
                NdkClient.accepted notes model.Ndk |> List.truncate tagFeedShown
        let load = { Feed = feed; Hashtags = hashtags; Notes = subscribeTagFeed model.Ndk account hashtags (feedStart ()) tagFeedAsked }
        { model with TagFeeds = model.TagFeeds |> Map.add key load },
        Cmd.batch (stored |> List.map (fun event -> Cmd.ofMsg (HomeMsg (Home.FeedMsg (Feed.EventReceived (toFeedEvent [] event))))))

    /// A feed, as a column opens on it: an author's, from whom they follow now (a follow list that
    /// arrives later fills it again, `NostrContactsReceived`), or a tag feed, from its set's hashtags
    let openFeed (feed: FeedOf) (model: Model) =
        match feed with
        | Follows author -> startFeed author (followsOf author model) model
        | Tagged (account, identifier) -> startTagFeed feed account identifier model

    /// Stops a feed, as the last column that showed it closes: its subscriptions close. The feed
    /// dropped its notes (`Feed.withFeeds`).
    let stopFeed (feed: FeedOf) (model: Model) =
        let key = FeedOf.key feed
        match feed with
        | Follows _ ->
            match model.Feeds |> Map.tryFind key with
            | Some load ->
                load.Notes |> Option.iter (fun subscription -> NdkClient.unsubscribe subscription model.Ndk)
                load.Metadata |> Option.iter (fun subscription -> NdkClient.unsubscribe subscription model.Ndk)
                { model with Feeds = model.Feeds |> Map.remove key }
            | None -> model
        | Tagged _ ->
            match model.TagFeeds |> Map.tryFind key with
            | Some load ->
                load.Notes |> Option.iter (fun subscription -> NdkClient.unsubscribe subscription model.Ndk)
                { model with TagFeeds = model.TagFeeds |> Map.remove key }
            | None -> model

    /// After an account's tag feeds changed: each of its tag feeds a column shows starts again
    /// when its set's hashtags or title changed, or came. A set that is gone once the account's
    /// relays answered (deleted here or elsewhere, or never found) no longer shows in its Home,
    /// which shows the accounts it follows.
    let refreshTagFeeds (account: AuthorId) (model: Model) =
        let stale =
            model.TagFeeds
            |> Map.toList
            |> List.choose (fun (_, load) ->
                match load.Feed with
                | Tagged (owner, identifier) when AuthorId.equals owner account ->
                    let title = Feed.feedList load.Feed model.Home.Feed |> Option.bind _.Title
                    match tagFeedSet account identifier model with
                    | Some set when set.Hashtags <> load.Hashtags || title <> Some set.Title -> Some (load.Feed, identifier)
                    | _ -> None
                | _ -> None)
        let model, cmds =
            stale |> List.fold (fun (model, cmds) (feed, identifier) ->
                let model, cmd = startTagFeed feed account identifier model
                model, cmd :: cmds) (model, [])
        let searched =
            sessionOf account model |> Option.exists (fun session -> session.Settings.TagFeeds.Status = AccountList.Searched)
        let gone =
            match Home.homeFeedOf account model.Home with
            | Some identifier when searched && (tagFeedSet account identifier model).IsNone -> [ Cmd.ofMsg (HomeMsg (Home.ChooseFeed (account, None))) ]
            | _ -> []
        model, Cmd.batch (List.rev cmds @ gone)

    /// This part's messages: `AppUpdate.update` sends it only those
    let update (msg: Msg) (model: Model) : Model * Cmd<Msg> =
        match msg with
        | NostrContactsReceived (author, contacts) ->
            // A feed a column shows lists whom its author follows now: what Ndk stored of them,
            // then the relays, metadata first. Another author's feed has this list from Ndk.
            let refill (model: Model) =
                if model.Feeds.ContainsKey (AuthorId.toHex author) then startFeed author contacts model
                else model, Cmd.none
            match sessionOf author model with
            | Some session ->
                // Update DomainStore with contacts
                let newStore = DomainStore.setContacts author contacts model.Store

                // The account follows them: its cards mark them, its author pages say so
                let newNav =
                    model.Navigation |> Navigation.updateAccount author (fun account -> { account with Following = contacts })

                // The profiles Ndk already holds of the contacts, from its event store or from relays
                let users = NdkClient.users model.Ndk
                let storedProfileCmds =
                    contacts
                    |> List.choose (fun contact ->
                        users
                        |> Map.tryFind (AuthorId.toBytes contact)
                        |> Option.bind _.Profile
                        |> Option.map (fun profile -> Cmd.ofMsg (StoredProfileLoaded (contact, profile))))

                let model, feedCmd = refill { model with Store = newStore; Navigation = newNav }

                // The follow lists of the contacts, which Ndk keeps for the web of trust of the
                // spam filter. Each is asked for once per account. The account's own list is
                // left to its own subscription: Ndk passes an event on only once.
                let followListsToAsk =
                    contacts
                    |> List.filter (fun contact -> not (AuthorId.equals contact author))
                    |> List.distinctBy AuthorId.toBytes
                    |> List.filter (fun contact -> not (session.FollowListsAsked.Contains (AuthorId.toHex contact)))
                fetchFollowLists model.Ndk (Some author) followListsToAsk
                let followListsAsked =
                    followListsToAsk |> List.fold (fun asked contact -> Set.add (AuthorId.toHex contact) asked) session.FollowListsAsked

                mapSession author (fun session -> { session with FollowListsAsked = followListsAsked }) model,
                // The Articles page shown asks again, of whom the account follows now: at startup
                // the list arrives after the page asked
                let articlesCmd =
                    if Home.showsPage author ArticlesPage model.Home then Cmd.ofMsg (ArticlesWanted (author, None))
                    else Cmd.none
                Cmd.batch (storedProfileCmds @ [ feedCmd; articlesCmd ])
            | None -> refill model
        | MetadataEoseReceived subscriptionId ->
            // A feed's metadata came: now its notes are asked for
            match model.Feeds |> Map.tryFindKey (fun _ load -> load.Metadata = Some subscriptionId) with
            | Some key ->
                let load = model.Feeds[key]
                let load = subscribeFeedNotes { load with Metadata = None } model
                { model with Feeds = model.Feeds |> Map.add key load },
                Cmd.ofMsg (SetStatusMessage $"Metadata loaded, subscribing to events from {load.Follows.Length} authors...")
            | None ->
                // Unknown subscription, ignore
                model, Cmd.none
        | FeedNotesAnswered subscriptionId ->
            // Every relay sent what it holds of the authors a feed's notes' subscription asked
            // for: a later one asks only for what came since its newest note. One closed before
            // matches no load.
            let answer (load: FeedLoad) =
                if load.Notes = Some subscriptionId then { load with Answered = load.FeedOf :: load.Follows } else load
            { model with Feeds = model.Feeds |> Map.map (fun _ load -> answer load) }, Cmd.none
        | _ -> model, Cmd.none
