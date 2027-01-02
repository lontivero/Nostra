namespace Nostra.Desktop

open System
open System.Net.Http
open Nostra
open Nostra.Client
open Nostra.Client.Request
open Thoth.Json.Net

module NostrService =

    let parseAuthorId (query: string) : Result<AuthorId, string> =
        let query = query.Trim()
        if query.StartsWith("npub") then
            match Shareable.decodeNpub query with
            | Some author -> Ok author
            | None -> Error "Invalid npub format"
        else
            match AuthorId.parse query with
            | Ok author -> Ok author
            | Error e -> Error e

    let formatAuthorId (author: AuthorId) =
        Shareable.encodeNpub author

    let authorIdToBytes (author: AuthorId) =
        AuthorId.toBytes author

    type NostrUpdate =
        | NoteEvent of FeedEvent
        /// A repost: the feed item that shows it, and the note it reposts
        | RepostEvent of FeedEvent * NoteRepost
        | ReactionEvent of Reaction
        | ZapEvent of Zap
        | ProfileEvent of AuthorId * Nostra.Profile
        | ContactsEvent of AuthorId * AuthorId list
        | RelayListEvent of AuthorId * string list
        /// An author's list of Blossom servers (BUD-03): Settings > Media reads the account's
        | MediaServersEvent of AuthorId
        /// An author asks for events of theirs to be deleted (NIP-09)
        | DeletionEvent of AuthorId * EventId list
        | OtherEvent

    let isNote (event: Event) =
        event.Kind = Kind.Text || event.Kind = Kind.Repost

    /// Whether a note can show the event when it quotes it: a note, a highlight (NIP-84), a
    /// comment (NIP-22) or an article (NIP-23)
    let isQuotable (event: Event) =
        isNote event || event.Kind = Kind.Highlight || event.Kind = Kind.Comment || event.Kind = Kind.Article

    /// Whether a note replies to another. The feed does not show replies.
    let isReply (event: Event) =
        event.Kind = Kind.Text && (ThreadTags.parent event.Tags).IsSome

    /// What a repost (NIP-18) shares, for the note it counts for: by its id, its address (an
    /// article's), or both. None when it names neither.
    let repostOf (repost: Event) : NoteRepost option =
        match Repost.sharedEvent repost, Repost.sharedAddress repost with
        | None, None -> None
        | note, address -> Some { Id = repost.Id; Note = note; Address = address; Author = repost.PubKey; CreatedAt = repost.CreatedAt }

    /// The first value of an event's first tag with this name
    let private tagValue (name: string) (event: Event) =
        event.Tags |> List.tryPick (function Tag (key, value :: _) when key = name && value <> "" -> Some value | _ -> None)

    /// A reaction (NIP-25), for the note it reacts to (`Reaction.reactedEvent`) and its address
    /// when it has one (an article): some name an article by its address alone. None when it
    /// names neither.
    let reactionOf (reaction: Event) : Reaction option =
        match Nostra.Reaction.reactedEvent reaction, Nostra.Reaction.reactedAddress reaction with
        | None, None -> None
        | note, address ->
            Some { Id = reaction.Id
                   Note = note
                   Author = reaction.PubKey
                   Content = reaction.Content
                   EmojiPicture = Nostra.Reaction.emojiPicture reaction
                   CreatedAt = reaction.CreatedAt
                   Address = address }

    /// A zap (NIP-57) of a note, from its receipt (`Zap.ofReceipt`), by the note's id, its address
    /// (an article's), or both: None for a zap of a profile, or one that does not say how much
    let zapOf (receipt: Event) : Zap option =
        let zap = Nostra.Zap.ofReceipt receipt
        // A zap of a profile counts for no note, but the zap dialog waits for it
        match zap.AmountMillisats with
        | None -> None
        | Some millisats ->
            Some { Id = receipt.Id
                   Note = zap.Event
                   Address = zap.Address
                   Sender = zap.Sender
                   Sats = millisats / 1000L
                   Comment = zap.Comment
                   CreatedAt = receipt.CreatedAt
                   Invoice = zap.Invoice
                   Receipter = receipt.PubKey }

    /// A feed item for a note, seen on the given relays. A repost's content is the reposted
    /// note in JSON, so its item shows a reference to that note instead, which the feed draws
    /// as a quote (a generic repost's too, of an article). An article's is its Markdown without the HTML some put in it (NIP-23 allows none).
    let toFeedEvent (relays: string list) (event: Event) : FeedEvent = {
        Id = event.Id
        Author = event.PubKey
        AuthorName = None
        Content =
            if Repost.isKind event.Kind then
                Repost.sharedEvent event
                |> Option.map (fun eventId -> "nostr:" + Shareable.encodeNote eventId)
                |> Option.defaultValue ""
            elif event.Kind = Kind.Article then
                Article.text event.Content
            else
                event.Content
        CreatedAt = event.CreatedAt
        Kind = event.Kind
        // A repost's "e" tag names the note it reposts, not a parent
        ReplyTo = if event.Kind = Kind.Text || event.Kind = Kind.Comment then ThreadTags.parent event.Tags else None
        Relays = relays
        RawJson = Event.Encode.event event |> Encode.toString 2
        ProofOfWork = Event.proofOfWork event
        Media = Content.mediaOf event.Tags
        Emoji = CustomEmoji.ofTags event.Tags
        Hashtags =
            event.Tags
            |> List.choose (function Tag ("t", hashtag :: _) when hashtag <> "" -> Some (hashtag.ToLowerInvariant()) | _ -> None)
            |> List.distinct
        Root = if event.Kind = Kind.Text || event.Kind = Kind.Comment then ThreadTags.root event.Tags else None
        Article = if event.Kind = Kind.Article then Some (Article.ofTags event.Tags) else None
        ReplyToAddress = if event.Kind = Kind.Comment then tagValue "a" event else None
        RootAddress = if event.Kind = Kind.Comment then tagValue "A" event else None
        RepostedAddress = Repost.sharedAddress event
    }

    /// The event a repost (NIP-18: of a text note, kind 6, or a generic repost, kind 16) holds in
    /// its content, when it is the one the repost names and its signature holds
    /// (`Repost.heldEvent`), as a feed item: its card draws it without asking relays for it. Seen
    /// on no relay yet.
    let heldByRepost (repost: FeedEvent) : FeedEvent option =
        if not (Repost.isKind repost.Kind) then None
        else
            Decode.fromString Event.Decode.event repost.RawJson
            |> Result.toOption
            |> Option.bind Repost.heldEvent
            |> Option.map (toFeedEvent [])

    /// The code other apps know an event of the feed by (`Shareable.codeFor`), with two of the
    /// relays it was seen on
    let codeOf (event: FeedEvent) =
        // An addressable event is named by its "d" tag, which a FeedEvent keeps in its JSON only
        let identifier () =
            Decode.fromString Event.Decode.event event.RawJson
            |> Result.toOption
            |> Option.bind (fun signed -> signed.Tags |> List.tryPick (function Tag ("d", identifier :: _) -> Some identifier | _ -> None))
            |> Option.defaultValue ""
        Shareable.codeFor event.Id event.Kind (Some event.Author) identifier (List.truncate 2 event.Relays)

    /// What an event received from Ndk means to the app
    let classifyEvent (relayUrl: string) (event: Event) : NostrUpdate =
        match event.Kind with
        | Kind.Metadata ->
            match Decode.fromString Profile.Decode.profile event.Content with
            | Ok profile -> ProfileEvent (event.PubKey, profile)
            | Error _ -> OtherEvent
        | Kind.Contacts ->
            ContactsEvent (event.PubKey, FollowList.follows event.Tags |> List.map _.Author)
        | Kind.RelayList ->
            RelayListEvent (event.PubKey, RelayList.relays event.Tags |> List.map _.Url)
        | Kind.BlossomServerList ->
            MediaServersEvent event.PubKey
        | Kind.Text ->
            NoteEvent (toFeedEvent [relayUrl] event)
        // A comment (NIP-22) shows as a reply to the event it answers, by its id or its address
        // (an article's). Some clients (Ditto) answer notes with comments, although NIP-22 asks
        // for NIP-10 replies. One that answers no event (a web page) has no place in a thread,
        // nor in the feed.
        | Kind.Comment ->
            let item = toFeedEvent [relayUrl] event
            if item.ReplyTo.IsSome || item.ReplyToAddress.IsSome then NoteEvent item else OtherEvent
        // Only asked for by id, as the quote of a note: its content is the highlighted text
        | Kind.Highlight ->
            NoteEvent (toFeedEvent [relayUrl] event)
        // Asked for by id, as a quote or a thread, and by author, for the list of their articles
        | Kind.Article ->
            NoteEvent (toFeedEvent [relayUrl] event)
        // A generic repost is asked for by the list of articles alone: of an article
        | Kind.Repost | Kind.GenericRepost ->
            let item = toFeedEvent [relayUrl] event
            match repostOf event with
            | Some repost -> RepostEvent (item, repost)
            | None -> NoteEvent item
        | Kind.Reaction ->
            reactionOf event |> Option.map ReactionEvent |> Option.defaultValue OtherEvent
        | Kind.ZapReceipt ->
            zapOf event |> Option.map ZapEvent |> Option.defaultValue OtherEvent
        | Kind.Delete ->
            DeletionEvent (event.PubKey, Tag.findEvents event.Tags)
        | _ -> OtherEvent

    /// The kinds of events that tell someone something (see `notificationOf`): replies, quotes
    /// and mentions (notes), comments (NIP-22), reposts (NIP-18: of a note, and generic ones, of
    /// an article), reactions, zap receipts, and NIP-04's direct messages. Private messages
    /// (NIP-17) have a page of their own.
    let notificationKinds = [ Kind.Text; Kind.Comment; Kind.Repost; Kind.GenericRepost; Kind.Reaction; Kind.ZapReceipt; Kind.Encrypted ]

    /// Whether an event may tell someone something: it is of a notification kind, and tags
    /// someone ("p"). Cheaper than `notificationOf`, which it comes before.
    let mayNotify (event: Event) =
        List.contains event.Kind notificationKinds
        && event.Tags |> List.exists (function Tag ("p", _ :: _) -> true | _ -> false)

    // The note of the account a note quotes (NIP-18): a "q" tag that names the account as the
    // quoted note's author, or names no author. A "q" tag of an addressable event names it by
    // its address, which is not a note (see quotedAddressOf).
    let private quotedNoteOf (accountHex: string) (event: Event) =
        event.Tags
        |> List.tryPick (function
            | Tag ("q", quoted :: rest) ->
                match List.tryItem 1 rest with
                | Some author when not (String.IsNullOrWhiteSpace author) && author.ToLowerInvariant() <> accountHex -> None
                | _ -> EventId.parse quoted |> Result.toOption
            | _ -> None)

    // The address of the account's event (an article) a note quotes by its naddr (NIP-18): a
    // "q" tag of an address whose author is the account, written as `Event.address` writes it
    let private quotedAddressOf (account: AuthorId) (event: Event) =
        event.Tags
        |> List.tryPick (function
            | Tag ("q", quoted :: _) ->
                Event.parseAddress quoted
                |> Option.filter (fun (_, author, _) -> AuthorId.equals author account)
                |> Option.map (fun (kind, author, identifier) -> Event.address kind author identifier)
            | _ -> None)

    /// What an event of someone else's tells the account it tags ("p"), seen on `relays`:
    /// - a note that replies (NIP-10) to the account's note or in a thread it is in, that quotes
    ///   its note or its article (by nevent or naddr), or that only names it; a comment (NIP-22);
    /// - a repost of its note, or a generic one of its article (`Repost.sharedAuthor`);
    /// - a reaction to its note: NIP-25 makes the last "p" tag the reacted note's author, and
    ///   reactions also copy the other "p" tags of the note;
    /// - a zap of its note or of the account: the receipt's "p" tag names who was paid, and its
    ///   author is the zap's server, not who paid;
    /// - a direct message (NIP-04).
    /// None for the account's own events, and for those that do not tag it. A repost, a reaction
    /// or a zap of an article names its address too (`AboutAddress`).
    let notificationOf (relays: string list) (account: AuthorId) (event: Event) : Notification option =
        let accountHex = AuthorId.toHex account
        let tagged = event.Tags |> List.choose (function Tag ("p", key :: _) -> Some (key.ToLowerInvariant()) | _ -> None)
        let notification from about address action =
            Some { Id = event.Id; From = from; CreatedAt = event.CreatedAt; About = about; AboutAddress = address; Action = action }
        let byOthers = not (AuthorId.equals event.PubKey account)
        if not (List.contains accountHex tagged) then None
        else
            match event.Kind with
            | Kind.Text when byOthers ->
                let note = toFeedEvent relays event
                match note.ReplyTo, quotedNoteOf accountHex event, quotedAddressOf account event with
                | Some parent, _, _ -> notification (Some event.PubKey) (Some parent) None (Replied note)
                | None, Some quoted, _ -> notification (Some event.PubKey) (Some quoted) None (Quoted note)
                | None, None, Some address -> notification (Some event.PubKey) None (Some address) (Quoted note)
                | None, None, None -> notification (Some event.PubKey) None None (Mentioned note)
            | Kind.Comment when byOthers ->
                let note = toFeedEvent relays event
                notification (Some event.PubKey) note.ReplyTo None (Commented note)
            | Kind.Repost | Kind.GenericRepost when byOthers && Repost.sharedAuthor event |> Option.exists (AuthorId.equals account) ->
                Repost.sharedEvent event
                |> Option.bind (fun note -> notification (Some event.PubKey) (Some note) (Repost.sharedAddress event) Reposted)
            | Kind.Reaction when byOthers && Nostra.Reaction.reactedAuthor event |> Option.exists (AuthorId.equals account) ->
                reactionOf event
                |> Option.bind (fun reaction -> reaction.Note |> Option.bind (fun note -> notification (Some event.PubKey) (Some note) reaction.Address (Reacted (NoteInteractions.emoji reaction, reaction.EmojiPicture))))
            | Kind.ZapReceipt ->
                let zap = Nostra.Zap.ofReceipt event
                match zap.AmountMillisats with
                | Some millisats when not (zap.Sender |> Option.exists (AuthorId.equals account)) ->
                    notification zap.Sender zap.Event zap.Address (Zapped (millisats / 1000L, zap.Comment))
                | _ -> None
            | Kind.Encrypted when byOthers -> notification (Some event.PubKey) None None DirectMessage
            | _ -> None

    let private newSubscriptionId (prefix: string) =
        let guidStr = Guid.NewGuid().ToString("N")
        $"{prefix}-{guidStr[..7]}"

    /// Subscriptions that only fetch stored events. They are closed once every relay has
    /// answered, so Ndk neither keeps them open nor replays them to relays that connect later.
    let private oneShotPrefixes = [ "metadata-"; "search-"; "profile-"; "fetch-"; "lookup-"; "notes-"; "follows-"; "notified-"; "bookmarked-"; "quoted-"; "info-"; "message-relays-" ]

    let isOneShot (subscriptionId: SubscriptionId) =
        oneShotPrefixes |> List.exists (fun (prefix: string) -> subscriptionId.StartsWith prefix)

    // What each kind of subscription is for, by the prefix of its id (see newSubscriptionId). The
    // longer prefix first: "account-metadata-" before "metadata-".
    let private purposes = [
        "account-metadata-", "The account's profile, follow list, relay list, media servers, message relays, search relays, mute list, bookmarks and tag feeds"
        "metadata-", "The profiles and relay lists of the accounts followed"
        "events-", "The home feed: notes and reposts of the accounts followed"
        "follows-", "The follow lists of the accounts followed, for the web of trust"
        "profile-", "Profiles the app needs"
        "fetch-", "Events the app needs"
        "thread-", "The thread shown: the note, its replies, reposts, reactions and zaps"
        "counts-", "What was done with the notes on screen, which their cards count: replies, comments, reposts, reactions and zaps"
        "info-", "The note whose info is shown, to learn which relays have it"
        "author-", "The author whose page is shown"
        NdkClient.relayFeedPrefix + "-", "The notes this relay has, whoever posted them: the spam filter hides none of them"
        "notes-", "A list of notes: an author's, a hashtag's, or the articles of the accounts followed"
        "tags-", "A tag feed: the notes tagged with its hashtags, whoever wrote them"
        "lookup-", "What Search looks for"
        "search-", "What Search looks for in what notes and profiles say (NIP-50), on the search relays"
        "notifications-", "The account's notifications: replies, comments, quotes, mentions, reposts, reactions and zaps"
        "messages-", "The account's private messages (NIP-17) and direct messages (NIP-04): a relay may want a login for them"
        "message-relays-", "The relays the members of a room receive private messages on, to send them a message"
        "notified-", "The notes notifications are about"
        "bookmarked-", "The notes the account bookmarked"
        "quoted-", "The articles notes quote by their address (naddr)"
        "reactions-", "The account's own reactions, and its deletions of them"
        "zap-receipts-", "The receipt of the invoice the zap dialog shows, on the relays its zap request names"
        Nostra.Ndk.Subscriptions.relayListsSubscription, "The relay lists (NIP-65) of the authors the outbox model routes subscriptions by, which Ndk lacked"
    ]

    /// What one of the app's subscriptions is for, in words, from its id
    let subscriptionPurpose (subscriptionId: SubscriptionId) =
        purposes |> List.tryPick (fun (prefix, purpose) -> if subscriptionId.StartsWith prefix then Some purpose else None)

    /// The subscription of the follow lists of the authors an account follows: Ndk keeps them for
    /// the account's web of trust (spam-rules.cel's `author.followers`), and the app shows nothing of them
    let isFollowListsSubscription (subscriptionId: SubscriptionId) =
        subscriptionId.StartsWith "follows-"

    /// Asks once for the latest follow list of each of these authors
    let fetchFollowLists (ndk: NdkClient.NdkClient) (account: AuthorId option) (authors: AuthorId list) =
        if not authors.IsEmpty then
            let filter = Filter.all |> Filter.contacts |> Filter.authors authors
            NdkClient.subscribe account (newSubscriptionId "follows") [ filter ] ndk

    /// How many of its latest reactions, and of its deletion requests, the account's are asked for
    let ownReactionsWanted = 500

    /// The account's own reactions (NIP-25) and deletion requests (NIP-09): the note cards mark
    /// the notes it reacted to, and a reaction it deleted must not count. Kept open until Ndk
    /// removes the account, as the account's other subscriptions: those made in another client
    /// arrive too. Those Ndk stored already are read from Ndk: relays send them again, and Ndk
    /// ignores them.
    let subscribeOwnReactions (ndk: NdkClient.NdkClient) (account: AuthorId) =
        let own kind = Filter.all |> Filter.kinds [ kind ] |> Filter.authors [ account ] |> Filter.limit ownReactionsWanted
        NdkClient.subscribe (Some account) (newSubscriptionId "reactions") [ own Kind.Reaction; own Kind.Delete ] ndk

    let isMetadataSubscription (subscriptionId: SubscriptionId) =
        subscriptionId.StartsWith "metadata-"

    /// The notes of a thread subscription are for the thread only, not for the feed
    let isThreadSubscription (subscriptionId: SubscriptionId) =
        subscriptionId.StartsWith "thread-"

    /// What a thread shows of a note, which App asks relays for (`subscribeThread`) and reads
    /// from what Ndk holds:
    /// - the replies (comments too, NIP-22), reposts, reactions and zaps that name the note;
    /// - the replies in the rest of its thread, which name the thread's root: those deeper in
    ///   the note's branch do not always name the note. Comments name the root in an "E" tag,
    ///   which relays tell apart from "e": they are asked for by it, the note's own included,
    ///   for when the note is the root;
    /// - the note itself, so that each relay that has it sends it and is listed as one it came
    ///   from (Ndk passes it on only once, but notes every relay that sends it);
    /// - the note it replies to (`parent`), to go up the thread;
    /// - for a thread that starts with an event with an address (an article), the comments that
    ///   name it as their root ("A"), made on any of its versions; and for that event, what names
    ///   its address ("a"): comments, replies, reactions and reposts to any of its versions (NIP-22,
    ///   NIP-25, NIP-18: an article's reposts are generic, kind 16).
    /// `address` is the note's own (`FeedEvent.address`), `rootAddress` its thread's
    /// (`FeedEvent.threadAddress`).
    let threadFilters (note: EventId) (root: EventId option) (parent: EventId option) (address: string option) (rootAddress: string option) =
        let interactionKinds = [Kind.Text; Kind.Comment; Kind.Repost; Kind.GenericRepost; Kind.Reaction; Kind.ZapReceipt]
        let interactions =
            Filter.all
            |> Filter.kinds interactionKinds
            |> Filter.events [note]
        let addressed =
            address |> Option.map (fun address -> Filter.all |> Filter.kinds interactionKinds |> Filter.tags [ Tag ("a", [ address ]) ])
        let scopeComments =
            rootAddress |> Option.map (fun address -> Filter.all |> Filter.kinds [Kind.Comment] |> Filter.tags [ Tag ("A", [ address ]) ])
        let threadReplies =
            root
            |> Option.filter (fun root -> root <> note)
            |> Option.map (fun root -> Filter.all |> Filter.notes |> Filter.events [root])
        let threadComments =
            Filter.all
            |> Filter.kinds [Kind.Comment]
            |> Filter.tags [ Tag ("E", [ EventId.toHex (root |> Option.defaultValue note) ]) ]
        let notes =
            Filter.all |> Filter.ids (note :: Option.toList parent)
        interactions :: notes :: threadComments :: List.choose id [ threadReplies; addressed; scopeComments ]

    /// Subscribes to what a thread shows of a note (`threadFilters`), and keeps the subscription
    /// open so the thread follows what arrives. `relays` are asked too: the ones a pasted nevent
    /// named. `parent` is the note it replies to, unless it is loaded, to go up the thread.
    let subscribeThread (ndk: NdkClient.NdkClient) (account: AuthorId option) (relays: string list) (note: EventId) (root: EventId option) (parent: EventId option) (address: string option) (rootAddress: string option) =
        let subscriptionId = newSubscriptionId "thread"
        NdkClient.subscribeByOutbox account subscriptionId relays (threadFilters note root parent address rootAddress) ndk
        subscriptionId

    /// The subscription of what was done with the notes on screen (see `countsFilters`)
    let isCountsSubscription (subscriptionId: SubscriptionId) =
        subscriptionId.StartsWith "counts-"

    /// What a card counts of a note: what answers, reposts, reacts to or zaps it, by its id
    /// ("e"), and the comments under it at any depth ("E"); for an article, the same by its
    /// address ("a", "A"), which every version shares. Notes whose counts are complete until a
    /// time (`since`) are asked for what came after it only, as Amethyst asks.
    let countsFilters (notes: EventId list) (addresses: string list) (since: DateTime option) =
        let interactionKinds = [ Kind.Text; Kind.Comment; Kind.Repost; Kind.GenericRepost; Kind.Reaction; Kind.ZapReceipt ]
        let withSince filter = match since with Some since -> filter |> Filter.since since | None -> filter
        [ if not notes.IsEmpty then
              Filter.all |> Filter.kinds interactionKinds |> Filter.events notes
              Filter.all |> Filter.kinds [ Kind.Comment ] |> Filter.tags [ Tag ("E", notes |> List.map EventId.toHex) ]
          if not addresses.IsEmpty then
              Filter.all |> Filter.kinds interactionKinds |> Filter.tags [ Tag ("a", addresses) ]
              Filter.all |> Filter.kinds [ Kind.Comment ] |> Filter.tags [ Tag ("A", addresses) ] ]
        |> List.map withSince

    /// Asks for what was done with the notes on screen (`countsFilters`), in place of what the
    /// subscription asked before, if any (made again with its id: relays the outbox model still
    /// routes to stay connected): where the app reads, and where the outbox model says (the read
    /// relays of their authors, and the relays they were seen on). What it brings is held by
    /// Ndk, not stored, unless it concerns the accounts or the authors they follow.
    let subscribeCounts (ndk: NdkClient.NdkClient) (account: AuthorId option) (subscription: SubscriptionId option) (filters: SubscriptionFilter list) =
        let subscriptionId = subscription |> Option.defaultWith (fun () -> newSubscriptionId "counts")
        let options = { Nostra.Ndk.State.SubscriptionOptions.defaults with Outbox = true; Stored = false }
        NdkClient.subscribeWith account subscriptionId options filters ndk
        subscriptionId

    /// The subscription of a note's info page: the note is already shown, so what it brings is not
    let isEventInfoSubscription (subscriptionId: SubscriptionId) =
        subscriptionId.StartsWith "info-"

    /// Asks the relays for a note, so that each relay that has it sends it and is listed as one it
    /// came from. A note loaded from this computer has none until then: the feed asks only for
    /// notes newer than the ones stored. Closed once every relay answered (`isOneShot`): an id
    /// names one event, which a relay that answered will not send again, and a subscription left
    /// open takes one of the few each relay allows. Relays that connect later are not asked.
    let subscribeSeenOn (ndk: NdkClient.NdkClient) (account: AuthorId option) (note: EventId) =
        let subscriptionId = newSubscriptionId "info"
        NdkClient.subscribe account subscriptionId [ Filter.all |> Filter.ids [note] ] ndk
        subscriptionId

    /// The subscription of an author's page. The page reads from Ndk what it shows, so of what
    /// the subscription brings only the profile goes on to the app
    let isAuthorPageSubscription (subscriptionId: SubscriptionId) =
        subscriptionId.StartsWith "author-"

    /// Asks the relays for an author's latest profile, follow list, relay list (NIP-65) and media
    /// server list (BUD-03), for their page. Kept open until the page closes, so that what changes
    /// shows up. `relays` are asked too: the ones a pasted nprofile named.
    let subscribeAuthorPage (ndk: NdkClient.NdkClient) (account: AuthorId option) (relays: string list) (author: AuthorId) =
        let latest kind = Filter.all |> Filter.kinds [kind] |> Filter.authors [author] |> Filter.limit 1
        let subscriptionId = newSubscriptionId "author"
        NdkClient.subscribeOn account subscriptionId relays [ latest Kind.Metadata; latest Kind.Contacts; latest Kind.RelayList; latest Kind.BlossomServerList ] ndk
        subscriptionId

    /// The subscription of a list of notes: what it brings is for that list only
    let isNoteListSubscription (subscriptionId: SubscriptionId) =
        subscriptionId.StartsWith "notes-"

    /// Whether a note is tagged with a hashtag, in a "t" tag, regardless of case
    let hasHashtag (hashtag: string) (event: Event) =
        event.Tags
        |> List.exists (function
            | Tag ("t", value :: _) -> String.Equals(value, hashtag, StringComparison.OrdinalIgnoreCase)
            | _ -> false)

    /// The kinds a list of notes shows: an author's has their reposts (NIP-18, kind 6) too, as the
    /// feed does; a hashtag's does not (a repost carries no hashtag), nor a relay's. A list of
    /// articles has articles alone (NIP-23); the articles of the accounts followed, their
    /// generic reposts of articles too (kind 16).
    let noteListKinds (source: NoteSource) =
        match source with
        | ByAuthor _ -> [ Kind.Text; Kind.Repost ]
        | ArticlesBy _ -> [ Kind.Article ]
        | FollowedArticles -> [ Kind.Article; Kind.GenericRepost ]
        | WithHashtag _ | OnRelay _ -> [ Kind.Text ]

    /// Asks the relays once for the newest notes of a list, or for those posted until a time,
    /// `count` from each relay. `relays` are asked too, as for an author the ones they write to.
    /// A hashtag is asked for as clients tag it (NIP-24: lowercase) and as it was written. A
    /// relay's notes are asked of that relay alone. Of the kinds `noteListKinds` gives.
    let subscribeNoteList (ndk: NdkClient.NdkClient) (account: AuthorId option) (relays: string list) (source: NoteSource) (until: DateTime option) (count: int) =
        let filter =
            Filter.all
            |> Filter.kinds (noteListKinds source)
            |> fun filter ->
                match source with
                | ByAuthor author | ArticlesBy author -> Filter.authors [ author ] filter
                | WithHashtag hashtag -> Filter.tags [ Tag ("t", List.distinct [ hashtag.ToLowerInvariant(); hashtag ]) ] filter
                | OnRelay _ | FollowedArticles -> filter
            |> fun filter -> match until with Some until -> Filter.until until filter | None -> filter
            |> Filter.limit count
        // A relay's feed is not judged by the spam filter (`NdkClient.isRelayFeedSubscription`)
        let subscriptionId =
            newSubscriptionId (match source with OnRelay _ -> NdkClient.relayFeedPrefix | ByAuthor _ | ArticlesBy _ | WithHashtag _ | FollowedArticles -> "notes")
        match source with
        | OnRelay relay -> NdkClient.subscribeOnly account subscriptionId [ relay ] [ filter ] ndk
        | ByAuthor _ | ArticlesBy _ | WithHashtag _ | FollowedArticles -> NdkClient.subscribeOn account subscriptionId relays [ filter ] ndk
        subscriptionId

    /// Asks once for the newest articles (NIP-23) of `authors`, or those published until a time,
    /// and their generic reposts of articles (NIP-18, kind 16 with a "k" tag of 30023), `count` of
    /// each from each relay: where the feed asks for their notes, the app's relays and the
    /// account's. None without authors.
    let subscribeFollowedArticles (ndk: NdkClient.NdkClient) (account: AuthorId option) (authors: AuthorId list) (until: DateTime option) (count: int) =
        if authors.IsEmpty then None
        else
            let page filter =
                (match until with Some until -> Filter.until until filter | None -> filter)
                |> Filter.limit count
            let subscriptionId = newSubscriptionId "notes"
            NdkClient.subscribe account subscriptionId
                [ Filter.all |> Filter.kinds [ Kind.Article ] |> Filter.authors authors |> page
                  Filter.all
                  |> Filter.kinds [ Kind.GenericRepost ]
                  |> Filter.authors authors
                  |> Filter.tags [ Tag ("k", [ string (int Kind.Article) ]) ]
                  |> page ]
                ndk
            Some subscriptionId

    /// The subscription that looks for a note pasted in Search: what it brings is for Search only
    let isLookupSubscription (subscriptionId: SubscriptionId) =
        subscriptionId.StartsWith "lookup-"

    /// The filter of a note, by its id
    let noteFilter (eventId: EventId) = Filter.all |> Filter.ids [ eventId ]

    /// The filter of the newest version of what an naddr names (`Filter.address`)
    let addressFilter (kind: Kind) (author: AuthorId) (identifier: string) =
        Filter.all |> Filter.address kind author identifier |> Filter.limit 1

    /// Asks for a note (or an naddr's event) once: on the relays the app reads, and on `relays`,
    /// which Ndk connects for it. Closed once every relay has answered.
    let subscribeLookup (ndk: NdkClient.NdkClient) (account: AuthorId option) (relays: string list) (filter: SubscriptionFilter) =
        let subscriptionId = newSubscriptionId "lookup"
        NdkClient.subscribeOn account subscriptionId relays [ filter ] ndk
        subscriptionId

    /// How many notes, and how many profiles, a search asks each relay for
    let searchLimits = 50, 20

    /// One of Search's searches: its events are for the Search page only
    let isSearchSubscription (subscriptionId: SubscriptionId) = NdkClient.isSearchSubscription subscriptionId

    /// Searches notes and profiles for a text (NIP-50), on these relays alone, once: they find
    /// what the events say as they see fit. Closed once every relay has answered.
    let subscribeSearch (ndk: NdkClient.NdkClient) (account: AuthorId option) (relays: string list) (text: string) =
        let subscriptionId = newSubscriptionId NdkClient.searchPrefix
        let notes, profiles = searchLimits
        let filters = [
            Filter.all |> Filter.kinds [ Kind.Text ] |> Filter.search text |> Filter.limit notes
            Filter.all |> Filter.metadata |> Filter.search text |> Filter.limit profiles
        ]
        NdkClient.subscribeOnly account subscriptionId relays filters ndk
        subscriptionId

    /// Subscribe to metadata only (profiles + relay lists) for authors.
    /// Returns the subscription ID for EOSE tracking.
    let subscribeMetadataOnly (ndk: NdkClient.NdkClient) (account: AuthorId option) (authors: AuthorId list) : SubscriptionId option =
        if authors.IsEmpty then
            None
        else
            let profileFilter =
                Filter.all
                |> Filter.metadata
                |> Filter.authors authors

            let relayListFilter =
                Filter.all
                |> Filter.relayList
                |> Filter.authors authors

            let subscriptionId = newSubscriptionId "metadata"
            NdkClient.subscribe account subscriptionId [profileFilter; relayListFilter] ndk
            Some subscriptionId

    /// Subscribe to the notes and reposts (NIP-18) of authors, for the feed: one filter for each
    /// group of authors, asking for what came since its time. Used after metadata is loaded. None
    /// when there are no authors.
    let subscribeEventsOnly (ndk: NdkClient.NdkClient) (account: AuthorId option) (authorsSince: (AuthorId list * DateTime) list) : SubscriptionId option =
        let filters =
            authorsSince
            |> List.filter (fst >> List.isEmpty >> not)
            |> List.map (fun (authors, since) ->
                Filter.all
                |> Filter.kinds [Kind.Text; Kind.Repost]
                |> Filter.authors authors
                |> Filter.since since
                |> Filter.limit 50)
        if filters.IsEmpty then
            None
        else
            let subscriptionId = newSubscriptionId "events"
            NdkClient.subscribe account subscriptionId filters ndk
            Some subscriptionId

    /// The "t" values a tag feed asks relays for: each hashtag lowercase, as NIP-24 writes them
    /// and sets keep them, and capitalized, as some clients write what was typed ("Bitcoin").
    /// Relays match tags as written.
    let tagFeedValues (hashtags: string list) =
        hashtags
        |> List.collect (fun tag -> [ tag; (if tag = "" then tag else string (Char.ToUpperInvariant tag[0]) + tag[1..]) ])
        |> List.distinct

    /// A tag feed's notes (see Tag feeds): the text notes tagged with its hashtags, since `since`,
    /// at most `count` from each relay, then as they come, on the relays the account reads, as a
    /// hashtag's list of notes asks. The spam filter judges them. None without hashtags.
    let subscribeTagFeed (ndk: NdkClient.NdkClient) (account: AuthorId) (hashtags: string list) (since: DateTime) (count: int) : SubscriptionId option =
        if hashtags.IsEmpty then None
        else
            let filter =
                Filter.all
                |> Filter.kinds [ Kind.Text ]
                |> Filter.tags [ Tag ("t", tagFeedValues hashtags) ]
                |> Filter.since since
                |> Filter.limit count
            let subscriptionId = newSubscriptionId "tags"
            NdkClient.subscribeOn (Some account) subscriptionId [] [ filter ] ndk
            Some subscriptionId

    /// A feed's notes' subscription (`subscribeEventsOnly`)
    let isFeedNotesSubscription (subscriptionId: SubscriptionId) =
        subscriptionId.StartsWith "events-"

    let fetchProfiles (ndk: NdkClient.NdkClient) (account: AuthorId option) (authors: AuthorId list) =
        if not authors.IsEmpty then
            let metadataFilter =
                Filter.all
                |> Filter.metadata
                |> Filter.authors authors

            NdkClient.subscribe account (newSubscriptionId "profile") [metadataFilter] ndk

    /// Asks once for notes by their id, each with the relays and the author its code names (an
    /// nevent's): on the app's relays, on those named, and by the outbox model on where the author
    /// writes. A quoted note may be on those only: one quoted from a relay the app does not use
    /// never came. A note named more than once is asked once, with every relay named with it.
    let fetchEvents (ndk: NdkClient.NdkClient) (account: AuthorId option) (notes: (EventId * string list * AuthorId option) list) =
        let merged =
            notes
            |> List.groupBy (fun (eventId, _, _) -> EventId.toHex eventId)
            |> List.map (fun (_, named) ->
                let eventId, _, _ = named.Head
                eventId,
                named |> List.collect (fun (_, relays, _) -> relays) |> List.distinct,
                named |> List.tryPick (fun (_, _, author) -> author))
        // Ids name one event each, so no kind is asked for: a note can quote any kind. One filter
        // for each author's notes, which the outbox model routes to their write relays (Ndk asks
        // for the relay lists it lacks), and one for the notes of no known author.
        let filters =
            merged
            |> List.groupBy (fun (_, _, author) -> author |> Option.map AuthorId.toHex)
            |> List.map (fun (_, ofAuthor) ->
                let _, _, author = ofAuthor.Head
                let byId = Filter.all |> Filter.ids (ofAuthor |> List.map (fun (eventId, _, _) -> eventId))
                (match author with
                 | Some author -> byId |> Filter.authors [ author ]
                 | None -> byId),
                ofAuthor |> List.collect (fun (_, relays, _) -> relays))
        // 10 filters in a subscription, as relays limit them
        for chunk in List.chunkBySize 10 filters do
            let relays = chunk |> List.collect snd |> List.distinct
            NdkClient.subscribeByOutbox account (newSubscriptionId "fetch") relays (chunk |> List.map fst) ndk

    /// The subscription of an account's profile, contacts, relay list and media servers
    let isAccountMetadataSubscription (subscriptionId: SubscriptionId) =
        subscriptionId.StartsWith "account-metadata-"

    /// Fetch account metadata (profile, contacts, relay list, Blossom servers) for an account, as
    /// one of its subscriptions
    let fetchAccountMetadata (ndk: NdkClient.NdkClient) (author: AuthorId) =
        let metadataFilter =
            Filter.all
            |> Filter.metadata
            |> Filter.authors [author]
            |> Filter.limit 1

        let contactsFilter =
            Filter.all
            |> Filter.contacts
            |> Filter.authors [author]
            |> Filter.limit 1

        let relayListFilter =
            Filter.all
            |> Filter.relayList
            |> Filter.authors [author]
            |> Filter.limit 1

        let mediaServersFilter =
            Filter.all
            |> Filter.kinds [ Kind.BlossomServerList ]
            |> Filter.authors [author]
            |> Filter.limit 1

        // The relays it receives private messages on (NIP-17)
        let messageRelaysFilter =
            Filter.all
            |> Filter.kinds [ Kind.DirectMessageRelays ]
            |> Filter.authors [author]
            |> Filter.limit 1

        // The relays it searches on (NIP-50)
        let searchRelaysFilter =
            Filter.all
            |> Filter.kinds [ Kind.SearchRelays ]
            |> Filter.authors [author]
            |> Filter.limit 1

        // What it does not want to see, and the notes it saved (NIP-51)
        let muteListFilter =
            Filter.all
            |> Filter.kinds [ Kind.MuteList ]
            |> Filter.authors [author]
            |> Filter.limit 1

        let bookmarksFilter =
            Filter.all
            |> Filter.kinds [ Kind.Bookmarks ]
            |> Filter.authors [author]
            |> Filter.limit 1

        // Its tag feeds (NIP-51 interest sets), and its deletions of them (NIP-09)
        let interestSetsFilter =
            Filter.all
            |> Filter.kinds [ Kind.InterestSet ]
            |> Filter.authors [author]

        let interestSetDeletionsFilter =
            Filter.all
            |> Filter.kinds [ Kind.Delete ]
            |> Filter.authors [author]
            |> Filter.tags [ Tag ("k", [ string (int Kind.InterestSet) ]) ]

        NdkClient.subscribe
            (Some author)
            (newSubscriptionId "account-metadata")
            [metadataFilter; contactsFilter; relayListFilter; mediaServersFilter; messageRelaysFilter; searchRelaysFilter; muteListFilter; bookmarksFilter; interestSetsFilter; interestSetDeletionsFilter]
            ndk

    /// Fetch the relay lists of authors, which say where events reach them (NIP-65)
    let fetchRelayLists (ndk: NdkClient.NdkClient) (account: AuthorId option) (authors: AuthorId list) =
        if not authors.IsEmpty then
            let relayListFilter =
                Filter.all
                |> Filter.relayList
                |> Filter.authors authors

            NdkClient.subscribe account (newSubscriptionId "fetch") [relayListFilter] ndk

    /// The subscription of an account's notifications. Its notes are for the notifications and
    /// the feed's cache, not for the feed: most are replies, and the others name the account
    /// without being by an author it follows.
    let isNotificationsSubscription (subscriptionId: SubscriptionId) =
        subscriptionId.StartsWith "notifications-" || subscriptionId.StartsWith "messages-"

    /// Subscribes, for the account, to what tags it ("p"): the newest notes and comments,
    /// reposts (of notes, and generic ones, of articles), reactions and zap receipts, and what
    /// comes after. Each kind has a limit of its own, so reactions, the most numerous, leave room
    /// for the replies. Ndk keeps them open until the
    /// account is removed. Relays send what Ndk stored again, and Ndk ignores it: the stored
    /// notifications are read from Ndk. Messages are asked apart (`subscribeMessages`).
    let subscribeNotifications (ndk: NdkClient.NdkClient) (account: AuthorId) =
        let tagging kinds count =
            Filter.all |> Filter.kinds kinds |> Filter.referenceAuthor [ account ] |> Filter.limit count
        NdkClient.subscribe (Some account) (newSubscriptionId "notifications")
            [ tagging [ Kind.Text; Kind.Comment ] 100
              tagging [ Kind.Repost; Kind.GenericRepost ] 50
              tagging [ Kind.Reaction ] 100
              tagging [ Kind.ZapReceipt ] 50 ]
            ndk

    /// A new id for the subscription of an account's messages, kept while the account is shown
    let messagesSubscriptionId () = newSubscriptionId "messages"

    /// How many gift wraps each relay is asked for: their dates, up to 2 days back at random,
    /// cannot page them
    let giftWrapLimit = 500

    /// Subscribes, for the account, to its private messages (NIP-17: gift wraps tagging it) and
    /// its NIP-04 direct messages: on the app's relays and the account's, and on `relays`, those
    /// it receives private messages on (kind 10050), where others send them. Made again with the
    /// same id when that list changes. Apart from the notifications: a relay may want a login
    /// (NIP-42) for them and refuse the whole request (CLOSED "auth-required:"). Ndk then logs in
    /// and asks again, but it cannot without the account's secret key, or when the relay refuses
    /// the login, and the public notifications would be lost with them.
    let subscribeMessages (ndk: NdkClient.NdkClient) (account: AuthorId) (relays: string list) (subscriptionId: SubscriptionId) =
        let tagging kinds count =
            Filter.all |> Filter.kinds kinds |> Filter.referenceAuthor [ account ] |> Filter.limit count
        NdkClient.subscribeOn (Some account) subscriptionId relays
            [ tagging [ Kind.GiftWrap ] giftWrapLimit
              tagging [ Kind.Encrypted ] 50 ]
            ndk

    /// The subscription that asks for the relays the members of a room receive messages on
    let isMessageRelaysSubscription (subscriptionId: SubscriptionId) =
        subscriptionId.StartsWith "message-relays-"

    /// Asks once for the relays these authors receive private messages on (kind 10050), which
    /// Ndk keeps: a message to them goes there and nowhere else. Asked of the app's relays, the
    /// account's, and `relays`: the ones the authors write to, where they publish their lists.
    let fetchMessageRelays (ndk: NdkClient.NdkClient) (account: AuthorId option) (authors: AuthorId list) (relays: string list) =
        let subscriptionId = newSubscriptionId "message-relays"
        NdkClient.subscribeOn account subscriptionId relays
            [ Filter.all |> Filter.kinds [ Kind.DirectMessageRelays ] |> Filter.authors authors ]
            ndk
        subscriptionId

    /// The relays an author receives private messages on, from the newest list Ndk holds of
    /// theirs (kind 10050). None: Ndk has no list, and they cannot receive any.
    let messageRelaysOf (author: AuthorId) (ndk: NdkClient.NdkClient) =
        NdkClient.tryLatest Kind.DirectMessageRelays author "" ndk
        |> Option.map (fun event -> PrivateMessage.Relays.relays event.Tags)

    /// Whether a gift wrap is for the account: its "p" tag names it
    let isGiftWrapFor (account: AuthorId) (event: Event) =
        event.Kind = Kind.GiftWrap
        && event.Tags |> List.exists (function Tag ("p", key :: _) -> key.ToLowerInvariant() = AuthorId.toHex account | _ -> false)

    /// The messages these gift wraps hold for `secret`'s owner, and how many could not be opened
    /// or held something else than a message. Each opening takes two key exchanges: off the UI
    /// thread for many.
    let openGiftWraps (secret: SecretKey) (giftWraps: Event list) =
        let opened = giftWraps |> List.map (GiftWrap.unwrap secret >> Result.toOption >> Option.bind ChatMessage.ofRumor)
        opened |> List.choose id, opened |> List.filter Option.isNone |> List.length

    /// The subscriptions of notes wanted for the feed's cache, which draws them, and not for the
    /// feed: the notes notifications are about, the notes the account bookmarked, and the articles
    /// notes quote by their address
    let isCachedNotesSubscription (subscriptionId: SubscriptionId) =
        subscriptionId.StartsWith "notified-" || subscriptionId.StartsWith "bookmarked-" || subscriptionId.StartsWith "quoted-"

    // At most 100 notes in a subscription: an account's first run brings hundreds
    let private fetchNotesById (prefix: string) (ndk: NdkClient.NdkClient) (account: AuthorId option) (eventIds: EventId list) =
        for chunk in List.chunkBySize 100 eventIds do
            NdkClient.subscribe account (newSubscriptionId prefix) [ Filter.all |> Filter.ids chunk ] ndk

    /// Asks once for the notes notifications are about, by id
    let fetchNotifiedNotes ndk account eventIds = fetchNotesById "notified" ndk account eventIds

    /// Asks once for the notes the account bookmarked (NIP-51), by id
    let fetchBookmarkedNotes ndk account eventIds = fetchNotesById "bookmarked" ndk account eventIds

    // Articles (NIP-23), each by its author and "d" tag: one filter for each author's, 10 filters
    // in a subscription, as relays limit them. `relays` are asked too.
    let private fetchArticles (prefix: string) (ndk: NdkClient.NdkClient) (account: AuthorId option) (relays: string list) (articles: (AuthorId * string) list) =
        let filters =
            articles
            |> List.groupBy (fst >> AuthorId.toHex)
            |> List.map (fun (_, ofAuthor) ->
                Filter.all
                |> Filter.kinds [ Kind.Article ]
                |> Filter.authors [ fst ofAuthor.Head ]
                |> Filter.tags [ Tag ("d", ofAuthor |> List.map snd |> List.distinct) ])
        for chunk in List.chunkBySize 10 filters do
            NdkClient.subscribeOn account (newSubscriptionId prefix) relays chunk ndk

    /// Asks once for the articles the account bookmarked (NIP-51), each by its address, also on
    /// `relays`: the ones their authors write to
    let fetchBookmarkedArticles ndk account relays articles = fetchArticles "bookmarked" ndk account relays articles

    /// Asks once for the articles notes quote by their address (an naddr), also on `relays`: the
    /// ones the naddrs name and their authors write to
    let fetchQuotedArticles ndk account relays articles = fetchArticles "quoted" ndk account relays articles

    /// What the user publishes. Relay hints name a relay where the other note can be found, or "".
    /// `media` are the files uploaded for a note's text.
    type Publication =
        | NewNote of content: string * media: Blossom.BlobDescriptor list
        /// A reply to a text note (NIP-10), or a comment on any other event (NIP-22): an article, a comment
        | Reply of parent: Event * relayHint: string * content: string * media: Blossom.BlobDescriptor list
        /// A repost (NIP-18): of a text note, a kind 6; of an article, a generic repost (kind 16)
        | Repost of note: Event * relayHint: string
        /// A new version of an article of the account's (NIP-23, `Article.newVersion`), which replaces
        /// it: its text, title, summary and picture, and the files uploaded for it (imeta)
        | ArticleEdit of original: Event * content: string * title: string * summary: string * image: string * media: Blossom.BlobDescriptor list
        /// One of the account's lists Settings changes (its follow list, kind 3; its relay list, kind
        /// 10002; its media servers, kind 10063...), or a set of its (a tag feed's, kind 30015, whose
        /// tags have its "d"): all its tags and its content, dated after the list it replaces
        | ReplaceableList of kind: Kind * tags: Tag list * content: string * createdAt: DateTime
        /// A reaction to a note (NIP-25): "+", "-", an emoji, or a custom emoji (NIP-30): its
        /// shortcode between colons, with its picture
        | Reaction of note: Event * relayHint: string * content: string * emojiPicture: string option
        /// A deletion request (NIP-09) for events of the account's, with their kinds
        | Deletion of events: (EventId * Kind) list
        /// A deletion request (NIP-09) for every version of addressable events of the account's, by
        /// their addresses (its tag feeds' sets) and the ids of the versions known, dated after them
        | AddressDeletion of addresses: string list * versions: EventId list * createdAt: DateTime

    /// The files of `media` the text links to, each described by an "imeta" tag (NIP-92): clients
    /// learn its type, size and, when the server said, its dimensions before they download it
    let private withMedia (content: string) (media: Blossom.BlobDescriptor list) (event: Event.UnsignedEvent) =
        let described =
            media
            |> List.filter (fun file -> content.Contains file.Url)
            |> List.distinctBy _.Url
            |> List.map Blossom.imetaTag
        { event with Tags = event.Tags @ described }

    /// What the app calls itself in the "client" tag of the events it publishes (NIP-89)
    let clientName = "Nostra"

    /// The signed event of a publication, with `proofOfWork` bits of proof of work (NIP-13) when
    /// they are more than 0: computing them takes a while, which `cancellation` cuts short
    /// (OperationCanceledException). The text of notes and replies is parsed: the profiles it
    /// mentions, the notes it quotes and its hashtags become tags. With `namesClient`, it says it
    /// was published with the app (NIP-89's "client" tag, `clientName`). Either way, a list
    /// published again loses the tag of the app that published its previous version.
    let signPublication (secret: SecretKey) (proofOfWork: int) (namesClient: bool) (cancellation: Threading.CancellationToken) (publication: Publication) =
        let withClient (event: Event.UnsignedEvent) =
            let client = if namesClient then Some (ClientTag.create clientName) else None
            { event with Tags = ClientTag.replace client event.Tags }
        // After every tag: the proof of work is of the whole event
        let withProofOfWork (event: Event.UnsignedEvent) =
            if proofOfWork > 0 then Event.withProofOfWork (SecretKey.getPubKey secret) proofOfWork cancellation event
            else event
        match publication with
        | NewNote (content, media) ->
            Event.createNote content |> Markdown.withReferenceTags |> withMedia content media
        | Reply (parent, relayHint, content, media) when parent.Kind = Kind.Text ->
            Event.createReplyEvent parent relayHint content |> Markdown.withReferenceTags |> withMedia content media
        | Reply (parent, relayHint, content, media) ->
            Event.createComment parent relayHint content |> Markdown.withReferenceTags |> withMedia content media
        | Repost (note, relayHint) ->
            Nostra.Repost.create note relayHint
        | ArticleEdit (original, content, title, summary, image, media) ->
            Article.newVersion original content title summary image |> withMedia content media
        | ReplaceableList (kind, tags, content, createdAt) ->
            { Event.create kind tags content with CreatedAt = createdAt }
        | Reaction (note, relayHint, content, emojiPicture) ->
            Nostra.Reaction.create note relayHint content emojiPicture
        | AddressDeletion (addresses, versions, createdAt) ->
            { Event.createAddressDeletionRequest addresses versions "" with CreatedAt = createdAt }
        | Deletion events ->
            Event.createDeletionRequest events ""
        |> withClient
        |> withProofOfWork
        |> Event.sign secret

    // One client for every upload. A large video over a slow connection takes a while.
    let private uploadClient =
        lazy (
            let client = new HttpClient(Timeout = TimeSpan.FromMinutes 5.0)
            client.DefaultRequestHeaders.Add("User-Agent", "Nostra/1.0")
            client)

    /// Uploads a file to the first of the account's media servers that takes it, in the order of
    /// its list (BUD-03): what the server says of it, or what each server answered
    let uploadMedia (secret: SecretKey) (servers: Uri list) (contentType: string) (bytes: byte[]) = async {
        // Hashing and signing a large file are not for the UI thread
        do! Async.SwitchToThreadPool ()
        match! Blossom.uploadToFirst uploadClient.Value secret contentType bytes servers with
        | Ok (_, descriptor) -> return Ok descriptor
        | Error failures ->
            let answers = failures |> List.map (fun (server, error) -> $"{server.Host} {Blossom.UploadError.describe error}")
            return Error ("no media server took it: " + String.concat "; " answers)
    }

    /// The client of every picture the app downloads (the feed's, through `ScaledImageLoader`, and
    /// the image viewer's), so their connections are reused. It names the app, as Ndk does for
    /// profile pictures: some hosts refuse a request without a User-Agent (403) or drop it, and the
    /// pictures library sent none. HTTP/2 where the host has it, so a host's pictures share a
    /// connection. A host that does not take the connection is given up on after 10 s, a download
    /// after 30 s: the library waited 100 s, the picture's place empty.
    let pictureClient =
        lazy (
            let handler = new SocketsHttpHandler(ConnectTimeout = TimeSpan.FromSeconds 10.0, MaxConnectionsPerServer = 6)
            let client =
                new HttpClient(
                    handler,
                    Timeout = TimeSpan.FromSeconds 30.0,
                    DefaultRequestVersion = System.Net.HttpVersion.Version20,
                    DefaultVersionPolicy = HttpVersionPolicy.RequestVersionOrLower)
            client.DefaultRequestHeaders.UserAgent.ParseAdd "Mozilla/5.0 (compatible; Nostra/1.0)"
            client)

    /// The largest picture downloaded whole, for the image viewer
    let maxPictureBytes = 50L * 1024L * 1024L

    /// Downloads a picture at its full size, for the image viewer: the feed's are made smaller
    let downloadPicture (url: string) = async {
        try
            use! response =
                pictureClient.Value.GetAsync(url, HttpCompletionOption.ResponseHeadersRead) |> Async.AwaitTask
            let length = response.Content.Headers.ContentLength
            if not response.IsSuccessStatusCode then
                return Error $"the server answered {int response.StatusCode} {response.ReasonPhrase}"
            elif length.HasValue && length.Value > maxPictureBytes then
                return Error $"it is {length.Value / 1024L / 1024L} MB, more than the {maxPictureBytes / 1024L / 1024L} MB the app downloads"
            else
                let! bytes = response.Content.ReadAsByteArrayAsync() |> Async.AwaitTask
                return Ok bytes
        with ex ->
            return Error ex.Message
    }

    // One client for every relay document: Nostra sends the headers relays want
    let private relayDocumentClient = lazy (new HttpClient(Timeout = TimeSpan.FromSeconds 10.0))

    /// A relay's information document (NIP-11, `RelayInformation.fetch`), and its JSON, indented
    let fetchRelayDocument (relayUrl: string) = async {
        match! RelayInformation.fetch relayDocumentClient.Value relayUrl with
        | Ok (document, json) ->
            let indented = Decode.fromString Decode.value json |> Result.map (Encode.toString 2) |> Result.defaultValue json
            return Ok (document, indented)
        | Error reason -> return Error reason
    }

    // One client for every NIP-05 lookup. It follows no redirection, which NIP-05 forbids
    // (`Nip05.lookup` refuses one too).
    let private nip05Client =
        lazy (new HttpClient(new HttpClientHandler(AllowAutoRedirect = false), Timeout = TimeSpan.FromSeconds 10.0))

    // One client for every zap: the payee's Lightning server, then its callback, which makes
    // the invoice
    let private zapClient = lazy (new HttpClient(Timeout = TimeSpan.FromSeconds 20.0))

    /// The invoice of a zap of `sats` of an event or a profile, asked of the Lightning server of
    /// the payee's `lightning` address (`Lnurl.zapInvoice`): the zap request, signed with
    /// `secret` or private, asks for its receipt on `relays`. Off the UI thread.
    let zapInvoice (secret: SecretKey) (privacy: Nostra.Zap.Privacy) (lightning: string) (target: Nostra.Zap.Target) (sats: int64) (relays: string list) = async {
        do! Async.SwitchToThreadPool ()
        return! Lnurl.zapInvoice zapClient.Value secret privacy lightning target (sats * 1000L) relays ""
    }

    /// The subscription of the zap dialog numbered `id` (`ZapDialog.Model.Id`), which waits for
    /// the receipt of its invoice: its id is made from the dialog's, so that Home can close it
    let zapReceiptsSubscription (id: int) : SubscriptionId = $"zap-receipts-{id}"

    let isZapReceiptsSubscription (subscriptionId: SubscriptionId) =
        subscriptionId.StartsWith "zap-receipts-"

    /// Waits for the receipts of zaps to `payee` from `since` on `relays`, where the zap request
    /// asked its Lightning server to publish it, and only there: nothing else asks for the
    /// receipt of a zap of a profile, and a note may have left the screen. Made again with its id
    /// when its invoice is asked for again.
    let subscribeZapReceipts (ndk: NdkClient.NdkClient) (account: AuthorId) (id: int) (relays: string list) (payee: AuthorId) (since: DateTime) =
        let filter = Filter.all |> Filter.kinds [ Kind.ZapReceipt ] |> Filter.tags [ Tag ("p", [ AuthorId.toHex payee ]) ] |> Filter.since since
        NdkClient.subscribeOnly (Some account) (zapReceiptsSubscription id) relays [ filter ] ndk

    /// The key a NIP-05 address names (`Nip05.parse`), asked of its domain (`Nip05.lookup`)
    let lookupNip05 (address: string) =
        match Nip05.parse address with
        | Some address -> Nip05.lookup nip05Client.Value address
        | None -> async { return Error $"{address} is not a NIP-05 address (name@domain)" }

    // URL Preview types and functions
    type UrlPreviewData = {
        Image: string option
        Title: string option
        Description: string option
        SiteName: string option
    }

    type TweetPreviewData = {
        AuthorName: string
        AuthorHandle: string
        Content: string
        /// When it was posted, as X writes it ("October 26, 2022")
        Date: string option
        /// A picture of the post's first photo or video
        Media: string option
    }

    type PreviewResult =
        | WebPreview of UrlPreviewData
        | TweetPreview of TweetPreviewData
        | NoPreview

    let private extractMetaContent (html: string) (property: string) =
        let patterns = [
            $"""<meta[^>]+property=["']{property}["'][^>]+content=["']([^"']+)["']"""
            $"""<meta[^>]+content=["']([^"']+)["'][^>]+property=["']{property}["']"""
            $"""<meta[^>]+name=["']{property}["'][^>]+content=["']([^"']+)["']"""
            $"""<meta[^>]+content=["']([^"']+)["'][^>]+name=["']{property}["']"""
        ]
        patterns
        |> List.tryPick (fun pattern ->
            let regex = System.Text.RegularExpressions.Regex(pattern, System.Text.RegularExpressions.RegexOptions.IgnoreCase)
            let m = regex.Match(html)
            if m.Success then Some (System.Net.WebUtility.HtmlDecode(m.Groups.[1].Value))
            else None)

    /// The id of the post a link to X points to: x.com/<user>/status/<id>, x.com/i/status/<id> or
    /// x.com/i/web/status/<id>, on x.com, twitter.com or their www. and mobile. hosts.
    let tweetId (url: string) =
        match Uri.TryCreate(url, UriKind.Absolute) with
        | true, uri ->
            let host = uri.Host.ToLowerInvariant()
            let onX =
                [ "x.com"; "twitter.com" ]
                |> List.exists (fun domain -> host = domain || host = "www." + domain || host = "mobile." + domain)
            let path = Text.RegularExpressions.Regex.Match(uri.AbsolutePath, @"^/(?:i/web|\w+)/status/(\d+)/?")
            if onX && path.Success then Some path.Groups[1].Value else None
        | _ -> None

    /// What X's embed code of a post says: the post's text, when it was posted, and whether it
    /// has a photo or a video (a pic.x.com link, which the text then leaves out).
    /// The code is a blockquote: <p>text with <a>links</a> and <br></p>&mdash; Name (@handle) <a>date</a>
    let readTweetEmbed (html: string) =
        let regex (pattern: string) = Text.RegularExpressions.Regex(pattern, Text.RegularExpressions.RegexOptions.Singleline)
        let paragraph = (regex @"<p[^>]*>(.*?)</p>").Match html
        let isMedia (label: string) = label.StartsWith "pic.twitter.com/" || label.StartsWith "pic.x.com/"
        let links = (regex @"<a[^>]*>(.*?)</a>").Matches paragraph.Groups[1].Value |> Seq.map (fun m -> m.Groups[1].Value)
        let text =
            (regex @"<a[^>]*>(.*?)</a>").Replace(paragraph.Groups[1].Value, fun m -> if isMedia m.Groups[1].Value then "" else m.Groups[1].Value)
            |> fun text -> (regex @"<br\s*/?>").Replace(text, "\n")
            |> fun text -> (regex @"<[^>]+>").Replace(text, "")
            |> Net.WebUtility.HtmlDecode
            |> _.Trim()
        let date = (regex @"<a[^>]*>([^<]*)</a>\s*</blockquote>").Match html
        {| Text = text
           Date = if date.Success then Some (Net.WebUtility.HtmlDecode date.Groups[1].Value) else None
           HasMedia = links |> Seq.exists isMedia |}

    /// A post on X, read with X's oEmbed API (publish.x.com/oembed): the page of a post has its
    /// text only for the crawlers X knows. Its picture is X's media preview, which a post without
    /// photo or video does not have.
    let private fetchTweetPreview (client: HttpClient) (id: string) = async {
        // The post's own address: the link's query (?s=..&t=..) can tell who shared it
        let post = $"https://x.com/i/status/{id}"
        let! response = client.GetAsync($"https://publish.x.com/oembed?url={Uri.EscapeDataString post}&omit_script=true&dnt=true") |> Async.AwaitTask
        let! json = response.Content.ReadAsStringAsync() |> Async.AwaitTask
        let decoder =
            Decode.object (fun get ->
                get.Required.Field "author_name" Decode.string,
                get.Optional.Field "author_url" Decode.string,
                get.Required.Field "html" Decode.string)
        match response.IsSuccessStatusCode, Decode.fromString decoder json with
        | true, Ok (name, authorUrl, html) ->
            let embed = readTweetEmbed html
            let! media = async {
                if embed.HasMedia then
                    let picture = $"https://jf.x.com/images/media-preview/{id}"
                    use request = new HttpRequestMessage(HttpMethod.Head, picture)
                    let! answer = client.SendAsync request |> Async.AwaitTask
                    return if answer.IsSuccessStatusCode then Some picture else None
                else
                    return None
            }
            let handle =
                authorUrl
                |> Option.map (fun url -> url.TrimEnd('/').Split('/') |> Array.last)
                |> Option.filter (fun handle -> handle <> "")
            return TweetPreview {
                AuthorName = name
                AuthorHandle = handle |> Option.map (fun handle -> "@" + handle) |> Option.defaultValue ""
                Content = embed.Text
                Date = embed.Date
                Media = media
            }
        | _ ->
            // Deleted, protected or never there
            return NoPreview
    }

    /// A web page, read from its meta tags (og:image, og:title, og:description, og:site_name)
    let private fetchPagePreview (client: HttpClient) (url: string) = async {
        let! response = client.GetAsync(url) |> Async.AwaitTask
        if response.IsSuccessStatusCode then
            let! html = response.Content.ReadAsStringAsync() |> Async.AwaitTask
            let image = extractMetaContent html "og:image"
            let title = extractMetaContent html "og:title"
            let description = extractMetaContent html "og:description"
            let siteName = extractMetaContent html "og:site_name"

            if image.IsSome || title.IsSome then
                return WebPreview {
                    Image = image
                    Title = title
                    Description = description
                    SiteName = siteName
                }
            else
                return NoPreview
        else
            return NoPreview
    }

    /// Fetch the preview of a link: a post on X, or any other web page
    let fetchUrlPreview (url: string) = async {
        try
            use client = new HttpClient()
            client.Timeout <- TimeSpan.FromSeconds(10.0)
            client.DefaultRequestHeaders.Add("User-Agent", "Mozilla/5.0 (compatible; Nostra/1.0)")

            match tweetId url with
            | Some id -> return! fetchTweetPreview client id
            | None -> return! fetchPagePreview client url
        with _ ->
            return NoPreview
    }

