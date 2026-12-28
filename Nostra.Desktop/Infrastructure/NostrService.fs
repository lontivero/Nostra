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

    /// The note a text note replies to (NIP-10), or None when it is not a reply.
    /// Marked "e" tags, ["e", <event-id>, <relay-url>, <marker>], name the parent with "reply",
    /// or with "root" when the note replies to the thread's root; a "mention" tag only
    /// references a note. Without markers (deprecated), the last "e" tag names the parent.
    /// A comment (NIP-22) has one "e" tag, its parent, with the parent's author in place of a
    /// marker.
    let extractReplyTo (tags: Tag list) : EventId option =
        let eventRefs =
            tags
            |> List.choose (function
                | Tag ("e", eventId :: rest) -> Some (eventId, List.tryItem 1 rest)
                | _ -> None)
        let markedWith marker =
            eventRefs |> List.tryFind (fun (_, refMarker) -> refMarker = Some marker)
        let parent =
            markedWith "reply"
            |> Option.orElse (markedWith "root")
            |> Option.orElse (
                eventRefs
                |> List.filter (fun (_, refMarker) -> refMarker <> Some "mention")
                |> List.tryLast)
        parent |> Option.bind (fst >> EventId.parse >> Result.toOption)

    /// Extract contacts (followed authors) from a Kind 3 event
    let private extractContacts (tags: Tag list) : AuthorId list =
        tags
        |> List.choose (fun (Tag (key, values)) ->
            if key = "p" then
                match values with
                | pubkeyHex :: _ ->
                    match AuthorId.parse pubkeyHex with
                    | Ok author -> Some author
                    | Error _ -> None
                | [] -> None
            else None)

    /// Extract relay URLs from a Kind 10002 event
    let private extractRelayList (tags: Tag list) : string list =
        tags
        |> List.choose (fun (Tag (key, values)) ->
            if key = "r" then
                match values with
                | relayUrl :: _ -> Some relayUrl
                | [] -> None
            else None)

    /// What an event received from Ndk means to the app.
    /// The root of the thread a note replies in (NIP-10): the "e" tag marked "root", or, when
    /// the tags have no markers (deprecated), the first "e" tag. None for a note that is not a reply.
    /// A comment (NIP-22) names its root with an "E" tag (an "A" or "I" tag names a root that
    /// is not an event: then it has none here).
    let extractRoot (tags: Tag list) : EventId option =
        let commentRoot = tags |> List.tryPick (function Tag ("E", eventId :: _) -> Some eventId | _ -> None)
        let eventRefs =
            tags
            |> List.choose (function
                | Tag ("e", eventId :: rest) -> Some (eventId, List.tryItem 1 rest |> Option.filter ((<>) ""))
                | _ -> None)
        let root =
            if eventRefs |> List.exists (snd >> Option.isSome) then
                eventRefs |> List.tryFind (fun (_, marker) -> marker = Some "root")
            else
                List.tryHead eventRefs
        commentRoot
        |> Option.orElse (root |> Option.map fst)
        |> Option.bind (EventId.parse >> Result.toOption)

    /// The events a note names as its root or parent, or mentions: its "e" tags, and a
    /// comment's "E" tag (NIP-22)
    let threadReferences (tags: Tag list) : EventId list =
        tags
        |> List.choose (function Tag (("e" | "E"), eventId :: _) -> Some eventId | _ -> None)
        |> List.choose (EventId.parse >> Result.toOption)

    type NostrUpdate =
        | NoteEvent of FeedEvent
        /// A repost: the feed item that shows it, and the note it reposts
        | RepostEvent of FeedEvent * NoteRepost
        | ReactionEvent of Reaction
        | ZapEvent of Zap
        | ProfileEvent of AuthorId * Nostra.Profile
        | ContactsEvent of AuthorId * AuthorId list
        | RelayListEvent of AuthorId * string list
        /// An author's Blossom servers (BUD-03), the one they trust most first, and when they listed them
        | MediaServersEvent of AuthorId * DateTime * Uri list
        /// An author asks for events of theirs to be deleted (NIP-09)
        | DeletionEvent of AuthorId * EventId list
        | OtherEvent

    let isNote (event: Event) =
        event.Kind = Kind.Text || event.Kind = Kind.Repost

    /// Whether a kind is a repost (NIP-18): of a text note (kind 6), or of another event, such
    /// as an article (a generic repost, kind 16). A card draws either with what it shares.
    let isRepost (kind: Kind) = kind = Kind.Repost || kind = Kind.GenericRepost

    /// Whether a note can show the event when it quotes it: a note, a highlight (NIP-84), a
    /// comment (NIP-22) or an article (NIP-23)
    let isQuotable (event: Event) =
        isNote event || event.Kind = Kind.Highlight || event.Kind = Kind.Comment || event.Kind = Kind.Article

    /// Whether a note replies to another. The feed does not show replies.
    let isReply (event: Event) =
        event.Kind = Kind.Text && (extractReplyTo event.Tags).IsSome

    /// The note a repost (NIP-18) reposts: the one its "e" tag names, or else the one its
    /// content embeds. Its content may also be empty, or the note's id only.
    let repostedNote (repost: Event) : EventId option =
        repost.Tags
        |> List.tryPick (function
            | Tag ("e", eventId :: _) -> EventId.parse eventId |> Result.toOption
            | _ -> None)
        |> Option.orElse (
            Decode.fromString Event.Decode.event repost.Content
            |> Result.toOption
            |> Option.map _.Id)

    /// The event a repost holds in its content (NIP-18 allows it), when it is the one its "e"
    /// tag names and its signature holds: no relay need be asked for it
    let repostedEventOf (repost: Event) : Event option =
        match Decode.fromString Event.Decode.event repost.Content with
        | Ok reposted when repostedNote repost |> Option.exists (fun id -> EventId.toHex id = EventId.toHex reposted.Id) && Event.verify reposted ->
            Some reposted
        | _ -> None

    let repostOf (repost: Event) : NoteRepost option =
        repostedNote repost
        |> Option.map (fun note -> { Id = repost.Id; Note = note; Author = repost.PubKey; CreatedAt = repost.CreatedAt })

    /// The first value of an event's first tag with this name
    let private tagValue (name: string) (event: Event) =
        event.Tags |> List.tryPick (function Tag (key, value :: _) when key = name && value <> "" -> Some value | _ -> None)

    /// A reaction (NIP-25) names the note it reacts to in its last "e" tag, and its address in an
    /// "a" tag when it has one (an article). A custom emoji (NIP-30) has its picture in an
    /// "emoji" tag.
    let reactionOf (reaction: Event) : Reaction option =
        Tag.findEvents reaction.Tags
        |> List.tryLast
        |> Option.map (fun note ->
            { Id = reaction.Id
              Note = note
              Author = reaction.PubKey
              Content = reaction.Content
              EmojiPicture = CustomEmoji.ofReaction reaction.Content reaction.Tags |> Option.map snd
              CreatedAt = reaction.CreatedAt
              Address = tagValue "a" reaction })

    /// The amount of a BOLT11 invoice, in sats. The invoice's human-readable part, before its
    /// last "1", is "ln", the network, then the amount in bitcoin with a multiplier: m (milli),
    /// u (micro), n (nano) or p (pico). An invoice without an amount has none.
    let bolt11Sats (invoice: string) : int64 option =
        let invoice = invoice.Trim().ToLowerInvariant()
        let separator = invoice.LastIndexOf '1'
        if separator < 0 then None
        else
            let hrp = Text.RegularExpressions.Regex.Match(invoice.Substring(0, separator), @"^ln(?:bcrt|bc|tbs|tb|sb)(\d+)([munp]?)$")
            if not hrp.Success then None
            else
                let amount = decimal hrp.Groups[1].Value
                let bitcoin =
                    match hrp.Groups[2].Value with
                    | "m" -> amount / 1_000m
                    | "u" -> amount / 1_000_000m
                    | "n" -> amount / 1_000_000_000m
                    | "p" -> amount / 1_000_000_000_000m
                    | _ -> amount
                Some (int64 (bitcoin * 100_000_000m))

    /// A zap receipt (NIP-57) names the zapped note in its "e" tag. It carries the invoice that
    /// was paid ("bolt11") and the zap request ("description"): its author sent the zap, its
    /// content is the comment and its "amount" tag the amount asked, in millisats. The receipt is
    /// not checked against the zapped author's LNURL server.
    let private zapReceipt (receipt: Event) =
        let tagValue key =
            receipt.Tags |> List.tryPick (function Tag (name, value :: _) when name = key -> Some value | _ -> None)
        let request =
            tagValue "description"
            |> Option.bind (fun description -> Decode.fromString Event.Decode.event description |> Result.toOption)
        let askedSats =
            request
            |> Option.bind (fun request ->
                request.Tags
                |> List.tryPick (function
                    | Tag ("amount", millisats :: _) ->
                        match Int64.TryParse millisats with
                        | true, millisats -> Some (millisats / 1000L)
                        | _ -> None
                    | _ -> None))
        {| Sender = request |> Option.map _.PubKey
           Sats = tagValue "bolt11" |> Option.bind bolt11Sats |> Option.orElse askedSats
           Comment = request |> Option.map _.Content |> Option.defaultValue ""
           Note = Tag.findEvents receipt.Tags |> List.tryLast |}

    let zapOf (receipt: Event) : Zap option =
        let zap = zapReceipt receipt
        match zap.Note, zap.Sats with
        | Some note, Some sats ->
            Some { Id = receipt.Id
                   Note = note
                   Sender = zap.Sender
                   Sats = sats
                   Comment = zap.Comment
                   CreatedAt = receipt.CreatedAt }
        | _ -> None

    /// A feed item for a note, seen on the given relays. A repost's content is the reposted
    /// note in JSON, so its item shows a reference to that note instead, which the feed draws
    /// as a quote (a generic repost's too, of an article). An article's is its Markdown without the HTML some put in it (NIP-23 allows none).
    let toFeedEvent (relays: string list) (event: Event) : FeedEvent = {
        Id = event.Id
        Author = event.PubKey
        AuthorName = None
        Content =
            if isRepost event.Kind then
                repostedNote event
                |> Option.map (fun eventId -> "nostr:" + Shareable.encodeNote eventId)
                |> Option.defaultValue ""
            elif event.Kind = Kind.Article then
                Article.text event.Content
            else
                event.Content
        CreatedAt = event.CreatedAt
        Kind = event.Kind
        // A repost's "e" tag names the note it reposts, not a parent
        ReplyTo = if event.Kind = Kind.Text || event.Kind = Kind.Comment then extractReplyTo event.Tags else None
        Relays = relays
        RawJson = Event.Encode.event event |> Encode.toString 2
        ProofOfWork = Event.proofOfWork event
        Media = Content.mediaOf event.Tags
        Emoji = CustomEmoji.ofTags event.Tags
        Hashtags =
            event.Tags
            |> List.choose (function Tag ("t", hashtag :: _) when hashtag <> "" -> Some (hashtag.ToLowerInvariant()) | _ -> None)
            |> List.distinct
        Root = if event.Kind = Kind.Text || event.Kind = Kind.Comment then extractRoot event.Tags else None
        Article = if event.Kind = Kind.Article then Some (Article.ofTags event.Tags) else None
        ReplyToAddress = if event.Kind = Kind.Comment then tagValue "a" event else None
        RootAddress = if event.Kind = Kind.Comment then tagValue "A" event else None
        // Written as Event.address writes it, so that it matches the article's own
        RepostedAddress =
            if event.Kind = Kind.GenericRepost then
                tagValue "a" event
                |> Option.bind Event.parseAddress
                |> Option.map (fun (kind, author, identifier) -> Event.address kind author identifier)
            else None
    }

    /// The event a generic repost (NIP-18, kind 16) of a list holds in its content, when its
    /// signature holds (`repostedEventOf`), as a feed item: its card draws it without asking
    /// relays for it. Seen on no relay yet.
    let heldByGenericRepost (repost: FeedEvent) : FeedEvent option =
        if repost.Kind <> Kind.GenericRepost then None
        else
            Decode.fromString Event.Decode.event repost.RawJson
            |> Result.toOption
            |> Option.bind repostedEventOf
            |> Option.map (toFeedEvent [])

    /// The NIP-19 code other apps know an event by, which "Open with" puts after an application's
    /// URI: a profile's npub; a replaceable or addressable event's naddr, whose newest version
    /// they show; else its nevent, with its author (when known), its kind and two of `relays`.
    /// `identifier` gives an addressable event's "d" tag, asked for only for one.
    let codeFor (id: EventId) (kind: Kind) (author: AuthorId option) (identifier: unit -> string) (relays: string list) =
        let relays = List.truncate 2 relays
        let nevent () = Shareable.encodeNevent (id, relays, author, Some kind)
        match author with
        | None -> nevent ()
        | Some author ->
            let naddr identifier = Shareable.encodeNaddr (kind, author, identifier, relays)
            match kind with
            | Kind.Metadata -> Shareable.encodeNpub author
            | Kind.Contacts -> naddr ""
            | kind when kind >= Kind.ReplaceableStart && kind < Kind.ReplaceableEnd -> naddr ""
            | kind when kind >= Kind.ParameterizableReplaceableStart && kind < Kind.ParameterizableReplaceableEnd -> naddr (identifier ())
            | _ -> nevent ()

    /// The code other apps know an event of the feed by (see `codeFor`)
    let codeOf (event: FeedEvent) =
        // An addressable event is named by its "d" tag, which a FeedEvent keeps in its JSON only
        let identifier () =
            Decode.fromString Event.Decode.event event.RawJson
            |> Result.toOption
            |> Option.bind (fun signed -> signed.Tags |> List.tryPick (function Tag ("d", identifier :: _) -> Some identifier | _ -> None))
            |> Option.defaultValue ""
        codeFor event.Id event.Kind (Some event.Author) identifier event.Relays

    let classifyEvent (relayUrl: string) (event: Event) : NostrUpdate =
        match event.Kind with
        | Kind.Metadata ->
            match Decode.fromString Profile.Decode.profile event.Content with
            | Ok profile -> ProfileEvent (event.PubKey, profile)
            | Error _ -> OtherEvent
        | Kind.Contacts ->
            ContactsEvent (event.PubKey, extractContacts event.Tags)
        | Kind.RelayList ->
            RelayListEvent (event.PubKey, extractRelayList event.Tags)
        | Kind.BlossomServerList ->
            MediaServersEvent (event.PubKey, event.CreatedAt, Blossom.serversOf event)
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
    /// and mentions (notes), comments (NIP-22), reposts (NIP-18), reactions, zap receipts, and
    /// NIP-04's direct messages. Private messages (NIP-17) have a page of their own.
    let notificationKinds = [ Kind.Text; Kind.Comment; Kind.Repost; Kind.Reaction; Kind.ZapReceipt; Kind.Encrypted ]

    /// Whether an event may tell someone something: it is of a notification kind, and tags
    /// someone ("p"). Cheaper than `notificationOf`, which it comes before.
    let mayNotify (event: Event) =
        List.contains event.Kind notificationKinds
        && event.Tags |> List.exists (function Tag ("p", _ :: _) -> true | _ -> false)

    // The note of the account a note quotes (NIP-18): a "q" tag that names the account as the
    // quoted note's author, or names no author. A "q" tag of an addressable event names it by
    // its address, which is not a note.
    let private quotedNoteOf (accountHex: string) (event: Event) =
        event.Tags
        |> List.tryPick (function
            | Tag ("q", quoted :: rest) ->
                match List.tryItem 1 rest with
                | Some author when not (String.IsNullOrWhiteSpace author) && author.ToLowerInvariant() <> accountHex -> None
                | _ -> EventId.parse quoted |> Result.toOption
            | _ -> None)

    // Whose note a repost (NIP-18) shares: the author of the note its content holds, else its last
    // "p" tag. NIP-18 gives a repost one, the note's author; a reaction copies the note's other
    // "p" tags before it, and a client may do the same with a repost.
    let private repostedAuthorOf (repost: Event) =
        match Decode.fromString Event.Decode.event repost.Content with
        | Ok note -> Some (AuthorId.toHex note.PubKey)
        | Error _ ->
            repost.Tags
            |> List.choose (function Tag ("p", key :: _) -> Some (key.ToLowerInvariant()) | _ -> None)
            |> List.tryLast

    /// What an event of someone else's tells the account it tags ("p"), seen on `relays`:
    /// - a note that replies (NIP-10) to the account's note or in a thread it is in, that quotes
    ///   its note, or that only names it; a comment (NIP-22);
    /// - a repost of its note (`repostedAuthorOf`);
    /// - a reaction to its note: NIP-25 makes the last "p" tag the reacted note's author, and
    ///   reactions also copy the other "p" tags of the note;
    /// - a zap of its note or of the account: the receipt's "p" tag names who was paid, and its
    ///   author is the zap's server, not who paid;
    /// - a direct message (NIP-04).
    /// None for the account's own events, and for those that do not tag it.
    let notificationOf (relays: string list) (account: AuthorId) (event: Event) : Notification option =
        let accountHex = AuthorId.toHex account
        let tagged = event.Tags |> List.choose (function Tag ("p", key :: _) -> Some (key.ToLowerInvariant()) | _ -> None)
        let notification from about action =
            Some { Id = event.Id; From = from; CreatedAt = event.CreatedAt; About = about; Action = action }
        let byOthers = not (AuthorId.equals event.PubKey account)
        if not (List.contains accountHex tagged) then None
        else
            match event.Kind with
            | Kind.Text when byOthers ->
                let note = toFeedEvent relays event
                match note.ReplyTo, quotedNoteOf accountHex event with
                | Some parent, _ -> notification (Some event.PubKey) (Some parent) (Replied note)
                | None, Some quoted -> notification (Some event.PubKey) (Some quoted) (Quoted note)
                | None, None -> notification (Some event.PubKey) None (Mentioned note)
            | Kind.Comment when byOthers ->
                let note = toFeedEvent relays event
                notification (Some event.PubKey) note.ReplyTo (Commented note)
            | Kind.Repost when byOthers && repostedAuthorOf event = Some accountHex ->
                repostedNote event
                |> Option.bind (fun note -> notification (Some event.PubKey) (Some note) Reposted)
            | Kind.Reaction when byOthers && List.tryLast tagged = Some accountHex ->
                reactionOf event
                |> Option.bind (fun reaction -> notification (Some event.PubKey) (Some reaction.Note) (Reacted (NoteInteractions.emoji reaction, reaction.EmojiPicture)))
            | Kind.ZapReceipt ->
                let zap = zapReceipt event
                match zap.Sats with
                | Some sats when not (zap.Sender |> Option.exists (AuthorId.equals account)) ->
                    notification zap.Sender zap.Note (Zapped (sats, zap.Comment))
                | _ -> None
            | Kind.Encrypted when byOthers -> notification (Some event.PubKey) None DirectMessage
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
        "account-metadata-", "The account's profile, follow list, relay list, media servers, message relays, search relays, mute list and bookmarks"
        "metadata-", "The profiles and relay lists of the accounts followed"
        "events-", "The home feed: notes and reposts of the accounts followed"
        "follows-", "The follow lists of the accounts followed, for the web of trust"
        "profile-", "Profiles the app needs"
        "fetch-", "Events the app needs"
        "thread-", "The thread shown: the note, its replies, reposts, reactions and zaps"
        "info-", "The note whose info is shown, to learn which relays have it"
        "author-", "The author whose page is shown"
        NdkClient.relayFeedPrefix + "-", "The notes this relay has, whoever posted them: the spam filter hides none of them"
        "notes-", "A list of notes: an author's, a hashtag's, or the articles of the accounts followed"
        "lookup-", "What Search looks for"
        "search-", "What Search looks for in what notes and profiles say (NIP-50), on the search relays"
        "notifications-", "The account's notifications: replies, comments, quotes, mentions, reposts, reactions and zaps"
        "messages-", "The account's private messages (NIP-17) and direct messages (NIP-04): a relay may want a login for them"
        "message-relays-", "The relays the members of a room receive private messages on, to send them a message"
        "notified-", "The notes notifications are about"
        "bookmarked-", "The notes the account bookmarked"
        "quoted-", "The articles notes quote by their address (naddr)"
        "reactions-", "The account's own reactions, and its deletions of them"
    ]

    /// What one of the app's subscriptions is for, in words, from its id
    let subscriptionPurpose (subscriptionId: SubscriptionId) =
        purposes |> List.tryPick (fun (prefix, purpose) -> if subscriptionId.StartsWith prefix then Some purpose else None)

    /// The subscription of the follow lists of the authors an account follows: Ndk keeps them for
    /// the account's web of trust (see `NdkClient.spamFilter`), and the app shows nothing of them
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

    /// Subscribes to what a thread shows of a note, and keeps the subscription open so the
    /// thread follows what arrives:
    /// - the replies (comments too, NIP-22), reposts, reactions and zaps that name the note;
    /// - the replies in the rest of its thread, which name the thread's root: those deeper in
    ///   the note's branch do not always name the note. Comments name the root in an "E" tag,
    ///   which relays tell apart from "e": they are asked for by it, the note's own included,
    ///   for when the note is the root;
    /// - the note itself, so that each relay that has it sends it and is listed as one it came
    ///   from (Ndk passes it on only once, but notes every relay that sends it);
    /// - the note it replies to, unless it is loaded, to go up the thread;
    /// - for a thread that starts with an event with an address (an article), the comments that
    ///   name it as their root ("A"), made on any of its versions; and for that event, what names
    ///   its address ("a"): comments, replies and reactions to any of its versions (NIP-22, NIP-25).
    /// `relays` are asked too: the ones a pasted nevent named. `address` is the note's own
    /// (`FeedEvent.address`), `rootAddress` its thread's (`FeedEvent.threadAddress`).
    let subscribeThread (ndk: NdkClient.NdkClient) (account: AuthorId option) (relays: string list) (note: EventId) (root: EventId option) (parent: EventId option) (address: string option) (rootAddress: string option) =
        let interactionKinds = [Kind.Text; Kind.Comment; Kind.Repost; Kind.Reaction; Kind.ZapReceipt]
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
        let subscriptionId = newSubscriptionId "thread"
        let filters = interactions :: notes :: threadComments :: List.choose id [ threadReplies; addressed; scopeComments ]
        NdkClient.subscribeOn account subscriptionId relays filters ndk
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

    /// Whether a generic repost (NIP-18) shares an article: its "k" tag says the kind
    let repostsArticle (event: Event) =
        event.Kind = Kind.GenericRepost
        && event.Tags |> List.exists (function Tag ("k", kind :: _) -> kind = string (int Kind.Article) | _ -> false)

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

    /// Whether an event kind is addressable (NIP-01): told apart by its "d" tag, as well as by
    /// its kind and author
    let isAddressable (kind: Kind) = int kind >= 30000 && int kind < 40000

    /// The filter of a note, by its id
    let noteFilter (eventId: EventId) = Filter.all |> Filter.ids [ eventId ]

    /// The filter of the event an naddr names: the latest of its kind by its author, with its
    /// "d" tag when the kind is addressable
    let addressFilter (kind: Kind) (author: AuthorId) (identifier: string) =
        Filter.all
        |> Filter.kinds [kind]
        |> Filter.authors [author]
        |> fun filter -> if isAddressable kind then Filter.tags [ Tag ("d", [identifier]) ] filter else filter
        |> Filter.limit 1

    /// Whether an event is the one an naddr names, in one of its versions
    let isAt (kind: Kind) (author: AuthorId) (identifier: string) (event: Event) =
        event.Kind = kind
        && AuthorId.equals event.PubKey author
        && (not (isAddressable kind)
            || (event.Tags |> List.tryPick (function Tag ("d", value :: _) -> Some value | _ -> None) |> Option.defaultValue "") = identifier)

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

    /// Subscribe to the notes and reposts (NIP-18) of authors, for the feed. Used after metadata
    /// is loaded. None when there are no authors.
    let subscribeEventsOnly (ndk: NdkClient.NdkClient) (account: AuthorId option) (authors: AuthorId list) (since: DateTime) : SubscriptionId option =
        if authors.IsEmpty then
            None
        else
            let eventsFilter =
                Filter.all
                |> Filter.kinds [Kind.Text; Kind.Repost]
                |> Filter.authors authors
                |> Filter.since since
                |> Filter.limit 50

            let subscriptionId = newSubscriptionId "events"
            NdkClient.subscribe account subscriptionId [eventsFilter] ndk
            Some subscriptionId

    let fetchProfiles (ndk: NdkClient.NdkClient) (account: AuthorId option) (authors: AuthorId list) =
        if not authors.IsEmpty then
            let metadataFilter =
                Filter.all
                |> Filter.metadata
                |> Filter.authors authors

            NdkClient.subscribe account (newSubscriptionId "profile") [metadataFilter] ndk

    let fetchEvents (ndk: NdkClient.NdkClient) (account: AuthorId option) (eventIds: EventId list) =
        if not eventIds.IsEmpty then
            // Ids name one event each, so no kind is asked for: a note can quote any kind
            let eventsFilter = { Filter.all with Ids = eventIds }

            NdkClient.subscribe account (newSubscriptionId "fetch") [eventsFilter] ndk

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

        NdkClient.subscribe
            (Some author)
            (newSubscriptionId "account-metadata")
            [metadataFilter; contactsFilter; relayListFilter; mediaServersFilter; messageRelaysFilter; searchRelaysFilter; muteListFilter; bookmarksFilter]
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
    /// reposts, reactions and zap receipts, and what comes after. Each kind has a limit of its own, so
    /// reactions, the most numerous, leave room for the replies. Ndk keeps them open until the
    /// account is removed. Relays send what Ndk stored again, and Ndk ignores it: the stored
    /// notifications are read from Ndk. Messages are asked apart (`subscribeMessages`).
    let subscribeNotifications (ndk: NdkClient.NdkClient) (account: AuthorId) =
        let tagging kinds count =
            Filter.all |> Filter.kinds kinds |> Filter.referenceAuthor [ account ] |> Filter.limit count
        NdkClient.subscribe (Some account) (newSubscriptionId "notifications")
            [ tagging [ Kind.Text; Kind.Comment ] 100
              tagging [ Kind.Repost ] 50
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
        // Newest first
        NdkClient.events ndk
        |> List.tryFind (fun event -> event.Kind = Kind.DirectMessageRelays && AuthorId.equals event.PubKey author)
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
        | Repost of note: Event * relayHint: string
        /// The account's Blossom servers (BUD-03), dated after the list it replaces
        | MediaServerList of servers: Uri list * createdAt: DateTime
        /// One of the account's lists Settings changes (its follow list, kind 3; its relay list, kind
        /// 10002): all its tags and its content, dated after the list it replaces
        | ReplaceableList of kind: Kind * tags: Tag list * content: string * createdAt: DateTime
        /// A reaction to a note (NIP-25): "+", "-", an emoji, or a custom emoji (NIP-30): its
        /// shortcode between colons, with its picture
        | Reaction of note: Event * relayHint: string * content: string * emojiPicture: string option
        /// A deletion request (NIP-09) for events of the account's, with their kinds
        | Deletion of events: (EventId * Kind) list

    /// The files of `media` the text links to, each described by an "imeta" tag (NIP-92): clients
    /// learn its type, size and, when the server said, its dimensions before they download it
    let private withMedia (content: string) (media: Blossom.BlobDescriptor list) (event: Event.UnsignedEvent) =
        let described =
            media
            |> List.filter (fun file -> content.Contains file.Url)
            |> List.distinctBy _.Url
            |> List.map Blossom.imetaTag
        { event with Tags = event.Tags @ described }

    /// The signed event of a publication, with `proofOfWork` bits of proof of work (NIP-13) when
    /// they are more than 0: computing them takes a while, which `cancellation` cuts short
    /// (OperationCanceledException). The text of notes and replies is parsed: the profiles it
    /// mentions, the notes it quotes and its hashtags become tags.
    let signPublication (secret: SecretKey) (proofOfWork: int) (cancellation: Threading.CancellationToken) (publication: Publication) =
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
            Event.createRepost note relayHint
        | MediaServerList (servers, createdAt) ->
            { Blossom.createServerListEvent servers with CreatedAt = createdAt }
        | ReplaceableList (kind, tags, content, createdAt) ->
            { Event.create kind tags content with CreatedAt = createdAt }
        | Reaction (note, relayHint, content, emojiPicture) ->
            let reaction = Event.createReaction note relayHint content
            // A custom emoji has its picture in an "emoji" tag, which is the reaction's only one
            let shortcode = content.Trim().Trim ':'
            match emojiPicture with
            | Some picture when content.Trim() = $":{shortcode}:" && CustomEmoji.isShortcode shortcode ->
                { reaction with Tags = reaction.Tags @ [ CustomEmoji.tag shortcode picture ] }
            | _ -> reaction
        | Deletion events ->
            Event.createDeletionRequest events ""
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

    /// Fetch NIP-11 relay information document
    // One client for every picture, so their connections are reused
    let private pictureClient = lazy (new HttpClient(Timeout = TimeSpan.FromSeconds 30.0))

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

    let private relayDocumentClient =
        lazy (
            let client = new HttpClient(Timeout = TimeSpan.FromSeconds 10.0)
            client.DefaultRequestHeaders.Add("Accept", "application/nostr+json")
            // Some relays (nostr.wine) refuse a request without one
            client.DefaultRequestHeaders.Add("User-Agent", "Nostra/1.0")
            client)

    /// A relay's information document (NIP-11), and its JSON, indented. A relay answers with it
    /// at its address over http, to a request that accepts application/nostr+json.
    let fetchRelayDocument (relayUrl: string) = async {
        match RelayInformation.documentUrl relayUrl with
        | None -> return Error "its address is not a relay's (wss:// or ws://)"
        | Some url ->
            try
                let! response = relayDocumentClient.Value.GetAsync url |> Async.AwaitTask
                if response.IsSuccessStatusCode then
                    let! json = response.Content.ReadAsStringAsync() |> Async.AwaitTask
                    match RelayInformation.parse json with
                    | Ok document ->
                        let indented = Decode.fromString Decode.value json |> Result.map (Encode.toString 2) |> Result.defaultValue json
                        return Ok (document, indented)
                    | Error _ -> return Error "it answered with something that is not a relay information document"
                else
                    return Error $"it answered {int response.StatusCode} {response.ReasonPhrase}"
            with
            | :? Threading.Tasks.TaskCanceledException -> return Error "it did not answer in time"
            | ex -> return Error (ex.GetBaseException().Message)
    }

    /// Check if a string looks like a NIP-05 identifier (contains @)
    let isNip05Identifier (query: string) =
        query.Contains("@") && not (query.StartsWith("@"))

    /// Parse a NIP-05 identifier into (name, domain)
    let parseNip05 (identifier: string) =
        let parts = identifier.Split('@')
        if parts.Length = 2 then
            let name = if parts.[0] = "_" then "_" else parts.[0].ToLowerInvariant()
            let domain = parts.[1].ToLowerInvariant()
            Some (name, domain)
        else
            None

    /// The NIP-05 address typed (name@domain, or a domain's "_@domain"), lowercase, with "@"
    /// before it or not: none when the text is not one
    let tryNip05Address (text: string) =
        let address = text.Trim().TrimStart('@').ToLowerInvariant()
        match parseNip05 address with
        | Some (name, domain) when name <> "" && domain.Contains '.' && not (domain.StartsWith '.') && not (domain.EndsWith '.')
                                   && not (address |> Seq.exists Char.IsWhiteSpace) ->
            Some address
        | _ -> None

    /// Lookup a NIP-05 identifier and return the associated public key
    let lookupNip05 (identifier: string) = async {
        match parseNip05 identifier with
        | None -> return Error "Invalid NIP-05 identifier format"
        | Some (name, domain) ->
            try
                use client = new HttpClient()
                client.Timeout <- TimeSpan.FromSeconds(10.0)
                client.DefaultRequestHeaders.Add("User-Agent", "Nostra/1.0")

                let url = $"https://{domain}/.well-known/nostr.json?name={name}"
                let! response = client.GetAsync(url) |> Async.AwaitTask

                if response.IsSuccessStatusCode then
                    let! content = response.Content.ReadAsStringAsync() |> Async.AwaitTask

                    // Parse the JSON: {"names": {"username": "hex_pubkey"}}
                    let decoder =
                        Decode.field "names" (Decode.dict Decode.string)

                    match Decode.fromString decoder content with
                    | Ok names ->
                        match Map.tryFind name names with
                        | Some hexPubKey ->
                            match parseAuthorId hexPubKey with
                            | Ok author -> return Ok author
                            | Error e -> return Error $"Invalid public key in NIP-05 response: {e}"
                        | None ->
                            return Error $"Name '{name}' not found at {domain}"
                    | Error e ->
                        return Error $"Failed to parse NIP-05 response: {e}"
                else
                    return Error $"NIP-05 lookup failed: HTTP {int response.StatusCode}"
            with ex ->
                return Error $"NIP-05 lookup failed: {ex.GetBaseException().Message}"
    }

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

