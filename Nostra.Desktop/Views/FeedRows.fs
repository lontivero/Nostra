namespace Nostra.Desktop

open Avalonia.Media
open Nostra
open Nostra.Desktop.Infrastructure
open Nostra.Desktop.Store

/// What a card draws (`FeedRow`), taken from the feed's caches, and how rows compare: a
/// `VirtualList` draws a row again only when it changed (`sameRow`)
module FeedRows =
    open NoteContent
    open Feed

    /// One of the accounts a card can act as, as its menu lists it ("On behalf of")
    type AccountChoice = {
        Key: AuthorId
        Name: string
        Picture: string option
        Signing: Signing
        Color: IBrush
    }

    let private sameChoice (a: AccountChoice) (b: AccountChoice) =
        AuthorId.toBytes a.Key = AuthorId.toBytes b.Key && a.Name = b.Name && a.Picture = b.Picture && a.Signing = b.Signing
        && obj.ReferenceEquals(a.Color, b.Color)

    let sameKey (a: AuthorId option) (b: AuthorId option) =
        Option.map AuthorId.toBytes a = Option.map AuthorId.toBytes b

    /// Everything one note of the feed shows. The feed list redraws a note only when its row
    /// changes, so the row holds the parts of the caches that the note shows.
    type FeedRow = {
        Key: string
        Event: FeedEvent
        Author: UserProfile option
        // Profiles of the people the content mentions, notes it quotes, previews of its links
        Profiles: Map<byte[], UserProfile>
        Events: Map<byte[], FeedEvent>
        Previews: Map<string, UrlPreview>
        Pictures: PictureSettings
        // What its menu opens it with ("Open with")
        Applications: ExternalApp list
        // The amounts its zap buttons offer, in sats (App settings > Zaps)
        ZapAmounts: int64 list
        // The account the card acts as: its column's, or the one its menu set ("On behalf of").
        // Every action of the card is done as it, and what the card marks is its.
        Acting: AuthorId option
        // The account of the card's column, and whether the card acts as another
        ColumnAccount: AuthorId option
        OnBehalfOf: bool
        // The accounts the card can act as, which its menu lists
        Accounts: AccountChoice list
        // The newest reaction of the account to each note the row draws (its note, or the note
        // it reposts, and those it quotes), by the note's id in hex: its react button shows it
        // (`yourReactionTo`)
        YourReactions: Map<string, Reaction>
        // What was done with each of them, by the same key, which their buttons count (`countsFor`)
        Counts: Map<string, NoteCounts>
        // Whether the account can sign here, which a reply, a repost, a quote and a reaction
        // need: when it cannot, their buttons and menu items are disabled with the reason
        Signing: Signing
        // The notes and articles the row draws (it and those it quotes) that the account
        // bookmarked, which their menus and bookmark buttons say
        Bookmarked: Set<BookmarkList.Item>
        // Why the account's mute list and bookmarks cannot change now, if they cannot: the menu says it
        MuteBlocked: string option
        BookmarksBlocked: string option
        // The authors of the notes the row draws (it and those it quotes) that the account
        // follows, by the hex of their keys: their pictures have a mark
        Followed: Set<string>
    }

    /// What a card counts of a note, beside its buttons, as its thread does
    and NoteCounts = {
        // Its replies and comments, at every depth, those muted left out (`replyTree`)
        Replies: int
        Reposts: int
        Reactions: int
        // The sats of its zaps
        Sats: int64
    }

    let private noCounts = { Replies = 0; Reposts = 0; Reactions = 0; Sats = 0L }

    /// The account's reaction to a note the row draws, which its react button shows
    let yourReactionTo (row: FeedRow) (note: FeedEvent) =
        row.YourReactions |> Map.tryFind (EventId.toHex note.Id)

    /// What was done with a note the row draws, which its buttons count
    let countsFor (row: FeedRow) (note: FeedEvent) =
        row.Counts |> Map.tryFind (EventId.toHex note.Id) |> Option.defaultValue noCounts

    /// The profile of the author of a note the row draws: its own note's, or of one it reposts
    /// or quotes
    let authorOf (row: FeedRow) (note: FeedEvent) =
        if EventId.toBytes note.Id = EventId.toBytes row.Event.Id then row.Author
        else row.Profiles |> Map.tryFind (NostrService.authorIdToBytes note.Author)

    /// Whether the author is the account the row acts as
    let isActing (row: FeedRow) (author: AuthorId) = row.Acting |> Option.exists (AuthorId.equals author)

    /// The accounts a card can act as, as its menu lists them
    let private choices (model: Model) =
        model.Accounts |> List.map (fun view -> ({ Key = view.Key; Name = view.Name; Picture = view.Picture; Signing = view.Signing; Color = view.Color } : AccountChoice))

    /// What was done with a note that the feed knows of: its thread counts the same
    let countsOf (model: Model) (note: FeedEvent) =
        let interactions = NoteInteractions.ofEvent note model.Interactions
        { Replies = (replyTree model 0 note).Length
          Reposts = interactions.Reposts.Count
          Reactions = interactions.Reactions.Count
          Sats = NoteInteractions.totalSats interactions }

    let feedRow (store: DomainStore) (model: Model) (event: FeedEvent) =
        let entries (cache: Map<'key, 'value>) (keys: 'key list) =
            keys
            |> List.choose (fun key -> cache |> Map.tryFind key |> Option.map (fun value -> key, value))
            |> Map.ofList
        let profileOf = profileOf store model

        let quotesOf (note: FeedEvent) =
            contentParts note.Content
            |> List.choose (quoteKey >> Option.bind (fun key -> model.EventCache |> Map.tryFind key))
        // The note a repost shares, which its card draws as its own, at the repost's level
        // (`quotesBelow`)
        let reposted = repostedNote model.EventCache event
        // The notes the card's note quotes are drawn inside it, and so are the notes they quote,
        // down to maxQuoteDepth, so the row also carries what they show (and a repost's note).
        // Counted from the repost's level, a repost's quotes stopped a level short: their cards
        // were drawn without what the row carries for them, such as their counts.
        let quotedNotes =
            let rec down depth notes =
                if depth > maxQuoteDepth || List.isEmpty notes then []
                else notes @ down (depth + 1) (List.collect quotesOf notes)
            Option.toList reposted @ down 1 (quotesOf (reposted |> Option.defaultValue event))
        let parts = contentParts event.Content @ (quotedNotes |> List.collect (fun quoted -> contentParts quoted.Content))
        // What the links of the note and of its quotes name, for their tips: the notes loaded, and
        // whom they name
        let linked = contentLinks event.Content @ (quotedNotes |> List.collect (fun quoted -> contentLinks quoted.Content))
        let linkedAuthors =
            (linked
             |> List.choose (function
                 | Content.MentionPart (author, _) | Content.EventPart (_, _, Some author) | Content.AddressPart (_, author, _, _) -> Some author
                 | _ -> None))
            @ (linked |> List.choose (quoteKey >> Option.bind (fun key -> model.EventCache |> Map.tryFind key)) |> List.map _.Author)
        let mentioned =
            (parts |> List.choose (function Content.MentionPart (author, _) -> Some author | _ -> None)) @ linkedAuthors
            |> List.map NostrService.authorIdToBytes
            |> entries model.ProfileCache
            |> Map.map (fun _ profile -> withPictureShown model.Pictures.ProfilePictures profile)
        // The notes the row draws, whose buttons act on them and count what was done with
        // them: its note, or the note a repost shares, and the notes it quotes
        let drawn =
            (reposted |> Option.defaultValue event) :: quotedNotes
            |> List.distinctBy (fun note -> EventId.toHex note.Id)
        // Whom the card acts as: set for the note it shows (a repost's note), else its column's
        let acting = actingFor (reposted |> Option.defaultValue event) model

        { Key = System.Convert.ToHexString(EventId.toBytes event.Id)
          Event = event
          Author = profileOf event.Author
          Profiles =
            quotedNotes
            |> List.fold (fun profiles quoted ->
                match profileOf quoted.Author with
                | Some profile -> profiles |> Map.add (NostrService.authorIdToBytes quoted.Author) profile
                | None -> profiles) mentioned
          Events =
            parts @ linked
            |> List.choose quoteKey
            |> entries model.EventCache
          Previews =
            parts
            |> List.choose (function Content.UrlPart url -> Some url | _ -> None)
            |> entries model.UrlPreviewCache
          Pictures = model.Pictures
          Applications = model.Applications
          ZapAmounts = model.ZapAmounts
          YourReactions =
            match acting with
            | Some view ->
                drawn
                |> List.choose (fun note ->
                    NoteInteractions.ofEvent note model.Interactions
                    |> NoteInteractions.reactionBy view.Key
                    |> Option.map (fun reaction -> EventId.toHex note.Id, reaction))
                |> Map.ofList
            | None -> Map.empty
          Counts = drawn |> List.map (fun note -> EventId.toHex note.Id, countsOf model note) |> Map.ofList
          Acting = acting |> Option.map _.Key
          ColumnAccount = model.Acting.Account
          OnBehalfOf = not (sameKey (acting |> Option.map _.Key) model.Acting.Account)
          Accounts = choices model
          Signing = acting |> Option.map _.Signing |> Option.defaultValue Signing.NoKey
          Bookmarked =
            match acting with
            | Some view when not view.Bookmarked.IsEmpty ->
                event :: quotedNotes
                |> List.map bookmarkItem
                |> List.filter view.Bookmarked.Contains
                |> Set.ofList
            | _ -> Set.empty
          MuteBlocked = acting |> Option.bind _.MuteBlocked
          BookmarksBlocked = acting |> Option.bind _.BookmarksBlocked
          Followed =
            match acting with
            | Some view when not view.Followed.IsEmpty ->
                event :: quotedNotes
                // Not the account's own notes, even when it follows itself
                |> List.filter (fun note -> followedBy acting note.Author)
                |> List.map (fun note -> AuthorId.toHex note.Author)
                |> Set.ofList
            | _ -> Set.empty }

    // Rows are rebuilt on every render, so their parts are compared by reference first.
    // Profile pictures are compared by reference only: comparing their bytes is too slow.
    let sameEvent (a: FeedEvent) (b: FeedEvent) = obj.ReferenceEquals(a, b) || a = b

    let sameProfile (a: UserProfile) (b: UserProfile) =
        obj.ReferenceEquals(a, b)
        || ({ a with PictureData = None } = { b with PictureData = None }
            && match a.PictureData, b.PictureData with
               | Some x, Some y -> obj.ReferenceEquals(x, y)
               | None, None -> true
               | _ -> false)

    let sameOption same (a: 'value option) (b: 'value option) =
        match a, b with
        | Some x, Some y -> same x y
        | None, None -> true
        | _ -> false

    let sameEntries same (a: Map<'key, 'value>) (b: Map<'key, 'value>) =
        a.Count = b.Count
        && a |> Map.forall (fun key value -> b |> Map.tryFind key |> Option.exists (same value))

    let sameRow (a: FeedRow) (b: FeedRow) =
        sameEvent a.Event b.Event
        && sameOption sameProfile a.Author b.Author
        && sameEntries sameProfile a.Profiles b.Profiles
        && sameEntries sameEvent a.Events b.Events
        && sameEntries (=) a.Previews b.Previews
        && a.Pictures = b.Pictures
        && a.Applications = b.Applications
        && a.ZapAmounts = b.ZapAmounts
        && a.YourReactions = b.YourReactions
        && a.Counts = b.Counts
        && sameKey a.Acting b.Acting
        && sameKey a.ColumnAccount b.ColumnAccount
        && a.OnBehalfOf = b.OnBehalfOf
        && a.Accounts.Length = b.Accounts.Length
        && List.forall2 sameChoice a.Accounts b.Accounts
        && a.Signing = b.Signing
        && a.Bookmarked = b.Bookmarked
        && a.MuteBlocked = b.MuteBlocked
        && a.BookmarksBlocked = b.BookmarksBlocked
        && a.Followed = b.Followed
