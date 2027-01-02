namespace Nostra.Desktop

open System
open System.Text.RegularExpressions
open Nostra

/// What someone typed or pasted where a key is wanted: the boxes that follow, mute or write to
/// someone, add an account or give its secret key all read it with `TypedKey.read`
[<RequireQualifiedAccess>]
type TypedKey =
    | Blank
    /// Someone's public key: an npub, an nprofile (with the relays it names) or 64 hex digits
    | Public of AuthorId * relays: string list
    /// A secret key (nsec), or text that holds one that does not read (a typo): a box never
    /// keeps it on screen
    | Secret of SecretKey option
    /// A secret key encrypted with a password (NIP-49's ncryptsec), or why it does not read. A
    /// box never keeps it on screen either: whoever has it can try passwords on it.
    | Encrypted of Result<EncryptedSecretKey, string>
    /// Another NIP-19 code: a note, an event, an address, a relay
    | OtherCode
    /// No key: a name, an address, a word...
    | NotAKey

[<RequireQualifiedAccess>]
module TypedKey =

    /// Whether the text holds a secret key (nsec) or an encrypted one (ncryptsec), in either
    /// case, anywhere: a box hides it as it is typed, clears it when it is refused, and Search
    /// never searches for it
    let holdsSecret (text: string) =
        Regex.IsMatch(text, @"\b(nsec|ncryptsec)1", RegexOptions.IgnoreCase)

    /// Reads a key alone, with spaces around it or after "nostr:" (NIP-21), as written or copied:
    /// a NIP-19 code in lowercase or uppercase (bech32 is one or the other, and QR codes hold
    /// uppercase), a hex key in either case
    let read (text: string) : TypedKey =
        let text = text.Trim()
        let text = if text.StartsWith("nostr:", StringComparison.OrdinalIgnoreCase) then text.Substring "nostr:".Length else text
        // A code in uppercase is read in lowercase; one in mixed case does not read, as bech32 says
        let code = if text = text.ToUpperInvariant() then text.ToLowerInvariant() else text
        if text = "" then TypedKey.Blank
        elif code.StartsWith($"{EncryptedSecretKey.prefix}1", StringComparison.OrdinalIgnoreCase) then
            TypedKey.Encrypted (EncryptedSecretKey.parse code)
        else
            match Shareable.decode code with
            | Some (NPub author) -> TypedKey.Public (author, [])
            | Some (NProfile (author, relays)) -> TypedKey.Public (author, relays)
            | Some (NSec secret) -> TypedKey.Secret (Some secret)
            | Some _ -> TypedKey.OtherCode
            | None when holdsSecret text -> TypedKey.Secret None
            | None ->
                match AuthorId.parse (text.ToLowerInvariant()) with
                | Ok author -> TypedKey.Public (author, [])
                | Error _ -> TypedKey.NotAKey

    /// Why a box that wants someone's public key refuses a secret key, which it clears: `toDo`
    /// says what the box is for ("follow someone")
    let secretRefusal (toDo: string) =
        $"That is a secret key (nsec or ncryptsec): it gives whoever has it your account, and was cleared from the box. To {toDo}, paste their public key (npub)."

/// Whether an account can sign here (notes, reactions, its lists, private messages...), and
/// why not: what every action that needs its secret key shows when it cannot
[<RequireQualifiedAccess>]
type Signing =
    /// Its secret key is here
    | Ready
    /// Its secret key is saved encrypted with a password (NIP-49), not typed yet
    | Locked
    /// Only its public key is here: it reads, and cannot sign
    | NoKey

module Signing =
    let isReady (signing: Signing) = signing = Signing.Ready

// Account represents a user identity
type Account = {
    Name: string
    PublicKey: AuthorId
    // The key it signs with. None while it is read only, or locked.
    SecretKey: SecretKey option
    // Its secret key as saved when it is protected by a password (NIP-49): an account with this
    // and no `SecretKey` is locked until the password is typed
    Encrypted: EncryptedSecretKey option
    Picture: string option
    Relays: string list
    Following: AuthorId list
}

module Account =
    let private shortNpub (publicKey: AuthorId) =
        let npub = Shareable.encodeNpub publicKey
        $"{npub[..12]}..."

    /// An account known only by its keys. Without a secret key it can read but not publish.
    /// Until its profile is known, it is named after its npub.
    let create (publicKey: AuthorId) (secretKey: SecretKey option) = {
        Name = shortNpub publicKey
        PublicKey = publicKey
        SecretKey = secretKey
        Encrypted = None
        Picture = None
        Relays = []
        Following = []
    }

    /// An account whose secret key is saved encrypted with a password: locked until it is typed
    let locked (publicKey: AuthorId) (encrypted: EncryptedSecretKey) =
        { create publicKey None with Encrypted = Some encrypted }

    /// Whether it can sign here, and why not
    let signing (account: Account) =
        match account.SecretKey, account.Encrypted with
        | Some _, _ -> Signing.Ready
        | None, Some _ -> Signing.Locked
        | None, None -> Signing.NoKey

    /// Whether its secret key is saved encrypted and its password was not typed yet
    let isLocked (account: Account) =
        signing account = Signing.Locked

    /// The name and picture of the account's profile; an account without a name keeps its npub
    let withProfile (name: string option) (picture: string option) (account: Account) =
        { account with
            Name = name |> Option.defaultValue (shortNpub account.PublicKey)
            Picture = picture }

    /// The keys of an account, from an nsec, an npub, an nprofile or a public key in hex, read as
    /// every key box reads them (`TypedKey.read`). The form that adds accounts also takes NIP-05
    /// addresses, looked up before: its refusal names them.
    let parseKey (text: string) : Result<AuthorId * SecretKey option, string> =
        match TypedKey.read text with
        | TypedKey.Secret (Some secret) -> Ok (SecretKey.getPubKey secret, Some secret)
        | TypedKey.Secret None -> Error "That is not a valid nsec key."
        | TypedKey.Public (publicKey, _) -> Ok (publicKey, None)
        | TypedKey.Encrypted (Error reason) -> Error reason
        | TypedKey.Encrypted (Ok _) -> Error "An ncryptsec opens with its password."
        | TypedKey.Blank | TypedKey.OtherCode | TypedKey.NotAKey ->
            if text.Trim().StartsWith("npub", StringComparison.OrdinalIgnoreCase) then Error "That is not a valid npub key."
            else Error "Enter an nsec, an npub, an nprofile, a public key in hex (64 characters) or a NIP-05 address (name@domain)."

// Navigation
type AppPage =
    | HomePage
    /// The articles (NIP-23) of the authors the account follows, and those they repost
    | ArticlesPage
    | NotificationsPage
    /// Private messages (NIP-17)
    | MessagesPage
    | BookmarksPage
    | SearchPage
    | SettingsPage

/// Where a page opens, from the column of what asked for it (a note, a profile picture, a
/// relay...): in place of what that column shows, which its Back shows again (a left click,
/// "Open here"), or in a new column right of it (a middle click, "Open right")
type Opening =
    | Here
    | Right

// Pure domain type - profile data from Nostr (no UI state like IsFollowed)
type UserProfile = {
    AuthorId: AuthorId
    Name: string option
    DisplayName: string option
    About: string option
    Picture: string option
    PictureData: byte[] option  // Cached image data
    Nip05: string option
    /// Where zaps to them are paid (`Domain.Profile.Lightning`): None, they cannot be zapped
    Lightning: string option
}

module UserProfile =
    let empty authorId = {
        AuthorId = authorId
        Name = None
        DisplayName = None
        About = None
        Picture = None
        PictureData = None
        Nip05 = None
        Lightning = None
    }

// Feed events
type FeedEvent = {
    Id: EventId
    Author: AuthorId
    AuthorName: string option
    Content: string
    CreatedAt: DateTime
    Kind: Kind
    ReplyTo: EventId option
    Relays: string list
    RawJson: string
    /// The bits of proof of work of the note (NIP-13), if it claims any
    ProofOfWork: int option
    /// What the note says of the files it links to (NIP-92 "imeta"), by URL (`Content.mediaOf`)
    Media: Map<string, Map<string, string>>
    /// The pictures of the custom emoji (NIP-30) its content writes, by shortcode (`CustomEmoji.ofTags`)
    Emoji: Map<string, string>
    /// Its "t" tags, lowercase: the hashtags it is filed under, which a mute list can hide
    Hashtags: string list
    /// The note that starts its thread, for a reply or a comment (NIP-10, NIP-22): a mute list can
    /// hide the thread
    Root: EventId option
    /// What an article's tags say of it (NIP-23): its title, summary and picture, which its card
    /// shows above its text. None for the other kinds.
    Article: Article option
    /// For a comment (NIP-22) on an event with an address (an article), that address (its "a"
    /// tag): it counts for every version of it, not only the one its "e" tag names
    ReplyToAddress: string option
    /// For a comment in the thread of an event with an address, that address (its "A" tag): the
    /// thread asks for every comment in it
    RootAddress: string option
    /// For a generic repost (NIP-18, kind 16) of an event with an address, such as an article,
    /// that address (its "a" tag, its key lowercase): a list of articles shows each once
    RepostedAddress: string option
}

module FeedEvent =

    /// The address of an article (NIP-01), which names it in all its versions. None for the
    /// other kinds.
    let address (note: FeedEvent) =
        note.Article |> Option.map (fun article -> Event.address Kind.Article note.Author article.Identifier)

    /// The address of the event a thread starts with, when it has one: an article's own, or the
    /// root of a comment under one
    let threadAddress (note: FeedEvent) =
        note.RootAddress |> Option.orElse (address note)

    /// What a list that shows each article once knows a note by: an article's address, or the
    /// address of the article a repost shares, else its id
    let listKey (note: FeedEvent) =
        address note |> Option.orElse note.RepostedAddress |> Option.defaultValue (EventId.toHex note.Id)

/// An application that shows what a NIP-19 code names, by its address: the code goes after its
/// URI, so ("njump.me", "https://njump.me/") opens https://njump.me/nevent1... in the browser.
/// Settings > Content lists them, saved in config.json, and every event's menu opens the event
/// with one ("Open with").
type ExternalApp = {
    Name: string
    Uri: string
}

module ExternalApp =

    /// The address that shows what the code names in the application
    let urlFor (code: string) (app: ExternalApp) = app.Uri + code

    /// The application a user types, among those there are: a name of its own, and a web address
    /// for the code to go after. A site's address alone gets its "/": https://njump.me opens
    /// https://njump.me/nevent1..., not https://njump.menevent1...
    let parse (name: string) (uri: string) (apps: ExternalApp list) : Result<ExternalApp, string> =
        let name = name.Trim()
        let uri = uri.Trim()
        if name = "" then
            Error "Give the application a name."
        elif apps |> List.exists (fun app -> String.Equals(app.Name, name, StringComparison.OrdinalIgnoreCase)) then
            Error $"There is an application named {name} already."
        else
            match Uri.TryCreate(uri, UriKind.Absolute) with
            | true, address when address.Scheme = Uri.UriSchemeHttps || address.Scheme = Uri.UriSchemeHttp ->
                let isSiteAlone = address.AbsolutePath = "/" && address.Query = "" && address.Fragment = "" && not (uri.EndsWith "/")
                Ok { Name = name; Uri = if isSiteAlone then uri + "/" else uri }
            | _ -> Error "Its URI must be a web address (https://...), which the event's code goes after."

/// Which notes a list of notes shows: those an author posted, their articles, those tagged with
/// a hashtag, or those a relay has
type NoteSource =
    | ByAuthor of AuthorId
    /// The articles an author published (NIP-23, kind 30023), each in its newest version
    | ArticlesBy of AuthorId
    /// Notes with the hashtag in a "t" tag, as relays find them. Hashtags are told apart
    /// regardless of case.
    | WithHashtag of string
    /// The notes a relay has, whoever posted them: asked of that relay alone
    | OnRelay of string
    /// The articles the authors the account follows published or reposted (NIP-23, NIP-18):
    /// each article once, in its newest version or its newest repost
    | FollowedArticles

module NoteSource =
    let same (a: NoteSource) (b: NoteSource) =
        match a, b with
        | ByAuthor x, ByAuthor y -> AuthorId.equals x y
        | ArticlesBy x, ArticlesBy y -> AuthorId.equals x y
        | WithHashtag x, WithHashtag y -> String.Equals(x, y, StringComparison.OrdinalIgnoreCase)
        | OnRelay x, OnRelay y -> RelayInformation.normalizeUrl x = RelayInformation.normalizeUrl y
        | FollowedArticles, FollowedArticles -> true
        | _ -> false

/// What a feed lists, newest first, as the relays send it: the notes of an author and of whom they
/// follow, or those tagged with the hashtags of one of an account's tag feeds (a NIP-51 interest
/// set, by its "d" tag; see Tag feeds)
type FeedOf =
    | Follows of AuthorId
    | Tagged of account: AuthorId * identifier: string

module FeedOf =
    /// What names it in maps: an author's feed by the hex of their key, as before tag feeds
    let key (feed: FeedOf) =
        match feed with
        | Follows author -> AuthorId.toHex author
        | Tagged (account, identifier) -> $"tags:{AuthorId.toHex account}:{identifier}"

    /// Whose feed it is: the author whose follows it lists, or the account whose tag feed it is
    let owner (feed: FeedOf) =
        match feed with
        | Follows author | Tagged (author, _) -> author

    let same (a: FeedOf) (b: FeedOf) = key a = key b

/// A reaction (NIP-25) to a note: an emoji, or "+" and "-" for a like and a dislike, or a custom
/// emoji (NIP-30): its shortcode between colons, with its picture. It names the note by its id,
/// its address (an article's), or both.
type Reaction = {
    Id: EventId
    /// The note's id, its last "e" tag: None when it names the note by its address alone
    Note: EventId option
    Author: AuthorId
    Content: string
    /// The picture of the custom emoji its content is (`CustomEmoji.ofReaction`)
    EmojiPicture: string option
    CreatedAt: DateTime
    /// The address of the event, when it has one (its "a" tag): it counts for every version
    Address: string option
}

/// A zap (NIP-57) of a note, read from its receipt. It names the note by its id, its address (an
/// article's), or both.
type Zap = {
    Id: EventId
    /// The note zapped. None, and no `Address`, for a zap of a profile, which no note counts.
    Note: EventId option
    /// The address of the note zapped, when it has one: it counts for every version
    Address: string option
    /// Who paid: the author of the zap request the receipt carries. None for an anonymous or a
    /// private zap (see Zaps).
    Sender: AuthorId option
    Sats: int64
    Comment: string
    CreatedAt: DateTime
    /// The invoice paid, in lowercase: the zap dialog knows by it that its invoice was paid
    Invoice: string option
    /// Who signed the receipt: the payee's Lightning server, for the zap dialog to believe it
    Receipter: AuthorId
}

/// A repost (NIP-18) of a note, or of an article (a generic repost), which it names by its id,
/// its address, or both
type NoteRepost = {
    Id: EventId
    Note: EventId option
    /// The address of the event reposted, when it has one: it counts for every version
    Address: string option
    Author: AuthorId
    CreatedAt: DateTime
}

/// What others did with a note, each event by its id bytes so it counts once
type NoteInteractions = {
    /// The notes that reply to it directly
    Replies: Set<byte[]>
    Reposts: Map<byte[], NoteRepost>
    Reactions: Map<byte[], Reaction>
    Zaps: Map<byte[], Zap>
}

module NoteInteractions =
    let empty = { Replies = Set.empty; Reposts = Map.empty; Reactions = Map.empty; Zaps = Map.empty }

    // What was done with an event with an address (an article) in any of its versions is kept
    // under the address too. Its bytes are never 32 long, as an id's are.
    let private addressKey (address: string) = Text.Encoding.UTF8.GetBytes address

    let private changeAt (key: byte[]) (change: NoteInteractions -> NoteInteractions) (interactions: Map<byte[], NoteInteractions>) =
        let current = interactions |> Map.tryFind key |> Option.defaultValue empty
        interactions |> Map.add key (change current)

    let private change (note: EventId) = changeAt (EventId.toBytes note)

    /// A reply to a note, or a comment on an event, by the id it names, and by the address it
    /// names when it has one (`FeedEvent.ReplyToAddress`)
    let addReply (reply: FeedEvent) (interactions: Map<byte[], NoteInteractions>) =
        let add = fun note -> { note with Replies = note.Replies |> Set.add (EventId.toBytes reply.Id) }
        let interactions =
            match reply.ReplyTo with
            | Some parent -> change parent add interactions
            | None -> interactions
        match reply.ReplyToAddress with
        | Some address -> changeAt (addressKey address) add interactions
        | None -> interactions

    // Under the event's id and its address, those it names: an article's in any of its versions
    let private changeTarget (note: EventId option) (address: string option) (change: NoteInteractions -> NoteInteractions) (interactions: Map<byte[], NoteInteractions>) =
        let interactions =
            match note with
            | Some note -> changeAt (EventId.toBytes note) change interactions
            | None -> interactions
        match address with
        | Some address -> changeAt (addressKey address) change interactions
        | None -> interactions

    let addRepost (repost: NoteRepost) =
        changeTarget repost.Note repost.Address (fun note -> { note with Reposts = note.Reposts |> Map.add (EventId.toBytes repost.Id) repost })

    let addReaction (reaction: Reaction) =
        changeTarget reaction.Note reaction.Address (fun note -> { note with Reactions = note.Reactions |> Map.add (EventId.toBytes reaction.Id) reaction })

    let removeReaction (reaction: Reaction) =
        changeTarget reaction.Note reaction.Address (fun note -> { note with Reactions = note.Reactions |> Map.remove (EventId.toBytes reaction.Id) })

    let addZap (zap: Zap) =
        changeTarget zap.Note zap.Address (fun note -> { note with Zaps = note.Zaps |> Map.add (EventId.toBytes zap.Id) zap })

    let ofNote (note: EventId) (interactions: Map<byte[], NoteInteractions>) =
        interactions |> Map.tryFind (EventId.toBytes note) |> Option.defaultValue empty

    /// What was done with an event: with an article, in any of its versions
    let ofEvent (event: FeedEvent) (interactions: Map<byte[], NoteInteractions>) =
        let byId = ofNote event.Id interactions
        match FeedEvent.address event |> Option.bind (fun address -> interactions |> Map.tryFind (addressKey address)) with
        | Some byAddress ->
            let merge (a: Map<byte[], 'T>) (b: Map<byte[], 'T>) = Map.fold (fun merged key value -> Map.add key value merged) a b
            { Replies = Set.union byId.Replies byAddress.Replies
              Reposts = merge byId.Reposts byAddress.Reposts
              Reactions = merge byId.Reactions byAddress.Reactions
              Zaps = merge byId.Zaps byAddress.Zaps }
        | None -> byId

    let totalSats (note: NoteInteractions) =
        note.Zaps |> Map.values |> Seq.sumBy _.Sats

    /// How a reaction's content is shown: a like as 👍, a dislike as 👎, anything else as it is
    let emojiOf (content: string) =
        match content.Trim() with
        | "" | "+" -> "👍"
        | "-" -> "👎"
        | content -> content

    /// How a reaction is shown (`emojiOf`)
    let emoji (reaction: Reaction) = emojiOf reaction.Content

    /// What a reaction with an emoji is published as (NIP-25): 👍 as "+", 👎 as "-"
    let contentOf (emoji: string) =
        match emoji with
        | "👍" -> "+"
        | "👎" -> "-"
        | other -> other

    /// An author's reactions to a note, the newest first. NIP-25 allows several; the app keeps one.
    let reactionsBy (author: AuthorId) (note: NoteInteractions) =
        note.Reactions
        |> Map.values
        |> Seq.filter (fun reaction -> AuthorId.equals reaction.Author author)
        |> Seq.sortByDescending _.CreatedAt
        |> List.ofSeq

    /// The newest of an author's reactions to a note, if they reacted
    let reactionBy (author: AuthorId) (note: NoteInteractions) =
        reactionsBy author note |> List.tryHead

/// What someone did that the account is told of (see `NostrService.notificationOf`)
type NotificationAction =
    /// A note replying to the account's note, or to a note in a thread it is in (NIP-10)
    | Replied of FeedEvent
    /// A comment (NIP-22) answering the account's note, or a note in a thread it is in
    | Commented of FeedEvent
    /// A note quoting one of the account's notes (a "q" tag, NIP-18)
    | Quoted of FeedEvent
    /// A note naming the account that neither replies nor quotes
    | Mentioned of FeedEvent
    /// A reaction (NIP-25) to the account's note, as `NoteInteractions.emoji` shows it, with the
    /// picture of its custom emoji (NIP-30)
    | Reacted of emoji: string * picture: string option
    /// A repost (NIP-18, kind 6) of the account's note
    | Reposted
    /// A zap (NIP-57) of the account's note, or of the account
    | Zapped of sats: int64 * comment: string
    /// A direct message (NIP-04, kind 4). The app cannot read it yet.
    | DirectMessage

/// Something the account is told of: an event of someone else's that tags it ("p")
type Notification = {
    /// The event's
    Id: EventId
    /// Who did it. None: an anonymous zap
    From: AuthorId option
    CreatedAt: DateTime
    /// The note it is about: the one replied to, commented on, quoted, reposted, reacted to or zapped
    About: EventId option
    /// The address of what it is about, when the event names one (an article's, NIP-23): a
    /// quote by naddr names it by its address alone, with no `About`
    AboutAddress: string option
    Action: NotificationAction
}

module Notification =
    /// The note of a reply, comment, quote or mention, which shows as a note card
    let note (notification: Notification) =
        match notification.Action with
        | Replied note | Commented note | Quoted note | Mentioned note -> Some note
        | Reacted _ | Reposted | Zapped _ | DirectMessage -> None

/// When an account last looked at its notifications: the ones that came after are new
type NotificationsSeen = {
    /// When (UTC)
    At: DateTime
    /// The notifications (event ids, hex) it saw then that were dated close enough to `At` to
    /// count as new otherwise: relays deliver late
    Ids: Set<string>
}

/// A private message (NIP-17) of the account's rooms, sent or received: the chat message (kind
/// 14) a gift wrap held, which only the members of its room can read
type ChatMessage = {
    /// The chat message's, the same in each member's gift wrap
    Id: EventId
    From: AuthorId
    /// The members of its room: its author and its receivers, in the order of their keys
    Members: AuthorId list
    /// What names its room (`PrivateMessage.roomKey`)
    Room: string
    /// When it was sent: the chat message's date. Its gift wrap is dated up to 2 days back.
    CreatedAt: DateTime
    Content: string
    /// The message it answers
    ReplyTo: EventId option
    /// The subject it gives the room: the newest is the room's
    Subject: string option
    /// A file (kind 15), which the app does not show: its content is the address of the file,
    /// encrypted
    IsFile: bool
    /// The pictures of the custom emoji (NIP-30) its content writes, by shortcode
    Emoji: Map<string, string>
}

module ChatMessage =
    /// The message a rumor is, when it is a chat message or a file
    let ofRumor (rumor: Rumor) : ChatMessage option =
        match rumor.Kind with
        | Kind.ChatMessage | Kind.FileMessage ->
            let members = PrivateMessage.members rumor
            Some {
                Id = rumor.Id
                From = rumor.PubKey
                Members = members
                Room = PrivateMessage.roomKey members
                CreatedAt = rumor.CreatedAt
                Content = rumor.Content
                ReplyTo = PrivateMessage.replyTo rumor
                Subject = PrivateMessage.subject rumor
                IsFile = rumor.Kind = Kind.FileMessage
                Emoji = CustomEmoji.ofTags rumor.Tags }
        | _ -> None

    /// The other members of its room, for `account`: none in a room of the account alone
    let othersFor (account: AuthorId) (members: AuthorId list) =
        members |> List.filter (AuthorId.equals account >> not)

/// What an account read of its private messages: a message of someone else's dated after both
/// times is unread
type MessagesRead = {
    /// When the app first opened the account's messages: those sent before count as read, or an
    /// account's history would be all unread
    Since: DateTime
    /// When the account last read each room, by its key
    Rooms: Map<string, DateTime>
}

// Connection status (for NostrService compatibility)
type ConnectionStatus =
    | Disconnected
    | Connecting
    | Connected

// Relay connection
type RelayStatus =
    | RelayDisconnected
    | RelayConnecting
    | RelayConnected
    | RelayError of string

type RelayConfig = {
    Url: string
    Status: RelayStatus
    Enabled: bool
}

/// What a relay told the app, or what went wrong with it
type RelayLogKind =
    /// A NOTICE: what the relay wanted to tell
    | LogNotice
    /// It ended a subscription (CLOSED), named by its id
    | LogClosed of subscription: string
    /// It did not take a note published on it (OK false), or could not be reached to take it
    | LogRefused of EventId
    /// The app could not connect to it, or lost the connection
    | LogConnectionFailed
    /// The account could not log in on it (NIP-42): it refused the login or did not answer it
    | LogLoginFailed of AuthorId

type RelayLogEntry = {
    /// When it happened (UTC)
    At: DateTime
    Kind: RelayLogKind
    Message: string
}

module RelayLog =
    /// How many entries are kept of each relay: the latest
    let size = 20

/// What is known of a relay's information document (NIP-11)
type RelayDocument =
    /// Asked for, not answered yet
    | DocumentLoading
    /// The document, and its JSON as the relay sent it, indented
    | DocumentLoaded of RelayInformation.Document * json: string
    /// The relay did not answer with a document that could be read
    | DocumentFailed of string

module RelayDocument =
    let document = function
        | DocumentLoaded (document, _) -> Some document
        | DocumentLoading | DocumentFailed _ -> None

// Stats for status panel
type ConnectionStats = {
    EventsReceived: int
    EventsStored: int
    RelaysConnected: int
    ActiveSubscriptions: int
}
/// Whether the app shows a kind of picture, and whether it keeps on disk the pictures it downloads
type PictureChoice =
    | DoNotDisplay
    /// Downloaded each time the app runs, and kept in memory until it closes
    | Display
    /// Kept on disk too, and read from there the next time
    | DisplayAndCache

/// The kinds of pictures Settings > Content has a choice for
type PictureKind =
    /// Authors' pictures, and the banners of their pages
    | ProfilePictures
    | NotePictures
    /// The pictures of link previews, and of the posts on X notes link to
    | LinkPreviewPictures
    /// A note's picture opened in the image viewer, downloaded at its own size
    | FullSizePictures

type PictureSettings = {
    ProfilePictures: PictureChoice
    NotePictures: PictureChoice
    LinkPreviewPictures: PictureChoice
    FullSizePictures: PictureChoice
}

module PictureSettings =
    let defaults = {
        ProfilePictures = DisplayAndCache
        NotePictures = Display
        LinkPreviewPictures = Display
        FullSizePictures = Display
    }

    let kinds = [ ProfilePictures; NotePictures; LinkPreviewPictures; FullSizePictures ]

    let choiceOf (kind: PictureKind) (settings: PictureSettings) =
        match kind with
        | ProfilePictures -> settings.ProfilePictures
        | NotePictures -> settings.NotePictures
        | LinkPreviewPictures -> settings.LinkPreviewPictures
        | FullSizePictures -> settings.FullSizePictures

    let withChoice (kind: PictureKind) (choice: PictureChoice) (settings: PictureSettings) =
        match kind with
        | ProfilePictures -> { settings with ProfilePictures = choice }
        | NotePictures -> { settings with NotePictures = choice }
        | LinkPreviewPictures -> { settings with LinkPreviewPictures = choice }
        | FullSizePictures -> { settings with FullSizePictures = choice }

/// The proof of work (NIP-13) the accounts give the events they publish, in bits, by the hex of
/// their public key (Settings > Content). An account it does not name gives none.
module ProofOfWork =
    /// Each bit doubles the work: 32 bits take minutes
    let maxBits = 32

    let clamp (bits: int) = bits |> max 0 |> min maxBits

    let ofAccount (account: AuthorId) (settings: Map<string, int>) =
        settings |> Map.tryFind (AuthorId.toHex account) |> Option.defaultValue 0

    let withAccount (account: AuthorId) (bits: int) (settings: Map<string, int>) =
        match clamp bits with
        | 0 -> settings |> Map.remove (AuthorId.toHex account)
        | bits -> settings |> Map.add (AuthorId.toHex account) bits

/// Whether an account's events say they were published with the app (NIP-89's "client" tag).
/// They do unless the account chose otherwise: the accounts that did are kept, by the hex of
/// their public key.
module ClientTagChoice =

    let ofAccount (account: AuthorId) (leftOut: Set<string>) =
        not (leftOut.Contains (AuthorId.toHex account))

    let withAccount (account: AuthorId) (namesClient: bool) (leftOut: Set<string>) =
        if namesClient then leftOut.Remove (AuthorId.toHex account)
        else leftOut.Add (AuthorId.toHex account)

/// The amounts a note's zap button offers, in sats, in App settings > Zaps: the same for every
/// account
module ZapAmounts =
    let defaults = [ 21L; 42L; 100L; 500L; 1000L; 2100L ]

    /// The most it offers: they fit the picker's rows
    let maxCount = 12

    /// The most one zap pays, in sats: a typo of some zeros does not make a fortune of a zap
    let maxSats = 1_000_000L

    /// Each amount once, from the least, those out of 1 to `maxSats` left out, at most
    /// `maxCount`. None left: the defaults.
    let normalize (amounts: int64 list) =
        match amounts |> List.filter (fun sats -> sats >= 1L && sats <= maxSats) |> List.distinct |> List.sort |> List.truncate maxCount with
        | [] -> defaults
        | amounts -> amounts

    /// An amount typed: a whole number of sats from 1 to `maxSats`, its thousands separated or
    /// not ("2,100", "2 100")
    let parse (text: string) =
        match Int64.TryParse(text.Replace(",", "").Replace(" ", "").Replace("_", "").Trim()) with
        | true, sats when sats >= 1L && sats <= maxSats -> Some sats
        | _ -> None

    /// Why the text typed is no amount (`parse`), or None when it is one or is empty: the zap
    /// picker's box and App settings > Zaps say the same
    let refusal (text: string) =
        if text.Trim() = "" || (parse text).IsSome then None
        else Some $"""An amount is a whole number of sats, from 1 to {maxSats.ToString "N0"}."""

/// What a zap pays for: a note, whose author is paid, or an author, for their profile (see Zaps)
type ZapTarget =
    | ZapNote of FeedEvent
    | ZapProfile of AuthorId

module ZapTarget =
    /// Who is paid
    let payee (target: ZapTarget) =
        match target with
        | ZapNote note -> note.Author
        | ZapProfile author -> author

/// An event of an account's whose proof of work is being computed, to be published after
type Mining = {
    Id: int
    /// What it is, as its delivery is called: "Note", "Reply"...
    What: string
    Bits: int
    /// The account that signs it
    Account: AuthorId
    Cancellation: System.Threading.CancellationTokenSource
}

/// One of the account's lists that are replaceable events on its relays, and that Settings
/// changes: its follow list (kind 3) and its relay list (kind 10002). A change publishes the whole
/// list again, which replaces the previous one.
module AccountList =

    /// Whether the relays answered for the account's list
    type Status =
        /// Looking for it on the relays. The list Ndk stored shows meanwhile, but cannot change: a
        /// newer one, published by another client, may still be on its way, and the list published
        /// would replace it, losing what was changed there.
        | Searching
        /// The relays answered, or took too long
        | Searched

    /// Whether a version of the list replaces the one shown (`Event.replaces`): relays send
    /// outdated ones. The one shown has no id while it is a change made here (`publishedId`):
    /// it is signed as it is published, after the change.
    let isNewer (event: Event) (publishedAt: DateTime option) (publishedId: EventId option) =
        match publishedAt, publishedId with
        | None, _ -> true
        | Some known, Some id -> Event.replacesAt (event.CreatedAt, event.Id) (known, id)
        | Some known, None -> event.CreatedAt > known

/// What the account's mute list (NIP-51, kind 10000) hides, its public and private items alike:
/// notes, comments and reposts in the feed, threads, lists of notes and Search, notifications and
/// requests for private messages. The account's own events are never hidden.
type Mutes = {
    /// Authors, by the bytes of their public key
    Authors: Set<byte[]>
    /// Hashtags, lowercase: a note filed under one ("t") is hidden
    Hashtags: Set<string>
    /// Words, lowercase: a note that writes one, in any case, is hidden
    Words: string list
    /// Threads, by the hex of the id of the note that starts them, lowercase
    Threads: Set<string>
}

module Mutes =

    let none = { Authors = Set.empty; Hashtags = Set.empty; Words = []; Threads = Set.empty }

    let ofItems (items: Nostra.MuteList.Item list) =
        items
        |> List.fold (fun mutes item ->
            match item with
            | Nostra.MuteList.Author key -> { mutes with Authors = mutes.Authors.Add (Convert.FromHexString key) }
            | Nostra.MuteList.Hashtag hashtag -> { mutes with Hashtags = mutes.Hashtags.Add hashtag }
            | Nostra.MuteList.Word word -> { mutes with Words = mutes.Words @ [ word ] }
            | Nostra.MuteList.Thread id -> { mutes with Threads = mutes.Threads.Add id }) none

    /// What a mute list's tags hide
    let ofTags (tags: Tag list) = ofItems (Nostra.MuteList.itemsOf tags)

    let hidesAuthor (author: AuthorId) (mutes: Mutes) =
        not mutes.Authors.IsEmpty && mutes.Authors.Contains (AuthorId.toBytes author)

    /// What an author's own page shows: their notes, though they are muted, with the rest hidden
    let except (author: AuthorId) (mutes: Mutes) =
        if mutes.Authors.IsEmpty then mutes
        else { mutes with Authors = mutes.Authors.Remove (AuthorId.toBytes author) }

    /// Whether a text writes a muted word
    let hidesText (text: string) (mutes: Mutes) =
        mutes.Words |> List.exists (fun word -> text.Contains(word, StringComparison.OrdinalIgnoreCase))

    let hidesThread (root: EventId) (mutes: Mutes) =
        not mutes.Threads.IsEmpty && mutes.Threads.Contains (EventId.toHex root)

    /// Whether the mute list hides an event: its author, a hashtag it is filed under, a word it
    /// writes or its thread (a note starts its own) is muted
    let hides (mutes: Mutes) (event: FeedEvent) =
        hidesAuthor event.Author mutes
        || (not mutes.Hashtags.IsEmpty && event.Hashtags |> List.exists mutes.Hashtags.Contains)
        || hidesText event.Content mutes
        || hidesThread (event.Root |> Option.defaultValue event.Id) mutes

    /// Whether the mute list hides a notification: who did it is muted, or the note it is
    let hidesNotification (mutes: Mutes) (notification: Notification) =
        notification.From |> Option.exists (fun author -> hidesAuthor author mutes)
        || Notification.note notification |> Option.exists (hides mutes)
