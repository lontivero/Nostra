namespace Nostra

open System
open System.Security.Cryptography
open System.Text
open System.Threading
open Microsoft.FSharp.Core
open NBitcoin.Secp256k1
open Thoth.Json.Net

type Kind =
    | Metadata = 0
    | Text = 1
    | Recommend = 2
    | Contacts = 3
    | Encrypted = 4
    | Delete = 5
    | Repost = 6
    | Reaction = 7
    /// A seal (NIP-59): an event encrypted for someone, signed by its real author, with no tags.
    /// A gift wrap holds it.
    | Seal = 13
    /// A chat message (NIP-17), never signed nor published: sealed and gift wrapped for each of
    /// the room's members. Its "p" tags name the receivers.
    | ChatMessage = 14
    /// A file sent in a chat (NIP-17): its content is the address of the file, encrypted
    | FileMessage = 15
    /// A repost (NIP-18) of an event other than a text note, such as an article: its "k" tag
    /// names the event's kind, its "e" tag the event, and an "a" tag its address when it has one
    | GenericRepost = 16
    | ChannelCreate = 40
    | ChannelMetadata = 41
    | ChannelMessage = 42
    | HideMessage = 43
    | MuteUser = 44
    /// A gift wrap (NIP-59): an event sealed for the one its "p" tag names, such as a private
    /// message (NIP-17). Signed by a key made for it, and dated up to 2 days back.
    | GiftWrap = 1_059
    /// A comment (NIP-22): "E" names the root of its thread, "e" the event it answers
    | Comment = 1_111
    | GitPatch = 1_617
    | GitPullRequest = 1_618
    | GitPullRequestUpdate = 1_619
    | GitIssue = 1_621
    | GitIssueReply = 1_622
    | GitStatusOpen = 1_630
    | GitStatusApplied = 1_631
    | GitStatusClosed = 1_632
    | GitStatusDraft = 1_633
    | PrivateZapRequest = 9_733
    | ZapRequest = 9_734
    | ZapReceipt = 9_735
    | Highlight = 9_802
    | ReplaceableStart = 10_000
    /// What a user does not want to see (NIP-51): authors ("p"), hashtags ("t"), words ("word")
    /// and threads ("e"), public in its tags or private in its content (`PrivateItems`)
    | MuteList = 10_000
    | RelayList = 10_002
    /// The notes ("e") and articles ("a") a user saved (NIP-51), public in its tags or private
    /// in its content (`PrivateItems`)
    | Bookmarks = 10_003
    /// The relays a user searches on (NIP-51, with NIP-50 search): "relay" tags
    | SearchRelays = 10_007
    /// The relays a user receives private messages on (NIP-17): "relay" tags. Gift wraps for
    /// them go to those relays only.
    | DirectMessageRelays = 10_050
    /// The Blossom servers a user keeps their files on, the one they trust most first (BUD-03)
    | BlossomServerList = 10_063
    | UserGraspList = 10_317
    | ReplaceableEnd = 20_000
    | EphemeralStart = 20_000
    /// A client's login on a relay (NIP-42): it answers the relay's challenge, and goes in an
    /// AUTH message, never published
    | ClientAuthentication = 22_242
    /// What a user allows a Blossom server to do for them (BUD-11), sent to it in a header
    | BlossomAuthorization = 24_242
    | EphemeralEnd = 30_000
    | ParameterizableReplaceableStart = 30_000
    | ParameterizableReplaceableEnd = 40_000
    /// Hashtags ("t") under a title (NIP-51 interest set): what a feed of the notes tagged with
    /// them shows (`InterestSet`). Addressable by its "d" tag.
    | InterestSet = 30_015
    /// Long-form content (NIP-23): an article written in Markdown, whose tags give its title,
    /// summary and picture (`Article`). Addressable by its "d" tag.
    | Article = 30_023
    | GitRepositoryAnnouncement = 30_617
    | GitRepositoryState = 30_618

/// What NIP-01 says of a kind by its number
[<RequireQualifiedAccess>]
module Kind =

    /// Whether events of a kind are replaceable: of each author, the newest of the kind replaces
    /// the others (kinds 0, 3 and 10000 to 19999: profiles, follow lists, relay lists...)
    let isReplaceable (kind: Kind) =
        kind = Kind.Metadata || kind = Kind.Contacts || (kind >= Kind.ReplaceableStart && kind < Kind.ReplaceableEnd)

    /// Whether events of a kind are addressable: of each author, the newest of the kind with the
    /// same "d" tag replaces the others (kinds 30000 to 39999: articles...)
    let isAddressable (kind: Kind) =
        kind >= Kind.ParameterizableReplaceableStart && kind < Kind.ParameterizableReplaceableEnd

    /// Whether events of a kind are ephemeral: relays pass them on and do not keep them (kinds
    /// 20000 to 29999)
    let isEphemeral (kind: Kind) =
        kind >= Kind.EphemeralStart && kind < Kind.EphemeralEnd

[<CompiledName("EventT")>]
type Event =
    { Id: EventId
      PubKey: AuthorId
      CreatedAt: DateTime
      Kind: Kind
      Tags: Tag list
      Content: string
      Signature: SchnorrSignature }

[<RequireQualifiedAccess>]
module Event =
    open Utils

    type UnsignedEvent =
        { CreatedAt: DateTime
          Kind: Kind
          Tags: Tag list
          Content: string }

    module Decode =

        let event: Decoder<Event> =
            Decode.object (fun get ->
                { Id = get.Required.Field "id" Decode.eventId
                  PubKey = get.Required.Field "pubkey" Decode.authorId
                  CreatedAt = get.Required.Field "created_at" Decode.unixDateTime
                  Kind = get.Required.Field "kind" Decode.Enum.int
                  Tags = get.Required.Field "tags" Tag.Decode.tagList
                  Content = get.Required.Field "content" Decode.string
                  Signature = get.Required.Field "sig" Decode.schnorrSignature })

    module Encode =
        let event (event: Event) =
            Encode.object
                [ "id", Encode.eventId event.Id
                  "pubkey", Encode.authorId event.PubKey
                  "created_at", Encode.unixDateTime event.CreatedAt
                  "kind", Encode.Enum.int event.Kind
                  "tags", Tag.Encode.tagList event.Tags
                  "content", Encode.string event.Content
                  "sig", Encode.schnorrSignature event.Signature ]

    let serializeForEventId (author: AuthorId) (event: UnsignedEvent) =
        Encode.toCanonicalForm (
            Encode.list
                [ Encode.int 0
                  Encode.authorId author
                  Encode.unixDateTime event.CreatedAt
                  Encode.Enum.int event.Kind
                  Tag.Encode.tagList event.Tags
                  Encode.string event.Content ]
        )

    [<CompiledName("Serialize")>]
    let serialize event =
        event |> Encode.event |> Encode.toCanonicalForm

    [<CompiledName("Create")>]
    let create kind tags content =
        { CreatedAt = DateTime.UtcNow
          Kind = kind
          Tags = tags |> Seq.toList
          Content = content }

    [<CompiledName("CreateNote")>]
    let createNote content = create Kind.Text [] content

    let createContactsEvent contacts =
        create Kind.Contacts (contacts |> List.map Tag.authorTag) ""

    /// The address that names a replaceable or addressable event in all its versions (NIP-01):
    /// "kind:pubkey:d"
    let address (kind: Kind) (author: AuthorId) (identifier: string) =
        $"{int kind}:{AuthorId.toHex author}:{identifier}"

    /// The kind, author and "d" tag an address names (`address`), if it is one
    let parseAddress (text: string) : (Kind * AuthorId * string) option =
        match text.Split(':', 3) with
        | [| kind; key; identifier |] ->
            match Int32.TryParse kind, AuthorId.parse key with
            | (true, kind), Ok author -> Some (enum<Kind> kind, author, identifier)
            | _ -> None
        | _ -> None

    /// The address of an event (`address`): an addressable one's (kinds 30000 to 39999) with its
    /// "d" tag, a replaceable one's (kinds 0, 3, 10000 to 19999) with an empty "d". None for the
    /// other kinds, which only their id names.
    let addressOf (event: Event) : string option =
        if Kind.isReplaceable event.Kind then Some (address event.Kind event.PubKey "")
        elif Kind.isAddressable event.Kind then
            let identifier = event.Tags |> List.tryPick (function Tag ("d", d :: _) -> Some d | _ -> None)
            Some (address event.Kind event.PubKey (Option.defaultValue "" identifier))
        else None

    /// Whether an event is a version of what an address (`address`, an naddr) names: of its kind
    /// and author, and for an addressable kind, with its "d" tag (none counts as empty)
    let hasAddress (kind: Kind) (author: AuthorId) (identifier: string) (event: Event) =
        event.Kind = kind
        && AuthorId.equals event.PubKey author
        && (not (Kind.isAddressable kind)
            || (event.Tags |> List.tryPick (function Tag ("d", value :: _) -> Some value | _ -> None) |> Option.defaultValue "") = identifier)

    /// `replaces`, for events known by their date and id
    let replacesAt (newerAt: DateTime, newerId: EventId) (olderAt: DateTime, olderId: EventId) =
        newerAt > olderAt || (newerAt = olderAt && EventId.toHex newerId < EventId.toHex olderId)

    /// Whether `newer` replaces `older`, two versions of a replaceable or addressable event
    /// (NIP-01): the later one does, and of two made in the same second, the one with the lower
    /// id, as relays keep it
    let replaces (newer: Event) (older: Event) =
        replacesAt (newer.CreatedAt, newer.Id) (older.CreatedAt, older.Id)

    /// The newest of versions of one replaceable or addressable event (`replaces`)
    let newestVersion (versions: Event list) =
        match versions with
        | [] -> None
        | versions -> Some (versions |> List.reduce (fun newest version -> if replaces version newest then version else newest))

    /// When to date a new version of a replaceable or addressable event made at `now`, whose
    /// latest version is dated `replacedAt`: in whole seconds, as events are, and after the
    /// version it replaces. Dated the same second, relays would keep the one with the lower id,
    /// which may be the older one.
    let replacementTime (now: DateTime) (replacedAt: DateTime option) =
        let now = DateTime(now.Ticks - now.Ticks % TimeSpan.TicksPerSecond, DateTimeKind.Utc)
        match replacedAt with
        | Some known when now <= known -> known.AddSeconds 1.0
        | _ -> now

    /// A reply to a note (NIP-10). `relayHint` is a relay where the parent can be found, or "".
    /// Marked "e" tags name the thread's root and the parent; "p" tags name the parent's author
    /// and every author the parent tags.
    [<CompiledName("CreateReply")>]
    let createReplyEvent (parent: Event) (relayHint: string) content =
        let parentAuthor = AuthorId.toHex parent.PubKey
        // The parent's root, as its tags name it. A parent without one is the root itself.
        let root = ThreadTags.rootTag parent.Tags
        let parentRef marker = Tag ("e", [ EventId.toHex parent.Id; relayHint; marker; parentAuthor ])
        let eventTags =
            match root with
            | Some rootTag -> [ rootTag; parentRef "reply" ]
            | None -> [ parentRef "root" ]
        let authorTags =
            parent.PubKey :: Tag.findAuthors parent.Tags
            |> List.distinctBy AuthorId.toBytes
            |> List.map Tag.authorTag
        create Kind.Text (eventTags @ authorTags) content

    /// A comment (NIP-22, kind 1111) on an event other than a text note, which a reply answers
    /// (NIP-10): an article, another comment... Uppercase tags name the root of the thread and
    /// lowercase ones the parent, each with its kind ("K", "k") and its author ("P", "p"). An event
    /// with an address (`addressOf`) is named by it ("A", "a"), and the parent by its id too ("e"):
    /// the version commented on. A comment on a comment keeps that comment's root. `relayHint` is
    /// a relay where the parent can be found, or "".
    [<CompiledName("CreateComment")>]
    let createComment (parent: Event) (relayHint: string) content =
        let author = AuthorId.toHex parent.PubKey
        let parentAddress = addressOf parent
        let parentTags = [
            match parentAddress with
            | Some address -> Tag ("a", [ address; relayHint ])
            | None -> ()
            Tag ("e", [ EventId.toHex parent.Id; relayHint; author ])
            Tag ("k", [ string (int parent.Kind) ])
            Tag ("p", [ author ]) ]
        let rootTags =
            if parent.Kind = Kind.Comment then
                parent.Tags |> List.filter (function Tag (("A" | "E" | "I" | "K" | "P"), _) -> true | _ -> false)
            else
                // The parent is the root. One with an address is named by it alone.
                parentTags
                |> List.filter (function Tag ("e", _) -> parentAddress.IsNone | _ -> true)
                |> List.map (fun (Tag (key, values)) -> Tag (key.ToUpperInvariant(), values))
        create Kind.Comment (rootTags @ parentTags) content

    /// A repost of a text note (NIP-18). `relayHint` is a relay where the note can be found.
    [<CompiledName("CreateRepost")>]
    let createRepost (note: Event) (relayHint: string) =
        create
            Kind.Repost
            [ Tag ("e", [ EventId.toHex note.Id; relayHint ]); Tag.authorTag note.PubKey ]
            (serialize note)

    /// A generic repost (NIP-18, kind 16) of an event other than a text note, such as an article.
    /// `relayHint` is a relay where the event can be found, or "". An "e" tag names the event, a
    /// "p" tag its author, "k" its kind, and an "a" tag its address when it has one (`addressOf`),
    /// so that the repost counts for all its versions. Its content holds the event, as a repost
    /// of a note does.
    [<CompiledName("CreateGenericRepost")>]
    let createGenericRepost (event: Event) (relayHint: string) =
        create
            Kind.GenericRepost
            [ Tag ("e", [ EventId.toHex event.Id; relayHint ])
              match addressOf event with
              | Some address -> Tag ("a", [ address; relayHint ])
              | None -> ()
              Tag.authorTag event.PubKey
              Tag ("k", [ string (int event.Kind) ]) ]
            (serialize event)

    [<CompiledName("CreateChannel")>]
    let createChannelMessage (replyTo: EventId) content =
        create Kind.ChannelMessage [ Tag.rootEventRefTag replyTo ] content

    [<CompiledName("CreateDelete")>]
    let createDeleteEvent (ids: EventId list) content =
        create Kind.Delete (ids |> List.map  Tag.eventRefTag) content

    /// A reaction to an event (NIP-25): "+" likes it, "-" dislikes it, an emoji reacts with it.
    /// `relayHint` is a relay where the event can be found, or "". The last "e" tag names the
    /// event (with its author), the last "p" tag its author, and "k" its kind. An event with an
    /// address (`addressOf`: an article...) is also named by it, in an "a" tag, so the reaction
    /// counts for all its versions.
    [<CompiledName("CreateReaction")>]
    let createReaction (event: Event) (relayHint: string) (content: string) =
        create
            Kind.Reaction
            [ Tag ("e", [ EventId.toHex event.Id; relayHint; AuthorId.toHex event.PubKey ])
              match addressOf event with
              | Some address -> Tag ("a", [ address; relayHint; AuthorId.toHex event.PubKey ])
              | None -> ()
              Tag.authorTag event.PubKey
              Tag ("k", [ string (int event.Kind) ]) ]
            content

    /// A deletion request (NIP-09) for events of the author's, each with its kind: an "e" tag for
    /// each, then a "k" tag for each of their kinds. `reason` may be "".
    [<CompiledName("CreateDeletionRequest")>]
    let createDeletionRequest (events: (EventId * Kind) list) (reason: string) =
        let ids = events |> List.map (fst >> Tag.eventRefTag)
        let kinds = events |> List.map (fun (_, kind) -> string (int kind)) |> List.distinct |> List.map (fun kind -> Tag ("k", [ kind ]))
        create Kind.Delete (ids @ kinds) reason

    /// A deletion request (NIP-09) for every version of replaceable or addressable events of the
    /// author's, by their addresses (`address`), up to the request's date: "a" tags, the ids of
    /// the versions known ("e"), for the relays that delete by id alone, and a "k" tag of each kind
    let createAddressDeletionRequest (addresses: string list) (versions: EventId list) (reason: string) =
        let kinds =
            addresses
            |> List.choose parseAddress
            |> List.map (fun (kind, _, _) -> Tag ("k", [ string (int kind) ]))
            |> List.distinct
        let named = addresses |> List.map (fun address -> Tag ("a", [ address ]))
        create Kind.Delete (named @ (versions |> List.map Tag.eventRefTag) @ kinds) reason

    /// A login on a relay (NIP-42), to sign and send in an AUTH message: it names the relay and
    /// answers the challenge the relay sent on this connection. It is dated now: relays take one
    /// made at most about 10 minutes before.
    [<CompiledName("CreateAuthentication")>]
    let createAuthentication (relay: Uri) (challenge: string) =
        create Kind.ClientAuthentication [ Tag ("relay", [ relay.AbsoluteUri ]); Tag ("challenge", [ challenge ]) ] ""

    [<CompiledName("CreateProfile")>]
    let createProfileEvent (profile : Profile) =
        create Kind.Metadata [] (profile |> Profile.Encode.profile |> Encode.toCanonicalForm)

    let createRelayListEvent relays =
        create Kind.RelayList (relays |> List.map Tag.relayTag)

    let sharedKey (AuthorId he) (SecretKey mySecret) =
        let ecPubKey = ReadOnlySpan(Array.insertAt 0 2uy (he.ToBytes()))
        let hisPubKey = ECPubKey.Create ecPubKey
        let sharedPubKey = hisPubKey.GetSharedPubkey(mySecret).ToBytes()
        sharedPubKey[1..]

    let createEncryptedDirectMessage (recipient: AuthorId) (secret: SecretKey) content =
        let sharedPubKey = sharedKey recipient secret
        let iv, encryptedContent = Encryption.encrypt sharedPubKey content

        create
            Kind.Encrypted
            [ Tag.encryptedTo recipient ]
            $"{Convert.ToBase64String(encryptedContent)}?iv={Convert.ToBase64String(iv)}"

    let decryptDirectMessage (secret: SecretKey) (event: Event) =
        let message = event.Content
        let parts = message.Split "?iv=" |> Array.map Convert.FromBase64String
        let sharedPubKey = sharedKey event.PubKey secret
        Encryption.decrypt sharedPubKey parts[1] parts[0]

    let toUnsignedEvent (event: Event) =
        { CreatedAt = event.CreatedAt
          Kind = event.Kind
          Tags = event.Tags
          Content = event.Content }

    let getEventId (author: AuthorId) (event: UnsignedEvent) =
        event |> serializeForEventId author |> Encoding.UTF8.GetBytes |> SHA256.HashData

    [<CompiledName("Sign")>]
    let sign (secret: SecretKey) (event: UnsignedEvent) : Event =
        let author = secret |> SecretKey.getPubKey
        let eventId = event |> getEventId author
        { Id = EventId eventId
          PubKey = author
          CreatedAt = event.CreatedAt
          Kind = event.Kind
          Tags = event.Tags
          Content = event.Content
          Signature = SecretKey.sign (ReadOnlySpan eventId) secret |> SchnorrSignature }

    [<CompiledName("Verify")>]
    let verify (event: Event) =
        let EventId id, AuthorId author, SchnorrSignature signature =
            event.Id, event.PubKey, event.Signature

        let computedId = event |> toUnsignedEvent |> getEventId event.PubKey
        computedId = id && author.SigVerifyBIP340(signature, id)

    let isEphemeral (event: Event) = Kind.isEphemeral event.Kind

    let isReplaceable (event: Event) = Kind.isReplaceable event.Kind

    /// Whether an event is addressable (`Kind.isAddressable`)
    let isParameterizableReplaceable (event: Event) = Kind.isAddressable event.Kind

    let expirationUnixDateTime (event: Event) =
        event.Tags
        |> Tag.findByKey "expiration"
        |> List.tryHead
        |> Option.bind (Int64.TryParse >> Option.ofTuple)

    let isExpired (event: Event) (datetime: DateTime) =
        event
        |> expirationUnixDateTime
        |> Option.map (fun expirationDate ->
            let unixDateTime = toUnixTime datetime
            expirationDate <= int unixDateTime)
        |> Option.defaultValue false

    /// The difficulty of an event id (NIP-13): the number of zero bits it starts with
    let difficulty (EventId id) =
        let zeroBytes = id |> Array.takeWhile ((=) 0uy) |> Array.length
        if zeroBytes = id.Length then zeroBytes * 8
        else zeroBytes * 8 + System.Numerics.BitOperations.LeadingZeroCount(uint32 id[zeroBytes]) - 24

    /// The proof of work of an event (NIP-13): the difficulty of its id, when the event has a
    /// "nonce" tag. Without one it claims no work: one id in 256 starts with 8 zero bits by chance.
    let proofOfWork (event: Event) =
        if event.Tags |> List.exists (fun (Tag (key, _)) -> key = "nonce") then
            match difficulty event.Id with
            | 0 -> None
            | bits -> Some bits
        else None
    // Whether a hash starts with at least `target` zero bits
    let private startsWithZeroBits (target: int) (hash: byte[]) =
        let whole = target / 8
        let mutable zero = true
        let mutable index = 0
        while zero && index < whole do
            zero <- hash[index] = 0uy
            index <- index + 1
        let rest = target % 8
        zero && (rest = 0 || hash[whole] >>> (8 - rest) = 0uy)

    // Tries the nonces start, start + step, start + 2 step... between `prefix` and `suffix` until
    // one makes the hash start with `target` zero bits, which goes in `found`, another worker found
    // one, or the work is canceled
    let private mineFrom (prefix: byte[]) (suffix: byte[]) (target: int) (start: int64) (step: int64) (found: int64 ref) (cancellation: CancellationToken) =
        // An int64 has at most 19 digits
        let buffer = Array.zeroCreate<byte> (prefix.Length + 19 + suffix.Length)
        Buffer.BlockCopy(prefix, 0, buffer, 0, prefix.Length)
        let hash = Array.zeroCreate<byte> 32
        let mutable nonce = start
        let mutable digits = 0
        let mutable tries = 0
        while Volatile.Read &found.contents = -1L && not (tries % 1024 = 0 && cancellation.IsCancellationRequested) do
            let mutable length = 1
            let mutable rest = nonce / 10L
            while rest > 0L do
                length <- length + 1
                rest <- rest / 10L
            // The suffix moves only when the nonce gets a digit more
            if length <> digits then
                Buffer.BlockCopy(suffix, 0, buffer, prefix.Length + length, suffix.Length)
                digits <- length
            let mutable value = nonce
            for position in prefix.Length + length - 1 .. -1 .. prefix.Length do
                buffer[position] <- byte (48L + value % 10L)
                value <- value / 10L
            SHA256.HashData(ReadOnlySpan<byte>(buffer, 0, prefix.Length + length + suffix.Length), Span<byte>(hash)) |> ignore
            if startsWithZeroBits target hash then
                Interlocked.CompareExchange(&found.contents, nonce, -1L) |> ignore
            nonce <- nonce + step
            tries <- tries + 1

    /// The event with a "nonce" tag that makes its id start with at least `target` zero bits, and
    /// that says it aimed at that many (NIP-13). A nonce tag it had is replaced. Nonces are tried on
    /// every core but one, at a low priority: each bit doubles the work. The calling thread waits
    /// for them. Throws OperationCanceledException when canceled.
    let withProofOfWork (author: AuthorId) (target: int) (cancellation: CancellationToken) (event: UnsignedEvent) : UnsignedEvent =
        let withNonce (nonce: string) =
            let others = event.Tags |> List.filter (fun (Tag (key, _)) -> key <> "nonce")
            { event with Tags = others @ [ Tag ("nonce", [ nonce; string target ]) ] }
        // Only the nonce changes from one try to the next: what is hashed before and after it
        // stays the same. `["nonce","` is found once: in the other tags and the content, quotes
        // are escaped.
        let serialized = serializeForEventId author (withNonce "0")
        let marker = "[\"nonce\",\""
        let at = serialized.IndexOf(marker, StringComparison.Ordinal) + marker.Length
        let prefix = Encoding.UTF8.GetBytes(serialized.Substring(0, at))
        // After the "0"
        let suffix = Encoding.UTF8.GetBytes(serialized.Substring(at + 1))
        let workers = max 1 (Environment.ProcessorCount - 1)
        let found = ref -1L
        let threads =
            [ for index in 0 .. workers - 1 ->
                Thread(
                    ThreadStart(fun () -> mineFrom prefix suffix target (int64 index) (int64 workers) found cancellation),
                    IsBackground = true,
                    Priority = ThreadPriority.BelowNormal) ]
        for thread in threads do thread.Start()
        for thread in threads do thread.Join()
        cancellation.ThrowIfCancellationRequested()
        withNonce (string found.Value)
