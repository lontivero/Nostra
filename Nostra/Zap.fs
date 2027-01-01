namespace Nostra

open System
open System.Security.Cryptography
open System.Text
open Thoth.Json.Net

/// Zaps (NIP-57): Lightning payments to an author, for one of their events or for their profile.
/// The payer's wallet signs a zap request (kind 9734), the payee's Lightning server is paid the
/// invoice it made for it, and that server publishes a zap receipt (kind 9735) signed with its
/// own key: who paid is the request's author, not the receipt's.
[<RequireQualifiedAccess>]
module Zap =

    /// What a zap receipt says. It is not checked against the payee's Lightning server.
    type Receipt = {
        /// Who paid: the zap request's author. None when the receipt holds no request that reads,
        /// or when the zap is anonymous or private (an "anon" tag): a key made for it signed the
        /// request. Who paid a private one, its payee and its payer read (`openPrivate`).
        Sender: AuthorId option
        /// What was paid, in millisats: the amount of the invoice paid ("bolt11"), or else the
        /// "amount" the request asked for. None when neither says.
        AmountMillisats: int64 option
        /// What the payer wrote: the request's content
        Comment: string
        /// The event zapped, its last "e" tag. None for a zap of a profile.
        Event: EventId option
        /// The address of the event zapped, when it has one (an article's): the receipt's "a" tag,
        /// else its request's, written as `Event.address` writes it. Some name the event by it alone.
        Address: string option
        /// The invoice paid ("bolt11"), in lowercase: the payer's app knows by it that the invoice
        /// it showed was paid
        Invoice: string option
    }

    // The first value of a receipt's first tag with this name
    let private tagValue (name: string) (event: Event) =
        event.Tags |> List.tryPick (function Tag (key, value :: _) when key = name -> Some value | _ -> None)

    // An event's "a" tag, written as `Event.address` writes it
    let private addressOf (event: Event) =
        event.Tags
        |> List.tryPick (function Tag ("a", address :: _) -> Event.parseAddress address | _ -> None)
        |> Option.map (fun (kind, author, identifier) -> Event.address kind author identifier)

    /// What a zap receipt says: the zap request it carries in its "description" tag, the invoice
    /// paid in its "bolt11" tag, and the event it names
    let ofReceipt (receipt: Event) : Receipt =
        let request =
            tagValue "description" receipt
            |> Option.bind (fun description -> Decode.fromString Event.Decode.event description |> Result.toOption)
        let asked =
            request
            |> Option.bind (tagValue "amount")
            |> Option.bind (fun millisats ->
                match Int64.TryParse millisats with
                | true, millisats when millisats > 0L -> Some millisats
                | _ -> None)
        let invoice = tagValue "bolt11" receipt
        let anonymous = request |> Option.exists (fun request -> request.Tags |> List.exists (function Tag ("anon", _) -> true | _ -> false))
        { Sender = if anonymous then None else request |> Option.map _.PubKey
          AmountMillisats = invoice |> Option.bind Bolt11.amountMillisats |> Option.orElse asked
          Comment = request |> Option.map _.Content |> Option.defaultValue ""
          Event = Tag.findEvents receipt.Tags |> List.tryLast
          Address = addressOf receipt |> Option.orElse (request |> Option.bind addressOf)
          Invoice = invoice |> Option.map _.Trim().ToLowerInvariant() }

    /// What a zap pays for: an event, whose author is paid, or an author, for their profile
    type Target =
        | ZappedEvent of Event
        | ZappedProfile of AuthorId

    [<RequireQualifiedAccess>]
    module Target =
        /// Who is paid
        let payee (target: Target) =
            match target with
            | ZappedEvent event -> event.PubKey
            | ZappedProfile author -> author

        /// What a private zap's key is made from (`privateKey`): the event's id, or the profile's
        /// public key, in lowercase hex
        let id (target: Target) =
            match target with
            | ZappedEvent event -> EventId.toHex event.Id
            | ZappedProfile author -> AuthorId.toHex author

    /// Who learns that the payer paid
    type Privacy =
        /// The payer signs the zap request: everyone who reads its receipt
        | Public
        /// A key made for the zap signs it (`privateKey`), and the payer's own request, signed
        /// with their key, goes in it encrypted for the payee (its "anon" tag): the payee reads
        /// who paid and what they wrote; everyone else sees an anonymous zap. As Damus and
        /// Amethyst make them: NIP-57 names anonymous zaps only.
        | Private

    // What names what is zapped: its author ("p"), and for an event the event ("e"), its address
    // when it has one ("a", which counts for every version of an article) and its kind ("k")
    let private targetTags (target: Target) =
        match target with
        | ZappedProfile author -> [ Tag.authorTag author ]
        | ZappedEvent event ->
            [ Tag.authorTag event.PubKey
              Tag ("e", [ EventId.toHex event.Id ])
              match Event.addressOf event with
              | Some address -> Tag ("a", [ address ])
              | None -> ()
              Tag ("k", [ string (int event.Kind) ]) ]

    // The first value of an event's first tag with this name
    let private firstValue (name: string) (event: Event) = tagValue name event

    /// A zap request (kind 9734) of `millisats`: what the payer signs and sends the payee's
    /// Lightning server with the amount (`Lnurl.invoiceUrl`), and not to relays. The server puts
    /// it in the receipt it publishes on `relays` once its invoice is paid. `lnurl` is the
    /// payee's LNURL in bech32 (`Lnurl.encode`); `comment`, what the payer writes, may be "".
    let createRequest (target: Target) (millisats: int64) (lnurl: string) (relays: string list) (comment: string) : Event.UnsignedEvent =
        Event.create
            Kind.ZapRequest
            ([ Tag ("relays", relays); Tag ("amount", [ string millisats ]); Tag ("lnurl", [ lnurl ]) ] @ targetTags target)
            comment

    // Seconds since 1970 of a time in UTC, as events date themselves
    let private unixSeconds (time: DateTime) = int64 (time - DateTime.UnixEpoch).TotalSeconds

    /// The key a private zap's request is signed with: SHA-256 of the payer's secret key in hex,
    /// the target's id (`Target.id`) and the request's time in seconds, one after the other, as
    /// Damus and Amethyst make it. The payer makes it again to read their own private zaps.
    let privateKey (secret: SecretKey) (targetId: string) (createdAt: int64) =
        let hash = SHA256.HashData(Encoding.UTF8.GetBytes(SecretKey.toHex secret + targetId + string createdAt))
        match SecretKey.fromBytes hash with
        | Some key -> key
        | None -> failwith "SHA-256 gave a number that is no secret key"

    // NIP-04's encryption (AES-256-CBC, with the keys' ECDH secret), its ciphertext and IV written
    // in bech32, "pzap1…_iv1…", as Damus and Amethyst write a private zap's
    let private seal (recipient: AuthorId) (key: SecretKey) (text: string) =
        let iv, cipherText = Encryption.encrypt (Event.sharedKey recipient key) text
        Bech32.encode "pzap" (List.ofArray cipherText) + "_" + Bech32.encode "iv" (List.ofArray iv)

    let private unseal (other: AuthorId) (key: SecretKey) (payload: string) =
        let bytesOf (text: string) = try Bech32.decode text |> Option.map snd with _ -> None
        match payload.Split '_' with
        | [| cipherText; iv |] ->
            match bytesOf cipherText, bytesOf iv with
            | Some cipherText, Some iv -> try Some (Encryption.decrypt (Event.sharedKey other key) iv cipherText) with _ -> None
            | _ -> None
        | _ -> None

    /// A private zap's request (see `Privacy.Private`), dated `now`: signed with the key made for
    /// it (`privateKey`), its content empty, and in its "anon" tag the payer's own request (kind
    /// 9733: the same tags, the comment), signed with `secret` and encrypted for the payee, as
    /// Amethyst's `PrivateZapRequestBuilder` makes it
    let createPrivateRequest (secret: SecretKey) (target: Target) (millisats: int64) (lnurl: string) (relays: string list) (comment: string) (now: DateTime) : Event =
        let createdAt = unixSeconds now
        let at = DateTime.UnixEpoch.AddSeconds(float createdAt)
        let key = privateKey secret (Target.id target) createdAt
        let request = createRequest target millisats lnurl relays ""
        let payers = { Event.create Kind.PrivateZapRequest request.Tags comment with CreatedAt = at } |> Event.sign secret
        { request with CreatedAt = at; Tags = request.Tags @ [ Tag ("anon", [ seal (Target.payee target) key (Event.serialize payers) ]) ] }
        |> Event.sign key

    /// The zap request the payer sends: signed with their key, or private (`Privacy`)
    let signedRequest (secret: SecretKey) (privacy: Privacy) (target: Target) (millisats: int64) (lnurl: string) (relays: string list) (comment: string) : Event =
        match privacy with
        | Public -> createRequest target millisats lnurl relays comment |> Event.sign secret
        | Private -> createPrivateRequest secret target millisats lnurl relays comment DateTime.UtcNow

    /// The payer's own request that a private zap's request carries (kind 9733: its author paid,
    /// its content is what they wrote), read with the payee's secret key or with the payer's,
    /// from which its key was made. None when the zap is not private, when `secret` is neither's,
    /// or when what it holds is not the payer's request for the same zap: its signature is checked,
    /// and that it names the same people ("p"), events ("e") and addresses ("a"), as Amethyst
    /// checks it: a private zap of a profile cannot be wrapped again onto a note.
    let openPrivate (secret: SecretKey) (request: Event) : Event option =
        let named (name: string) (event: Event) =
            event.Tags |> List.choose (function Tag (key, value :: _) when key = name -> Some value | _ -> None) |> Set.ofList
        let holds (payers: Event) =
            payers.Kind = Kind.PrivateZapRequest && Event.verify payers
            && [ "p"; "e"; "a" ] |> List.forall (fun name -> named name payers = named name request)
        let read (json: string option) =
            json
            |> Option.bind (fun json -> Decode.fromString Event.Decode.event json |> Result.toOption)
            |> Option.filter holds
        match request.Tags |> List.tryPick (function Tag ("anon", payload :: _) when payload <> "" -> Some payload | _ -> None) with
        | None -> None
        | Some payload ->
            // The payee, with the key that signed the request
            read (unseal request.PubKey secret payload)
            |> Option.orElseWith (fun () ->
                // The payer, with the key made for it, which signed it
                let payee = firstValue "p" request |> Option.bind (AuthorId.parse >> Result.toOption)
                let targetId = firstValue "e" request |> Option.orElse (firstValue "p" request)
                match payee, targetId with
                | Some payee, Some targetId ->
                    let key = privateKey secret targetId (unixSeconds request.CreatedAt)
                    if AuthorId.equals (SecretKey.getPubKey key) request.PubKey then read (unseal payee key payload) else None
                | _ -> None)
