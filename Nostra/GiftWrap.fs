namespace Nostra

open System
open System.Security.Cryptography
open Thoth.Json.Net

/// A rumor (NIP-59): an event that is not signed, so that it proves nothing if it leaks. It has
/// the id an event of it would have.
type Rumor = {
    Id: EventId
    PubKey: AuthorId
    CreatedAt: DateTime
    Kind: Kind
    Tags: Tag list
    Content: string
}

[<RequireQualifiedAccess>]
module Rumor =

    /// The rumor of an event of `author`'s, with the id the event would have. It is dated in
    /// whole seconds, as its JSON is.
    let create (author: AuthorId) (event: Event.UnsignedEvent) =
        let event = { event with CreatedAt = DateTime(event.CreatedAt.Ticks - event.CreatedAt.Ticks % TimeSpan.TicksPerSecond, DateTimeKind.Utc) }
        { Id = EventId (Event.getEventId author event)
          PubKey = author
          CreatedAt = event.CreatedAt
          Kind = event.Kind
          Tags = event.Tags
          Content = event.Content }

    let encode (rumor: Rumor) =
        Encode.object [
            "id", Encode.eventId rumor.Id
            "pubkey", Encode.authorId rumor.PubKey
            "created_at", Encode.unixDateTime rumor.CreatedAt
            "kind", Encode.Enum.int rumor.Kind
            "tags", Tag.Encode.tagList rumor.Tags
            "content", Encode.string rumor.Content
        ]

    /// A rumor's JSON. Its id is computed again from what it says: the one it gives, if any, is
    /// not taken on trust. A signature, which a rumor must not have, is ignored.
    let decoder : Decoder<Rumor> =
        Decode.object (fun get ->
            let event : Event.UnsignedEvent =
                { CreatedAt = get.Required.Field "created_at" Decode.unixDateTime
                  Kind = get.Required.Field "kind" Decode.Enum.int
                  Tags = get.Required.Field "tags" Tag.Decode.tagList
                  Content = get.Required.Field "content" Decode.string }
            create (get.Required.Field "pubkey" Decode.authorId) event)

/// Gift wraps (NIP-59): an event for one person that no one else can read, nor tell who sent it
/// or when. The rumor is sealed (kind 13: encrypted for the recipient and signed by its author,
/// with no tags), and the seal gift wrapped (kind 1059: encrypted for the recipient again and
/// signed by a key made for it, with a "p" tag that names them). Both are dated up to 2 days back
/// at random: the rumor has the real date.
[<RequireQualifiedAccess>]
module GiftWrap =

    /// How far back seals and gift wraps are dated, at most
    let maxDateShift = TimeSpan.FromDays 2.0

    /// A time up to 2 days before `now`, at random, in whole seconds
    let randomTimeBefore (now: DateTime) =
        let now = DateTime(now.Ticks - now.Ticks % TimeSpan.TicksPerSecond, DateTimeKind.Utc)
        now.AddSeconds(-(float (RandomNumberGenerator.GetInt32(0, int maxDateShift.TotalSeconds))))

    /// The seal of a rumor of `secret`'s owner for `recipient`
    let seal (secret: SecretKey) (recipient: AuthorId) (createdAt: DateTime) (rumor: Rumor) : Event =
        let content = EncryptedPayload.encryptFor secret recipient (Rumor.encode rumor |> Encode.toCanonicalForm)
        Event.sign secret { CreatedAt = createdAt; Kind = Kind.Seal; Tags = []; Content = content }

    /// The gift wrap of a seal for `recipient`, signed by `wrapper`, a key made for it alone
    let wrapWith (wrapper: SecretKey) (recipient: AuthorId) (createdAt: DateTime) (seal: Event) : Event =
        let content = EncryptedPayload.encryptFor wrapper recipient (Event.serialize seal)
        Event.sign wrapper { CreatedAt = createdAt; Kind = Kind.GiftWrap; Tags = [ Tag.authorTag recipient ]; Content = content }

    /// A rumor of `secret`'s owner, sealed and gift wrapped for `recipient`: each dated up to 2
    /// days before `now`, at random, and the gift wrap signed by a new key
    let create (secret: SecretKey) (recipient: AuthorId) (now: DateTime) (rumor: Rumor) : Event =
        rumor
        |> seal secret recipient (randomTimeBefore now)
        |> wrapWith (SecretKey.createNewRandom ()) recipient (randomTimeBefore now)

    /// The rumor a gift wrap holds for `secret`'s owner. An error when it is not one for them,
    /// when its seal is not signed, or when the rumor says it is of another author than the seal:
    /// anyone could seal a rumor that claims to be someone else's.
    let unwrap (secret: SecretKey) (giftWrap: Event) : Result<Rumor, string> =
        // Thoth explains on several lines
        let decode decoder json = Decode.fromString decoder json |> Result.mapError _.ReplaceLineEndings(" ")
        if giftWrap.Kind <> Kind.GiftWrap then Error "it is not a gift wrap"
        else
            try
                match decode Event.Decode.event (EncryptedPayload.decryptFrom secret giftWrap.PubKey giftWrap.Content) with
                | Error error -> Error $"its seal cannot be read: {error}"
                | Ok seal when seal.Kind <> Kind.Seal -> Error $"it holds a kind {int seal.Kind} event, not a seal"
                | Ok seal when not (Event.verify seal) -> Error "its seal's signature is not valid"
                | Ok seal ->
                    match decode Rumor.decoder (EncryptedPayload.decryptFrom secret seal.PubKey seal.Content) with
                    | Error error -> Error $"its message cannot be read: {error}"
                    | Ok rumor when not (AuthorId.equals rumor.PubKey seal.PubKey) ->
                        Error "its message says it is of another author than its seal"
                    | Ok rumor -> Ok rumor
            with error ->
                Error $"it cannot be decrypted: {error.Message}"
