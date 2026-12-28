namespace Nostra

open System
open Thoth.Json.Net

/// The items a list (NIP-51) holds privately. Its public items are its tags; the private ones are
/// a JSON array of tags, written as the event's tags are, in its content, encrypted for its author
/// alone: NIP-44, with the conversation key of the author's secret key and their own public key.
/// Older clients encrypted it with NIP-04, whose text ends in "?iv=": it is read too, and written
/// again with NIP-44 the next time the list changes.
module PrivateItems =

    /// The content that holds `tags` privately: "" for none
    let encrypt (secret: SecretKey) (tags: Tag list) =
        if List.isEmpty tags then ""
        else
            let author = SecretKey.getPubKey secret
            Tag.Encode.tagList tags |> Encode.toString 0 |> EncryptedPayload.encryptFor secret author

    /// The tags a list's content holds privately, read with its author's secret key: none for an
    /// empty content. Fails for a content that is not theirs, or not encrypted as NIP-51 says.
    let decrypt (secret: SecretKey) (content: string) : Result<Tag list, string> =
        if String.IsNullOrWhiteSpace content then Ok []
        else
            try
                let author = SecretKey.getPubKey secret
                let json =
                    // Base64, which NIP-44's payload is, has no "?"
                    if content.Contains "?iv=" then
                        match content.Split "?iv=" with
                        | [| cipherText; iv |] ->
                            Encryption.decrypt (Event.sharedKey author secret) (Convert.FromBase64String iv) (Convert.FromBase64String cipherText)
                        | _ -> failwith "it is not NIP-04's ciphertext?iv=vector"
                    else
                        EncryptedPayload.decryptFrom secret author content
                Decode.fromString Tag.Decode.tagList json
            with e ->
                Error e.Message

/// A mute list (NIP-51, kind 10000): what its author does not want to see in their feeds or be
/// notified of. Each item is a tag, public or private (`PrivateItems`).
module MuteList =

    type Item =
        /// "p": an author, by the hex of their public key, lowercase
        | Author of string
        /// "t": a hashtag, lowercase, without its "#"
        | Hashtag of string
        /// "word": a word, or words, lowercase
        | Word of string
        /// "e": a thread, by the hex id of its root, lowercase
        | Thread of string

    let private isHexKey (text: string) = text.Length = 64 && text |> Seq.forall Uri.IsHexDigit

    /// The item a tag names, if it is one of a mute list's
    let itemOf (tag: Tag) =
        match tag with
        | Tag ("p", key :: _) when isHexKey key -> Some (Author (key.ToLowerInvariant()))
        | Tag ("t", hashtag :: _) when hashtag.Trim().TrimStart('#') <> "" ->
            Some (Hashtag (hashtag.Trim().TrimStart('#').ToLowerInvariant()))
        | Tag ("word", word :: _) when word.Trim() <> "" -> Some (Word (word.Trim().ToLowerInvariant()))
        | Tag ("e", id :: _) when isHexKey id -> Some (Thread (id.ToLowerInvariant()))
        | _ -> None

    /// The tag of an item
    let tagOf (item: Item) =
        match item with
        | Author key -> Tag ("p", [ key ])
        | Hashtag hashtag -> Tag ("t", [ hashtag ])
        | Word word -> Tag ("word", [ word ])
        | Thread id -> Tag ("e", [ id ])

    /// The items the tags name, in their order, each once
    let itemsOf (tags: Tag list) = tags |> List.choose itemOf |> List.distinct

    /// Whether a tag names the item, whatever case it writes it in
    let names (item: Item) (tag: Tag) = itemOf tag = Some item

    /// An author to mute
    let author (author: AuthorId) = Author (AuthorId.toHex author)

    /// A thread to mute, by the id of its root
    let thread (root: EventId) = Thread (EventId.toHex root)

/// Bookmarks (NIP-51, kind 10003): the notes ("e") and articles ("a") their author saved, in the
/// order they saved them. Each is a tag, public or private (`PrivateItems`).
module BookmarkList =

    /// The tag that saves a note
    let noteTag (note: EventId) = Tag ("e", [ EventId.toHex note ])

    /// Whether a tag saves the note
    let names (note: EventId) (tag: Tag) =
        match tag with
        | Tag ("e", id :: _) -> String.Equals(id, EventId.toHex note, StringComparison.OrdinalIgnoreCase)
        | _ -> false

    /// The notes the tags save, in their order, each once
    let notesOf (tags: Tag list) =
        tags
        |> List.choose (function
            | Tag ("e", id :: _) -> EventId.parse id |> Result.toOption
            | _ -> None)
        |> List.distinctBy EventId.toHex
