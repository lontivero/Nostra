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

    [<RequireQualifiedAccess>]
    type Item =
        /// "e": a note, by its hex id, lowercase
        | Note of string
        /// "a": an article (NIP-23), by its address (`Event.address`), its author's key lowercase:
        /// every version of it
        | Article of string

    let private isHex (text: string) = text.Length = 64 && text |> Seq.forall Uri.IsHexDigit

    /// The item a tag names, if it saves a note or an article
    let itemOf (tag: Tag) =
        match tag with
        | Tag ("e", id :: _) when isHex id -> Some (Item.Note (id.ToLowerInvariant()))
        | Tag ("a", address :: _) ->
            match address.Split(':', 3) with
            | [| kind; key; identifier |] when kind = string (int Kind.Article) && isHex key ->
                Some (Item.Article $"{kind}:{key.ToLowerInvariant()}:{identifier}")
            | _ -> None
        | _ -> None

    /// The tag of an item
    let tagOf (item: Item) =
        match item with
        | Item.Note id -> Tag ("e", [ id ])
        | Item.Article address -> Tag ("a", [ address ])

    /// The items the tags save, in their order, each once
    let itemsOf (tags: Tag list) = tags |> List.choose itemOf |> List.distinct

    /// Whether a tag saves the item, whatever case it writes a key in
    let names (item: Item) (tag: Tag) = itemOf tag = Some item

    /// A note to save
    let note (note: EventId) = Item.Note (EventId.toHex note)

    /// An article to save, in all its versions
    let article (author: AuthorId) (identifier: string) = Item.Article (Event.address Kind.Article author identifier)

    /// The notes the tags save, in their order, each once
    let notesOf (tags: Tag list) =
        itemsOf tags |> List.choose (function Item.Note id -> EventId.parse id |> Result.toOption | Item.Article _ -> None)

/// An interest set (NIP-51, kind 30015): hashtags ("t") under a title, addressable by its "d"
/// tag. An author may have several; a client shows the notes tagged with a set's hashtags as a feed.
module InterestSet =

    type InterestSet = {
        /// Its "d" tag
        Identifier: string
        /// Its "title" tag, or the "name" of older lists; its "d" tag when it has neither
        Title: string
        /// Its hashtags (`hashtag`), in their order, each once
        Hashtags: string list
    }

    /// A hashtag as a set keeps it (NIP-24): lowercase, without its "#" or the spaces around it.
    /// None when nothing is left, or it holds a space.
    let hashtag (text: string) =
        let tag = text.Trim().TrimStart('#').ToLowerInvariant()
        if tag = "" || tag |> Seq.exists Char.IsWhiteSpace then None else Some tag

    /// The hashtags in a text, each once, in their order: words between spaces or commas, with
    /// their "#" or without
    let hashtagsIn (text: string) =
        text.Split([| ' '; ','; '\t'; '\r'; '\n' |], StringSplitOptions.RemoveEmptyEntries)
        |> List.ofArray
        |> List.choose hashtag
        |> List.distinct

    let private firstValue (name: string) (tags: Tag list) =
        tags |> List.tryPick (function Tag (tagName, value :: _) when tagName = name && value.Trim() <> "" -> Some (value.Trim()) | _ -> None)

    /// The set a set's tags make, if they have a "d" tag
    let ofTags (tags: Tag list) : InterestSet option =
        tags
        |> List.tryPick (function Tag ("d", identifier :: _) -> Some identifier | _ -> None)
        |> Option.map (fun identifier ->
            { Identifier = identifier
              Title = firstValue "title" tags |> Option.orElse (firstValue "name" tags) |> Option.defaultValue identifier
              Hashtags = tags |> List.choose (function Tag ("t", tag :: _) -> hashtag tag | _ -> None) |> List.distinct })

    /// The set an event is, if it is one: of kind 30015, with a "d" tag
    let ofEvent (event: Event) : InterestSet option =
        if event.Kind <> Kind.InterestSet then None else ofTags event.Tags

    let private hashtagTags (hashtags: string list) = hashtags |> List.map (fun tag -> Tag ("t", [ tag ]))

    /// The tags of a new set
    let create (identifier: string) (title: string) (hashtags: string list) : Tag list =
        [ Tag ("d", [ identifier ]); Tag ("title", [ title ]) ] @ hashtagTags hashtags

    /// A set's tags with these hashtags in place of its own, in their order: its other tags
    /// (its "d", title, picture, description) stay as published
    let withHashtags (hashtags: string list) (tags: Tag list) : Tag list =
        (tags |> List.filter (function Tag ("t", _) -> false | _ -> true)) @ hashtagTags hashtags

    /// A "d" tag for a new set with this title: its letters and digits, lowercase, the words
    /// joined by "-" ("tags" when it has none), and a number after it when one of `taken` is it
    /// already: "bitcoin-2"
    let identifierFor (title: string) (taken: string list) =
        let words =
            title.ToLowerInvariant()
            |> String.map (fun c -> if Char.IsLetterOrDigit c then c else ' ')
            |> fun text -> text.Split(' ', StringSplitOptions.RemoveEmptyEntries)
        let slug = if words.Length = 0 then "tags" else String.Join("-", words)
        let taken = Set.ofList taken
        if not (taken.Contains slug) then slug
        else Seq.initInfinite (fun n -> $"{slug}-{n + 2}") |> Seq.find (taken.Contains >> not)

    /// The address of an author's set (`Event.address`)
    let address (author: AuthorId) (identifier: string) = Event.address Kind.InterestSet author identifier

    /// The sets of its own author a deletion request (NIP-09) deletes, by their "d" tags: those
    /// its "a" tags name. A request deletes only its author's events.
    let deletedBy (deletion: Event) : string list =
        if deletion.Kind <> Kind.Delete then []
        else
            deletion.Tags
            |> List.choose (function
                | Tag ("a", address :: _) ->
                    match Event.parseAddress address with
                    | Some (kind, author, identifier) when kind = Kind.InterestSet && AuthorId.equals author deletion.PubKey -> Some identifier
                    | _ -> None
                | _ -> None)
