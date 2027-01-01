namespace Nostra.Desktop

open Nostra
open Nostra.Desktop.Infrastructure

/// What a note's content holds, parsed once per content: its Markdown blocks and parts, what it
/// quotes and links to, its links' previews; and what clicks in it do (`ContentClicks`)
module NoteContent =
    // URL preview data
    type PreviewData = {
        Image: string option
        Title: string option
        Description: string option
        SiteName: string option
    }

    // Twitter/X tweet preview data
    type TweetData = {
        AuthorName: string
        AuthorHandle: string
        Content: string
        Date: string option
        /// A picture of the post's first photo or video
        Media: string option
    }

    // URL preview state - must be defined before renderContentPart
    type UrlPreview =
        | PreviewPending
        | PreviewLoaded of PreviewData
        | TweetPreviewLoaded of TweetData
        | PreviewNotAvailable

    /// What clicks in a note's content do: a picture opens in the image viewer, with the note's
    /// other pictures, a video in the video player, a hashtag opens the notes tagged with it, and
    /// a mention its author's page, looked for on the relays the mention names too, where an
    /// `Opening` says (`Common.opensPage`). `Key` names the note, so a control reused for another
    /// note gets its clicks. `Pictures` says which pictures the content shows, and `Media` what
    /// the note says of the files it links to.
    type ContentClicks = {
        Key: string
        OpenPicture: string -> unit
        OpenVideo: string -> unit
        OpenHashtag: string -> Opening -> unit
        OpenAuthor: AuthorId -> string list -> Opening -> unit
        /// A link to what a NIP-19 code names (`Markdown.NostrLink`): the pointer came over it, or
        /// it was clicked
        LinkHovered: Content.ContentPart -> unit
        OpenLinked: Content.ContentPart -> Opening -> unit
        /// The notes the content's links name that the row holds, by `quoteKey`, for their tips
        Linked: Map<byte[], FeedEvent>
        Pictures: PictureSettings
        Media: Map<string, Map<string, string>>
        /// The pictures of the custom emoji (NIP-30) the content writes, by shortcode
        Emoji: Map<string, string> }

    let opensPicture (clicks: ContentClicks) (url: string) =
        Common.opensOnClick $"{clicks.Key} {url}" (fun () -> clicks.OpenPicture url)

    // Parsed content of each note, kept while its content string is alive: its Markdown blocks,
    // and the content parts in them
    let private parsedContent =
        System.Runtime.CompilerServices.ConditionalWeakTable<string, Markdown.Block list * Content.ContentPart list * Content.ContentPart list>()

    let private parsed (content: string) =
        parsedContent.GetValue(content, fun content ->
            let blocks = Markdown.parse content
            blocks, Markdown.parts blocks, Markdown.linked blocks)

    let contentBlocks (content: string) = let blocks, _, _ = parsed content in blocks

    let contentParts (content: string) = let _, parts, _ = parsed content in parts

    /// What the links of a note's content name (`Markdown.NostrLink`): profiles, notes, events
    /// by their address
    let contentLinks (content: string) = let _, _, linked = parsed content in linked

    /// What a kind of event is, in words
    let kindName (kind: Kind) =
        match int kind with
        | 0 -> "Profile"
        | 1 -> "Note"
        | 3 -> "Follow list"
        | 4 -> "Direct message"
        | 5 -> "Deletion"
        | 6 -> "Repost"
        | 7 -> "Reaction"
        | 13 -> "Seal"
        | 14 -> "Chat message"
        | 15 -> "File message"
        | 16 -> "Generic repost"
        | 1059 -> "Gift wrap"
        | 1111 -> "Comment"
        | 9734 -> "Zap request"
        | 9735 -> "Zap"
        | 9802 -> "Highlight"
        | 10000 -> "Mute list"
        | 10001 -> "Pinned notes"
        | 10002 -> "Relay list"
        | 10003 -> "Bookmarks"
        | 10007 -> "Search relays"
        | 10050 -> "Message relays"
        | 10063 -> "Media servers"
        | 30023 -> "Article"
        | _ when System.Enum.IsDefined kind -> $"{kind}"
        | number -> $"Kind {number}"

    /// The key under which the feed keeps an event quoted by its address (an naddr): the
    /// address's text in UTF-8 (`Event.address`), longer than an event's id, so the two never meet
    let addressKey (address: string) = System.Text.Encoding.UTF8.GetBytes address

    /// Where the feed keeps what a part of a note quotes (`Model.EventCache`, `QuotedNotes`, a
    /// row's `Events`): a note by its id, an event quoted by its address by `addressKey`. None for
    /// the parts that quote nothing.
    let quoteKey (part: Content.ContentPart) : byte[] option =
        match part with
        | Content.EventPart (eventId, _, _) -> Some (EventId.toBytes eventId)
        | Content.AddressPart (kind, author, identifier, _) -> Some (addressKey (Event.address kind author identifier))
        | _ -> None

    // A note's first links get a preview card, the others are shown as plain links:
    // a card per link made notes with many links thousands of pixels tall.
    let private maxPreviewCards = 2

    let previewCardUrls (parts: Content.ContentPart list) =
        parts
        |> List.choose (function Content.UrlPart url -> Some url | _ -> None)
        |> List.distinct
        |> List.truncate maxPreviewCards

    /// The links of a note's content that get a preview card
    let previewUrlsOf (content: string) = previewCardUrls (contentParts content)
