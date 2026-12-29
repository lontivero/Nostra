namespace Nostra

open System.Text.RegularExpressions

module Content =
  // A link ends at its last character that is not sentence punctuation, so a link that ends
  // a sentence leaves out the sentence's period while a link ending in "/" keeps it.
  // A NIP-19 code is read with "nostr:" before it (NIP-27) or without: many write it bare. In a
  // link it stays part of the link, which matches first.
  // A Lightning invoice (BOLT11) is read with "lightning:" before it or without, in either case:
  // its prefix ("lnbc" and the amount), "1", then its data, in bech32's letters.
  // A Lightning offer (BOLT12) too: "lno1" and its data, which "+" and spaces may split.
  let private contentRegex =
      Regex(
          @"\b(?:nostr:)?(?<nip27>(?:note|npub|naddr|nevent|nprofile)1\w+)\b"
          + @"|\b(?i:lightning:)?(?<invoice>(?i:ln(?:bcrt|bc|tbs|tb)[0-9]*[munp]?1[02-9ac-hj-np-z]{100,}))\b"
          + @"|\b(?i:lightning:)?(?<offer>(?i:lno1[02-9ac-hj-np-z]+(?:\+\s*[02-9ac-hj-np-z]+)*))\b"
          + @"|#(?<hashtag>\w+)\b|\b(?<reference>https?:\/\/\S*[^\s.,;:!?'"")\]}>])",
          RegexOptions.Compiled)
  let private imageExtensions = [| ".jpg"; ".jpeg"; ".png"; ".gif"; ".webp" |]
  let private videoExtensions = [| ".mp4"; ".webm"; ".mov"; ".m4v"; ".mkv"; ".ogv" |]

  // Whether the link's path, without its query, ends in one of the extensions
  let private endsIn (extensions: string[]) (url: string) =
      let urlLower = url.ToLowerInvariant()
      let baseUrl = match urlLower.IndexOf('?') with | -1 -> urlLower | idx -> urlLower.Substring(0, idx)
      extensions |> Array.exists (fun ext -> baseUrl.EndsWith(ext))

  let private isImageUrl = endsIn imageExtensions

  /// Whether a link is to a video file, by its extension
  let isVideoUrl = endsIn videoExtensions

  type ContentPart =
      | TextPart of string
      | ImagePart of string
      /// A link to a video file
      | VideoPart of string
      | UrlPart of string
      | HashtagPart of string
      | MentionPart of AuthorId * relays: string list
      | EventPart of EventId * relays: string list * author: AuthorId option
      /// An event by its address (an naddr): the newest of its versions, as its kind, author and
      /// "d" tag name it (NIP-01's "kind:pubkey:d", `Event.address`)
      | AddressPart of kind: Kind * author: AuthorId * identifier: string * relays: string list
      /// A Lightning invoice (BOLT11) that reads right (`Bolt11.parse`)
      | InvoicePart of Bolt11.Invoice
      /// A Lightning offer (BOLT12) that reads right (`Bolt12.parse`)
      | OfferPart of Bolt12.Offer

  let parseContent (content: string) : ContentPart list =
      if isNull content || content.Length = 0 then
          []
      else
      let matches = contentRegex.Matches(content)
      if matches.Count = 0 then
          [ TextPart content ]
      else
          let parts = ResizeArray<ContentPart>()
          let mutable lastIndex = 0

          for m in matches do
              if m.Index > lastIndex then
                  let text = content.Substring(lastIndex, m.Index - lastIndex)
                  if text.Length > 0 then
                      parts.Add(TextPart text)

              let nip27Group = m.Groups["nip27"]
              let invoiceGroup = m.Groups["invoice"]
              let offerGroup = m.Groups["offer"]
              let hashtagGroup = m.Groups["hashtag"]
              let referenceGroup = m.Groups["reference"]

              if nip27Group.Success then
                  match Shareable.decode nip27Group.Value with
                  | Some (NPub authorId) -> parts.Add(MentionPart(authorId, []))
                  | Some (NProfile(authorId, relays)) -> parts.Add(MentionPart(authorId, relays))
                  | Some (Note eventId) -> parts.Add(EventPart(eventId, [], None))
                  | Some (NEvent(eventId, relays, author, _)) -> parts.Add(EventPart(eventId, relays, author))
                  | Some (NAddr(kind, author, identifier, relays)) -> parts.Add(AddressPart(kind, author, identifier, relays))
                  | _ -> parts.Add(TextPart m.Value)
              elif invoiceGroup.Success then
                  match Bolt11.parse invoiceGroup.Value with
                  | Some invoice -> parts.Add(InvoicePart invoice)
                  | None -> parts.Add(TextPart m.Value)
              elif offerGroup.Success then
                  match Bolt12.parse offerGroup.Value with
                  | Some offer -> parts.Add(OfferPart offer)
                  | None -> parts.Add(TextPart m.Value)
              elif hashtagGroup.Success then
                  parts.Add(HashtagPart hashtagGroup.Value)
              elif referenceGroup.Success then
                  let url = referenceGroup.Value
                  if isImageUrl url then
                      parts.Add(ImagePart url)
                  elif isVideoUrl url then
                      parts.Add(VideoPart url)
                  else
                      parts.Add(UrlPart url)

              lastIndex <- m.Index + m.Length

          if lastIndex < content.Length then
              let text = content.Substring(lastIndex)
              if text.Length > 0 then
                  parts.Add(TextPart text)

          parts |> Seq.toList

  /// What a note says of the files it links to, in its "imeta" tags (NIP-92), by their URL:
  /// each tag's fields ("m" its type, "dim", "blurhash", "image" or "thumb" a picture of it...),
  /// with the first value of each. A tag without a "url" is left out, and of two tags for the
  /// same file the first is kept.
  let mediaOf (tags: Tag list) : Map<string, Map<string, string>> =
      tags
      |> List.choose (function
          | Tag ("imeta", entries) ->
              let fields =
                  entries
                  |> List.choose (fun entry ->
                      match entry.IndexOf ' ' with
                      | -1 -> None
                      | space -> Some (entry.Substring(0, space), entry.Substring(space + 1).Trim()))
                  |> List.distinctBy fst
                  |> Map.ofList
              fields |> Map.tryFind "url" |> Option.map (fun url -> url, fields)
          | _ -> None)
      |> List.distinctBy fst
      |> Map.ofList

  /// The address of a picture of a file, from what a note says of it (see mediaOf): its "image"
  /// (NIP-94's preview), or else its "thumb"
  let previewOf (fields: Map<string, string>) =
      [ "image"; "thumb" ]
      |> List.tryPick (fun key -> Map.tryFind key fields)
      |> Option.filter (fun url -> url.StartsWith "https://" || url.StartsWith "http://")

  /// The tags a text note needs for what its parts reference: a "p" tag for each profile it
  /// mentions (NIP-27), a "q" tag for each note it quotes (NIP-18) plus a "p" tag for the
  /// quoted author when known, and a lowercase "t" tag for each hashtag. An event quoted by its
  /// address (an naddr) gets a "q" tag of the address, as NIP-18 allows, and its author a "p" tag.
  let tagsOf (parts: ContentPart list) : Tag list =
      parts
      |> List.collect (function
          | MentionPart (author, _) -> [ Tag.authorTag author ]
          | EventPart (eventId, relays, author) ->
              let quoted =
                  match relays, author with
                  | [], None -> [ EventId.toHex eventId ]
                  | _ ->
                      EventId.toHex eventId
                      :: (relays |> List.tryHead |> Option.defaultValue "")
                      :: (author |> Option.map AuthorId.toHex |> Option.toList)
              Tag ("q", quoted) :: (author |> Option.map Tag.authorTag |> Option.toList)
          | AddressPart (kind, author, identifier, relays) ->
              [ Tag ("q", Event.address kind author identifier :: (relays |> List.truncate 1))
                Tag.authorTag author ]
          | HashtagPart hashtag -> [ Tag ("t", [ hashtag.ToLowerInvariant() ]) ]
          | TextPart _ | ImagePart _ | VideoPart _ | UrlPart _ | InvoicePart _ | OfferPart _ -> [])
      |> List.distinct

  /// The tags of what a text references, read as plain text (see tagsOf). A note is read as
  /// Markdown: `Markdown.referenceTags`.
  let referenceTags (content: string) : Tag list = tagsOf (parseContent content)

  /// Adds to a note the tags of what its content references (see referenceTags), each once
  let withReferenceTags (note: Event.UnsignedEvent) =
      { note with Tags = note.Tags @ referenceTags note.Content |> List.distinct }

  let contentToExtractRegex content =
      contentRegex.Matches(content)
      |> Seq.collect (_.Groups)
      |> Seq.filter (_.Success)
      |> Seq.map (fun g -> g.Name, g.Value)

  let extractReferences content =
      let parseMentions = function
          | "nip27", mention ->
              Shareable.decode mention
              |> Option.map (function
                 | NPub authorId -> Tag.authorTag authorId
                 | Note eventId -> Tag.eventRefTag eventId
                 | NProfile(AuthorId authorId, relays) -> Tag("p", (Utils.toHex (authorId.ToBytes()))::relays)
                 | NEvent(EventId eventId, relays, _, _) -> Tag("e", (Utils.toHex eventId)::relays)
                 | NRelay relay -> Tag.relayTag [relay]
                 | NAddr (kind, author, identifier, relays) ->
                     Tag("a", $"{int kind}:{AuthorId.toHex author}:{identifier}" :: List.truncate 1 relays)
                 | NSec _ -> failwith "Are you crazy!?" )
          | "reference", reference ->
              Some (Tag("r", [reference]))
          | "hashtag", hashtag ->
              Some (Tag("t", [hashtag]))
          | _ -> None

      (contentToExtractRegex content, [])
      ||> Seq.foldBack (fun g acc -> (parseMentions g)::acc)
      |> Seq.choose id
      |> Seq.toList


/// Custom emoji (NIP-30): an "emoji" tag gives the picture of a shortcode, which the event's text
/// writes between colons (":soapbox:"). Notes, comments, reactions and profiles have them.
[<RequireQualifiedAccess>]
module CustomEmoji =
  // Letters, digits, hyphens and underscores, as NIP-30 says
  let private shortcodeRegex = Regex(@"^[A-Za-z0-9_-]+$", RegexOptions.Compiled)
  let private inTextRegex = Regex(@":([A-Za-z0-9_-]+):", RegexOptions.Compiled)

  /// Whether a text can be a shortcode
  let isShortcode (text: string) = shortcodeRegex.IsMatch text

  /// The pictures an event's "emoji" tags give, by shortcode. A tag whose shortcode is not one,
  /// or whose picture is not an http or https address, is left out; of two tags for the same
  /// shortcode the first is kept.
  let ofTags (tags: Tag list) : Map<string, string> =
      tags
      |> List.choose (function
          | Tag ("emoji", shortcode :: url :: _)
              when isShortcode shortcode && (url.StartsWith "https://" || url.StartsWith "http://") ->
              Some (shortcode, url)
          | _ -> None)
      |> List.distinctBy fst
      |> Map.ofList

  /// The "emoji" tag that gives a shortcode its picture
  let tag (shortcode: string) (url: string) = Tag ("emoji", [ shortcode; url ])

  /// A piece of a text: text, or a custom emoji it writes
  type Piece =
      | Text of string
      | Emoji of shortcode: string * url: string

  /// The text cut where it writes a shortcode that `emoji` gives a picture (`ofTags`), in order.
  /// Other text between colons stays text: "at 10:30:45" writes no emoji, and in "a:b:cat:" the
  /// colon that closes ":b:" opens ":cat:".
  let split (emoji: Map<string, string>) (text: string) : Piece list =
      if System.String.IsNullOrEmpty text then []
      elif emoji.IsEmpty || not (text.Contains ':') then [ Text text ]
      else
          let pieces = ResizeArray<Piece>()
          let mutable textStart = 0
          let mutable m = inTextRegex.Match text
          while m.Success do
              let shortcode = m.Groups[1].Value
              match Map.tryFind shortcode emoji with
              | Some url ->
                  if m.Index > textStart then
                      pieces.Add (Text (text.Substring(textStart, m.Index - textStart)))
                  pieces.Add (Emoji (shortcode, url))
                  textStart <- m.Index + m.Length
                  m <- inTextRegex.Match(text, textStart)
              | None ->
                  m <- inTextRegex.Match(text, m.Index + m.Length - 1)
          if textStart < text.Length then
              pieces.Add (Text (text.Substring textStart))
          List.ofSeq pieces

  /// The custom emoji a reaction (NIP-25) reacts with: its content is a shortcode alone, which
  /// its tags give a picture (NIP-30)
  let ofReaction (content: string) (tags: Tag list) : (string * string) option =
      let content = content.Trim()
      if content.Length > 2 && content.StartsWith ':' && content.EndsWith ':' then
          let shortcode = content.Substring(1, content.Length - 2)
          if isShortcode shortcode then
              ofTags tags |> Map.tryFind shortcode |> Option.map (fun url -> shortcode, url)
          else None
      else None
