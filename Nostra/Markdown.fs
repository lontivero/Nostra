namespace Nostra

open System
open System.Net
open System.Text
open System.Text.RegularExpressions

/// The part of Markdown that notes use. Notes are plain text (NIP-01), but some are written in
/// Markdown, and plain text reads the same either way, so every note is read like this:
/// - blocks: "#" headings, ">" quotes, ``` code blocks, "---" rules, and "-", "*", "+" and "1."
///   list items, nested by their indentation;
/// - inline: **bold**, *italic* (also with "_"), `code`, [links](https://...), links to what a
///   NIP-19 code names ([↗](nostr:nevent1...), or the code bare: `NostrLink`),
///   ![images](https://...) (with a title or not, and inside a link), <https://...>, backslash
///   escapes and HTML entities ("&amp;").
/// The text between them is read by Content, for mentions, hashtags, links and quoted notes.
/// HTML is not read: `withoutHtml` takes it out of a text that should have none (an article's).
module Markdown =

    type Emphasis = { Bold: bool; Italic: bool }

    let plain = { Bold = false; Italic = false }

    type Inline =
        /// A part of the content (text, mention, hashtag, link, image or quoted note)
        | Part of Content.ContentPart * Emphasis
        | Code of string
        /// A link shown as its own text
        | Link of label: string * url: string * Emphasis
        /// A link to what a NIP-19 code names (NIP-21's "nostr:" before it, or the code bare),
        /// shown as its own text: a profile (`Content.MentionPart`), a note (`EventPart`) or an
        /// event by its address (`AddressPart`). Articles cite their sources so ("[↗](nostr:...)"):
        /// it is a link, not a mention nor a quote.
        | NostrLink of label: string * target: Content.ContentPart * Emphasis

    type Block =
        /// Lines of text. Their line breaks and blank lines are kept, as in a plain note.
        | Paragraph of Inline list
        | Heading of level: int * Inline list
        | Quote of Inline list
        /// A list item, 0 deep at the top of its list. `number` is its "1." or "1)", None for a bullet.
        | ListItem of depth: int * number: string option * Inline list
        | CodeBlock of string
        | Rule

    // ---- Inline ----

    // Where a link or an image goes: "(https://...)", the address in angle brackets or not, and
    // maybe a title after it ("(https://... "A title")"), which is not shown
    let private destination (name: string) =
        $@"\([ \t]*(?:<(?<{name}>https?://[^>\s]+)>|(?<{name}>https?://[^)\s]+))"
        + @"(?:[ \t]+(?:""[^""\n]*""|'[^'\n]*'|\([^)\n]*\)))?[ \t]*\)"

    // Where a link to what a NIP-19 code names goes: "(nostr:nevent1...)", or the code bare
    let private nostrDestination (name: string) =
        $@"\([ \t]*(?:nostr:)?(?<{name}>(?:note|npub|naddr|nevent|nprofile)1[0-9a-z]+)[ \t]*\)"

    // What emphasis can neither cut nor style the inside of. Code, links and escapes are read
    // first, so the "_" in a link or the "*" in code is never emphasis. A picture that is a
    // link ("[![alt](picture)](link)") is a picture.
    let private atomRegex =
        Regex(
            @"`(?<code>[^`\n]+)`"
            + @"|\[!\[[^\]\n]*\]" + destination "linkedImage" + @"\]" + destination "imageLink"
            + @"|!\[(?<alt>[^\]\n]*)\]" + destination "image"
            + @"|\[(?<label>[^\]\n]+)\](?:" + destination "link" + "|" + nostrDestination "nostrLink" + ")"
            + @"|<(?<autolink>https?://[^>\s]+)>"
            + @"|\\(?<escaped>[!-/:-@\[-`{-~])",
            RegexOptions.Compiled)

    // A link's whole text made bold or italic: "[*site*](https://...)"
    let private emphasizedLabelRegex = Regex(@"^(\*{1,3}|_{1,3})(?![\s*_])(.+?)(?<![\s*_])\1$", RegexOptions.Compiled)

    /// A link's text without the marks that make all of it bold or italic, and the emphasis
    /// they give it besides `emphasis`, the text's around it
    let private labelEmphasis (emphasis: Emphasis) (label: string) =
        let m = emphasizedLabelRegex.Match label
        if not m.Success then label, emphasis
        else
            let marks = m.Groups[1].Value.Length
            m.Groups[2].Value, { Bold = emphasis.Bold || marks >= 2; Italic = emphasis.Italic || marks <> 2 }

    // A space written as an entity ("&#x20;", "&nbsp;") stands in the text as another space
    // until emphasis is read: written so, it is no space to emphasis, as CommonMark reads it, and
    // "*More:&#x20;*" is italic. Content still ends a link at it.
    let private entitySpace = ' '
    let private entityNoBreakSpace = ' '

    let private withSpaces (text: string) =
        text.Replace(entitySpace, ' ').Replace(entityNoBreakSpace, ' ')

    // Emphasis is strict, so plain text keeps its asterisks and underscores: it opens before a
    // character that is not a space, closes after one, is never inside a word ("snake_case",
    // "2*3*4") and never crosses a line.
    let private emphasisRegex =
        let around (mark: string) (name: string) =
            let c = Regex.Escape(string mark[0])
            let space = $@"[\s{c}-[{entitySpace}{entityNoBreakSpace}]]"
            $@"(?<![\p{{L}}\p{{N}}{c}]){Regex.Escape mark}(?!{space})(?<{name}>.+?)(?<!{space}){Regex.Escape mark}(?![\p{{L}}\p{{N}}{c}])"
        Regex(
            String.Join("|", [
                around "***" "both"; around "**" "bold"; around "*" "italic"
                around "___" "both2"; around "__" "bold2"; around "_" "italic2" ]),
            RegexOptions.Compiled)

    // Stands for an atom in the text emphasis is read in. Notes can hold it too (it is the
    // invisible "object replacement character"): it is taken out of them first.
    let private placeholder = '￼'

    let private withoutPlaceholders (text: string) = text.Replace(string placeholder, "")

    let private entityRegex =
        Regex(@"&(?:#[0-9]{1,7}|#[xX][0-9a-fA-F]{1,6}|[A-Za-z][A-Za-z0-9]{1,31});", RegexOptions.Compiled)

    // HTML entities ("&amp;", "&#x72;") are read before hashtags, or "&#x72;" has the hashtag
    // "#x72". A space stays a stand-in until emphasis is read (`withSpaces`).
    let private decodeEntities (text: string) =
        if text.Contains '&' then
            entityRegex.Replace(text, fun m ->
                match WebUtility.HtmlDecode m.Value with
                | " " -> string entitySpace
                | " " -> string entityNoBreakSpace
                | decoded -> decoded)
            |> withoutPlaceholders
        else text

    /// The text with each atom replaced by the placeholder, and the atoms, in order
    let private mask (text: string) =
        let masked = StringBuilder()
        let atoms = ResizeArray<Emphasis -> Inline>()
        let addAtom atom =
            masked.Append placeholder |> ignore
            atoms.Add atom
        // Text between atoms is read by Content: its mentions, hashtags and links are atoms too
        let addText (text: string) =
            for part in Content.parseContent (decodeEntities text) do
                match part with
                | Content.TextPart text -> masked.Append text |> ignore
                | part -> addAtom (fun emphasis -> Part (part, emphasis))
        let mutable last = 0
        for m in atomRegex.Matches text do
            addText (text.Substring(last, m.Index - last))
            if m.Groups["code"].Success then
                let code = m.Groups["code"].Value
                addAtom (fun _ -> Code code)
            elif m.Groups["image"].Success || m.Groups["linkedImage"].Success then
                let url = if m.Groups["image"].Success then m.Groups["image"].Value else m.Groups["linkedImage"].Value
                // A video in an image's syntax is still a video
                let part = if Content.isVideoUrl url then Content.VideoPart url else Content.ImagePart url
                addAtom (fun emphasis -> Part (part, emphasis))
            elif m.Groups["link"].Success then
                let label, url = withSpaces (decodeEntities m.Groups["label"].Value), m.Groups["link"].Value
                addAtom (fun emphasis ->
                    let label, emphasis = labelEmphasis emphasis label
                    Link (label, url, emphasis))
            elif m.Groups["nostrLink"].Success then
                // What the code names, or the text as written when it names nothing
                match Content.parseContent m.Groups["nostrLink"].Value with
                | [ (Content.MentionPart _ | Content.EventPart _ | Content.AddressPart _) as target ] ->
                    let label = withSpaces (decodeEntities m.Groups["label"].Value)
                    addAtom (fun emphasis ->
                        let label, emphasis = labelEmphasis emphasis label
                        NostrLink (label, target, emphasis))
                | _ -> addText m.Value
            elif m.Groups["autolink"].Success then
                for part in Content.parseContent m.Groups["autolink"].Value do
                    addAtom (fun emphasis -> Part (part, emphasis))
            else
                let escaped = m.Groups["escaped"].Value
                addAtom (fun emphasis -> Part (Content.TextPart escaped, emphasis))
            last <- m.Index + m.Length
        addText (text.Substring last)
        masked.ToString(), List.ofSeq atoms

    /// The text cut where its emphasis changes, without the marks
    let rec private emphasize (emphasis: Emphasis) (text: string) : (string * Emphasis) list =
        let styled (m: Match) =
            let group (name: string) = m.Groups[name]
            if (group "both").Success then (group "both").Value, { Bold = true; Italic = true }
            elif (group "both2").Success then (group "both2").Value, { Bold = true; Italic = true }
            elif (group "bold").Success then (group "bold").Value, { emphasis with Bold = true }
            elif (group "bold2").Success then (group "bold2").Value, { emphasis with Bold = true }
            elif (group "italic").Success then (group "italic").Value, { emphasis with Italic = true }
            else (group "italic2").Value, { emphasis with Italic = true }
        // Matching from an index keeps the text before it, which the marks' rules look at
        let rec from (start: int) =
            let m = emphasisRegex.Match(text, start)
            if not m.Success then [ text.Substring start, emphasis ]
            else
                let inner, innerEmphasis = styled m
                (text.Substring(start, m.Index - start), emphasis)
                :: emphasize innerEmphasis inner
                @ from (m.Index + m.Length)
        from 0 |> List.filter (fun (text, _) -> text.Length > 0)

    /// The inline Markdown of a text, on top of what Content reads in it
    let private inlines (text: string) : Inline list =
        let masked, atoms = mask text
        let next = ref atoms
        let pieces = [
            for segment, emphasis in emphasize plain masked do
                let current = StringBuilder()
                for c in segment do
                    if c = placeholder then
                        if current.Length > 0 then
                            Part (Content.TextPart (withSpaces (current.ToString())), emphasis)
                            current.Clear() |> ignore
                        match next.Value with
                        | atom :: rest ->
                            atom emphasis
                            next.Value <- rest
                        | [] -> ()
                    else
                        current.Append c |> ignore
                if current.Length > 0 then
                    Part (Content.TextPart (withSpaces (current.ToString())), emphasis) ]
        // Text that the atoms and marks cut, and that reads the same, is joined again
        List.foldBack
            (fun piece joined ->
                match piece, joined with
                | Part (Content.TextPart a, x), Part (Content.TextPart b, y) :: rest when x = y ->
                    Part (Content.TextPart (a + b), x) :: rest
                | _ -> piece :: joined)
            pieces []

    // ---- Blocks ----

    let private headingRegex = Regex(@"^ {0,3}(#{1,6})[ \t]+(.+?)(?:[ \t]+#+)?[ \t]*$", RegexOptions.Compiled)
    let private ruleRegex = Regex(@"^ {0,3}([-*_])(?:[ \t]*\1){2,}[ \t]*$", RegexOptions.Compiled)
    let private fenceRegex = Regex(@"^ {0,3}(```|~~~)", RegexOptions.Compiled)
    let private quoteRegex = Regex(@"^ {0,3}> ?(.*)$", RegexOptions.Compiled)
    let private listItemRegex =
        Regex(@"^(?<indent>[ \t]*)(?:[-*+]|(?<number>\d{1,9}[.)]))[ \t]+(?<text>\S.*)$", RegexOptions.Compiled)

    /// The blocks of a note, each with its inline Markdown
    let parse (content: string) : Block list =
        if String.IsNullOrEmpty content then []
        else
            let lines = (withoutPlaceholders content).Replace("\r\n", "\n").Split('\n')
            let blocks = ResizeArray<Block>()
            let paragraph = ResizeArray<string>()
            let quote = ResizeArray<string>()
            // The list item being read: its depth, number and lines
            let item = ResizeArray<string>()
            let mutable itemDepth = 0
            let mutable itemNumber = None
            // The indentation of the open list items, outermost first: an item indented more
            // than the last one is inside it
            let listIndents = ResizeArray<int>()
            let flush (lines: ResizeArray<string>) (block: Inline list -> Block) =
                let text = String.Join("\n", lines)
                if not (String.IsNullOrWhiteSpace text) then blocks.Add(block (inlines text))
                lines.Clear()
            let flushItem () =
                let depth, number = itemDepth, itemNumber
                flush item (fun inlines -> ListItem (depth, number, inlines))
            let flushAll () =
                flush paragraph Paragraph
                flush quote Quote
                flushItem ()
                listIndents.Clear()
            let mutable index = 0
            while index < lines.Length do
                let line = lines[index]
                let fence = fenceRegex.Match line
                if fence.Success then
                    // A code block runs to its closing fence, or to the end of the note
                    flushAll ()
                    let closing = fence.Groups[1].Value
                    let code = ResizeArray<string>()
                    index <- index + 1
                    while index < lines.Length && not (lines[index].TrimStart().StartsWith closing) do
                        code.Add lines[index]
                        index <- index + 1
                    blocks.Add(CodeBlock (String.Join("\n", code)))
                else
                    let quoted = quoteRegex.Match line
                    let heading = headingRegex.Match line
                    let listItem = listItemRegex.Match line
                    if quoted.Success then
                        flush paragraph Paragraph
                        flushItem ()
                        listIndents.Clear()
                        quote.Add quoted.Groups[1].Value
                    elif heading.Success then
                        flushAll ()
                        blocks.Add(Heading (heading.Groups[1].Length, inlines heading.Groups[2].Value))
                    elif ruleRegex.IsMatch line then
                        flushAll ()
                        blocks.Add Rule
                    elif listItem.Success then
                        flush paragraph Paragraph
                        flush quote Quote
                        flushItem ()
                        let indent = listItem.Groups["indent"].Value.Replace("\t", "    ").Length
                        while listIndents.Count > 0 && listIndents[listIndents.Count - 1] >= indent do
                            listIndents.RemoveAt(listIndents.Count - 1)
                        itemDepth <- listIndents.Count
                        itemNumber <- if listItem.Groups["number"].Success then Some listItem.Groups["number"].Value else None
                        listIndents.Add indent
                        item.Add listItem.Groups["text"].Value
                    elif item.Count > 0 && not (String.IsNullOrWhiteSpace line) && Char.IsWhiteSpace line[0] then
                        // An indented line goes on with the list item above it
                        item.Add(line.Trim())
                    else
                        // A line that is not indented ends the list: in a note it is the next
                        // line of text, not more of the last item. A blank line ends the item.
                        flush quote Quote
                        flushItem ()
                        if not (String.IsNullOrWhiteSpace line) then listIndents.Clear()
                        paragraph.Add line
                index <- index + 1
            flushAll ()
            List.ofSeq blocks

    /// The content parts of a note's blocks, in order: what the note shows of other notes,
    /// profiles and links. Code is left out, and so are links shown as their own text.
    let parts (blocks: Block list) : Content.ContentPart list =
        [ for block in blocks do
            match block with
            | Paragraph inlines
            | Heading (_, inlines)
            | Quote inlines
            | ListItem (_, _, inlines) ->
                for item in inlines do
                    match item with
                    | Part (part, _) -> part
                    | Code _ | Link _ | NostrLink _ -> ()
            | CodeBlock _
            | Rule -> () ]

    /// What the links to NIP-19 codes of a note's blocks name (`NostrLink`), in order
    let linked (blocks: Block list) : Content.ContentPart list =
        [ for block in blocks do
            match block with
            | Paragraph inlines
            | Heading (_, inlines)
            | Quote inlines
            | ListItem (_, _, inlines) ->
                for item in inlines do
                    match item with
                    | NostrLink (_, target, _) -> target
                    | Part _ | Code _ | Link _ -> ()
            | CodeBlock _
            | Rule -> () ]

    /// The tags a note needs for what its Markdown shows (`Content.tagsOf`): its mentions, quoted
    /// notes and hashtags, and a "p" tag for each profile it links to, which tells them as a
    /// mention does. A link to a note cites it and quotes nothing: it gets no "q" tag. Code is
    /// left out.
    let referenceTags (content: string) : Tag list =
        let blocks = parse content
        let linkedProfiles = linked blocks |> List.filter (function Content.MentionPart _ -> true | _ -> false)
        Content.tagsOf (parts blocks @ linkedProfiles)

    /// Adds to a note the tags of what its Markdown shows (see referenceTags), each once
    let withReferenceTags (note: Event.UnsignedEvent) =
        { note with Tags = note.Tags @ referenceTags note.Content |> List.distinct }

    // ---- HTML ----

    // The tags that set their text apart as a block: they leave a line break
    let private blockTags =
        set [ "address"; "article"; "aside"; "blockquote"; "center"; "dd"; "details"; "div"; "dl"; "dt"
              "figcaption"; "figure"; "footer"; "h1"; "h2"; "h3"; "h4"; "h5"; "h6"; "header"; "hr"
              "li"; "main"; "nav"; "ol"; "p"; "pre"; "section"; "summary"; "table"; "tr"; "ul" ]

    // Code is kept as it is. A comment, a script or a style goes whole. A tag goes and its text
    // stays. "<https://...>" is a link, not a tag, and so is text in angle brackets that does not
    // start with a tag's name. A quoted value holds no "<" or ">", so a stray quote does not take
    // the text after it into the tag.
    let private htmlRegex =
        Regex(
            @"(?<code>`[^`\n]+`)"
            + @"|<!--.*?-->"
            + @"|<(?<raw>script|style)\b[^>]*>.*?</\k<raw>\s*>"
            + @"|<(?<closing>/)?(?<name>[A-Za-z][A-Za-z0-9-]*)(?<attributes>(?:\s(?:[^<>""']|""[^""<>]*""|'[^'<>]*')*)?)/?>",
            RegexOptions.Singleline ||| RegexOptions.IgnoreCase ||| RegexOptions.Compiled)

    let private attributeRegex =
        Regex(@"(?<name>[A-Za-z_:][-A-Za-z0-9_:.]*)\s*=\s*(?:""(?<value>[^""]*)""|'(?<value>[^']*)'|(?<value>[^\s""'=<>`]+))", RegexOptions.Compiled)

    /// A picture's tag ("<img src=...>") as Markdown's, when its address is a web address
    let private pictureOf (attributes: string) =
        let values =
            attributeRegex.Matches attributes
            |> Seq.map (fun m -> m.Groups["name"].Value.ToLowerInvariant(), WebUtility.HtmlDecode m.Groups["value"].Value)
            |> Seq.distinctBy fst
            |> Map.ofSeq
        match Map.tryFind "src" values with
        | Some src when Regex.IsMatch(src, @"^https?://[^\s()<>]+$") ->
            let alt = values |> Map.tryFind "alt" |> Option.defaultValue ""
            let alt = Regex.Replace(alt, @"[\[\]\n]", " ")
            $"![{alt}]({src})"
        | _ -> ""

    let private withoutTags (text: string) =
        htmlRegex.Replace(text, fun m ->
            if m.Groups["code"].Success then m.Value
            elif m.Groups["name"].Success then
                let name = m.Groups["name"].Value.ToLowerInvariant()
                if name = "br" || blockTags.Contains name then "\n"
                elif name = "img" && not m.Groups["closing"].Success then pictureOf m.Groups["attributes"].Value
                else ""
            else "")

    /// A text without its HTML, outside code: for what should have none, such as an article
    /// (NIP-23). A tag is left out and its text kept, a line break or a block's tag ("<br>",
    /// "<p>", "</div>"...) leaves a line break, a picture ("<img>") is written as Markdown's,
    /// and comments, scripts and styles are left out whole. Entities stay, read as in any note.
    let withoutHtml (content: string) =
        if String.IsNullOrEmpty content || not (content.Contains '<') then content
        else
            let lines = content.Replace("\r\n", "\n").Split('\n')
            let pieces = ResizeArray<string>()
            let text = ResizeArray<string>()
            let flush () =
                if text.Count > 0 then
                    pieces.Add(withoutTags (String.Join("\n", text)))
                    text.Clear()
            let mutable index = 0
            while index < lines.Length do
                let fence = fenceRegex.Match lines[index]
                if fence.Success then
                    // A code block, as `parse` reads it, runs to its closing fence or to the end
                    flush ()
                    pieces.Add lines[index]
                    let closing = fence.Groups[1].Value
                    index <- index + 1
                    while index < lines.Length && not (lines[index].TrimStart().StartsWith closing) do
                        pieces.Add lines[index]
                        index <- index + 1
                    if index < lines.Length then pieces.Add lines[index]
                else
                    text.Add lines[index]
                index <- index + 1
            flush ()
            String.Join("\n", pieces)
