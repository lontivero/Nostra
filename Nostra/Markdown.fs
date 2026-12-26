namespace Nostra

open System
open System.Net
open System.Text
open System.Text.RegularExpressions

/// The part of Markdown that notes use. Notes are plain text (NIP-01), but some are written in
/// Markdown, and plain text reads the same either way, so every note is read like this:
/// - blocks: "#" headings, ">" quotes, ``` code blocks, "---" rules, and "-", "*", "+" and "1."
///   list items, nested by their indentation;
/// - inline: **bold**, *italic* (also with "_"), `code`, [links](https://...),
///   ![images](https://...), <https://...>, backslash escapes and HTML entities ("&amp;").
/// The text between them is read by Content, for mentions, hashtags, links and quoted notes.
module Markdown =

    type Emphasis = { Bold: bool; Italic: bool }

    let plain = { Bold = false; Italic = false }

    type Inline =
        /// A part of the content (text, mention, hashtag, link, image or quoted note)
        | Part of Content.ContentPart * Emphasis
        | Code of string
        /// A link shown as its own text
        | Link of label: string * url: string * Emphasis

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

    // What emphasis can neither cut nor style the inside of. Code, links and escapes are read
    // first, so the "_" in a link or the "*" in code is never emphasis.
    let private atomRegex =
        Regex(
            @"`(?<code>[^`\n]+)`"
            + @"|!\[(?<alt>[^\]\n]*)\]\((?<image>https?://[^)\s]+)\)"
            + @"|\[(?<label>[^\]\n]+)\]\((?<link>https?://[^)\s]+)\)"
            + @"|<(?<autolink>https?://[^>\s]+)>"
            + @"|\\(?<escaped>[!-/:-@\[-`{-~])",
            RegexOptions.Compiled)

    // Emphasis is strict, so plain text keeps its asterisks and underscores: it opens before a
    // character that is not a space, closes after one, is never inside a word ("snake_case",
    // "2*3*4") and never crosses a line.
    let private emphasisRegex =
        let around (mark: string) (name: string) =
            let c = Regex.Escape(string mark[0])
            $@"(?<![\p{{L}}\p{{N}}{c}]){Regex.Escape mark}(?![\s{c}])(?<{name}>.+?)(?<![\s{c}]){Regex.Escape mark}(?![\p{{L}}\p{{N}}{c}])"
        Regex(
            String.Join("|", [
                around "***" "both"; around "**" "bold"; around "*" "italic"
                around "___" "both2"; around "__" "bold2"; around "_" "italic2" ]),
            RegexOptions.Compiled)

    // Stands for an atom in the text emphasis is read in. Notes can hold it too (it is the
    // invisible "object replacement character"): it is taken out of them first.
    let private placeholder = '￼'

    let private withoutPlaceholders (text: string) = text.Replace(string placeholder, "")

    // HTML entities ("&amp;", "&#x72;") are read before hashtags, or "&#x72;" has the hashtag "#x72"
    let private decodeEntities (text: string) =
        if text.Contains '&' then withoutPlaceholders (WebUtility.HtmlDecode text) else text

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
            elif m.Groups["image"].Success then
                let url = m.Groups["image"].Value
                // A video in an image's syntax is still a video
                let part = if Content.isVideoUrl url then Content.VideoPart url else Content.ImagePart url
                addAtom (fun emphasis -> Part (part, emphasis))
            elif m.Groups["link"].Success then
                let label, url = decodeEntities m.Groups["label"].Value, m.Groups["link"].Value
                addAtom (fun emphasis -> Link (label, url, emphasis))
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
                            Part (Content.TextPart (current.ToString()), emphasis)
                            current.Clear() |> ignore
                        match next.Value with
                        | atom :: rest ->
                            atom emphasis
                            next.Value <- rest
                        | [] -> ()
                    else
                        current.Append c |> ignore
                if current.Length > 0 then
                    Part (Content.TextPart (current.ToString()), emphasis) ]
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
                    | Code _ | Link _ -> ()
            | CodeBlock _
            | Rule -> () ]
