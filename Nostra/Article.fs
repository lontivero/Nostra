namespace Nostra

open System

/// Long-form content (NIP-23): an article, kind 30023, written in Markdown. Its tags give its
/// title, a summary, a picture and when it was first published: its created_at is when it was
/// last changed. It is addressable: a newer version with the same "d" tag replaces it.
type Article = {
    /// Its "d" tag, which with its author names it in all its versions ("" without one)
    Identifier: string
    Title: string option
    Summary: string option
    /// The address of its picture, an http or https one
    Image: string option
    PublishedAt: DateTime option
}

[<RequireQualifiedAccess>]
module Article =

    /// What an article's tags say of it. An empty value is none.
    let ofTags (tags: Tag list) : Article =
        let first (name: string) =
            tags
            |> List.tryPick (function
                | Tag (key, value :: _) when key = name && not (String.IsNullOrWhiteSpace value) -> Some (value.Trim())
                | _ -> None)
        { Identifier =
            tags |> List.tryPick (function Tag ("d", value :: _) -> Some value | _ -> None) |> Option.defaultValue ""
          Title = first "title"
          Summary = first "summary"
          Image = first "image" |> Option.filter (fun url -> url.StartsWith "https://" || url.StartsWith "http://")
          PublishedAt =
            first "published_at"
            |> Option.bind (fun text ->
                match Int64.TryParse text with
                | true, seconds when seconds > 0L && seconds < 253402300800L -> Some (Utils.fromUnixTime seconds)
                | _ -> None) }

    /// The text an article shows: its Markdown without HTML, which NIP-23 does not allow
    let text (content: string) = Markdown.withoutHtml content

    let private words (text: string) =
        String.Join(" ", text.Split((null: char[]), StringSplitOptions.RemoveEmptyEntries)).ToLowerInvariant()

    // What a heading reads, without its emphasis
    let private headingText (inlines: Markdown.Inline list) =
        inlines
        |> List.map (function
            | Markdown.Part (Content.TextPart text, _) -> text
            | Markdown.Part (Content.HashtagPart hashtag, _) -> "#" + hashtag
            | Markdown.Code code -> code
            | Markdown.Link (label, _, _)
            | Markdown.NostrLink (label, _, _) -> label
            | Markdown.Part _ -> "")
        |> String.concat ""

    /// The blocks of an article's text without what is shown above them already: its picture,
    /// and a first heading that reads its title. Some clients write both in the text too.
    let body (article: Article) (blocks: Markdown.Block list) : Markdown.Block list =
        let blocks =
            match article.Image with
            | None -> blocks
            | Some image ->
                let isImage = function
                    | Markdown.Part (Content.ImagePart url, _) -> url = image
                    | _ -> false
                let isBlank = function
                    | Markdown.Part (Content.TextPart text, _) -> String.IsNullOrWhiteSpace text
                    | _ -> false
                // The text on both sides of the picture is joined again, as the parser joins it
                let rec joined (inlines: Markdown.Inline list) =
                    match inlines with
                    | Markdown.Part (Content.TextPart a, x) :: Markdown.Part (Content.TextPart b, y) :: rest when x = y ->
                        joined (Markdown.Part (Content.TextPart (a + b), x) :: rest)
                    | item :: rest -> item :: joined rest
                    | [] -> []
                // A block that showed the picture alone goes with it
                let without (inlines: Markdown.Inline list) =
                    let left = inlines |> List.filter (isImage >> not)
                    if left.Length = inlines.Length then Some inlines
                    elif List.forall isBlank left then None
                    else Some (joined left)
                blocks
                |> List.choose (function
                    | Markdown.Paragraph inlines -> without inlines |> Option.map Markdown.Paragraph
                    | Markdown.Heading (level, inlines) -> without inlines |> Option.map (fun inlines -> Markdown.Heading (level, inlines))
                    | Markdown.Quote inlines -> without inlines |> Option.map Markdown.Quote
                    | Markdown.ListItem (depth, number, inlines) ->
                        without inlines |> Option.map (fun inlines -> Markdown.ListItem (depth, number, inlines))
                    | block -> Some block)
        match blocks, article.Title with
        | Markdown.Heading (_, inlines) :: rest, Some title when words (headingText inlines) = words title -> rest
        | _ -> blocks
