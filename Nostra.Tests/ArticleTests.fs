module ArticleTests

open System
open Xunit
open FsUnit.Xunit
open Nostra
open Nostra.Markdown

let private text s = Part (Content.TextPart s, plain)
let private image url = Part (Content.ImagePart url, plain)

let private article = {
    Identifier = "do-not-power-it-down"
    Title = Some "Do not power it down"
    Summary = Some "A note on a computer."
    Image = Some "https://example.com/cover.jpg"
    PublishedAt = None }

type ``What an article's tags say``() =

    [<Fact>]
    let ``Its address, title, summary, picture and first publication`` () =
        Article.ofTags [
            Tag ("d", [ "do-not-power-it-down" ])
            Tag ("title", [ " Do not power it down " ])
            Tag ("summary", [ "A note on a computer." ])
            Tag ("image", [ "https://example.com/cover.jpg" ])
            Tag ("published_at", [ "1798248427" ]) ]
        |> should equal { article with PublishedAt = Some (DateTimeOffset.FromUnixTimeSeconds(1798248427L).UtcDateTime) }

    [<Fact>]
    let ``No "d" tag, empty values, a picture that is no web address and a wrong date are none`` () =
        Article.ofTags [
            Tag ("title", [ "" ])
            Tag ("image", [ "cover.jpg" ])
            Tag ("published_at", [ "soon" ]) ]
        |> should equal { Identifier = ""; Title = None; Summary = None; Image = None; PublishedAt = None }

type ``An article's text``() =

    [<Fact>]
    let ``Leaves out its picture and a first heading that reads its title`` () =
        Markdown.parse "# Do Not  Power it **down**\n\n![](https://example.com/cover.jpg)\n\nIt starts here.\n\n![other](https://example.com/b.jpg)"
        |> Article.body article
        |> should equal [ Paragraph [ text "\n\n\nIt starts here.\n\n"; image "https://example.com/b.jpg" ] ]

    [<Fact>]
    let ``A paragraph that showed its picture alone goes with it`` () =
        Markdown.parse "Before.\n\n```\ncode\n```\n![](https://example.com/cover.jpg)\n```\nmore\n```"
        |> Article.body article
        |> should equal [ Paragraph [ text "Before.\n" ]; CodeBlock "code"; CodeBlock "more" ]

    [<Fact>]
    let ``Keeps another heading, and the text around its picture`` () =
        Markdown.parse "# Another title\n\nSee ![](https://example.com/cover.jpg) here."
        |> Article.body article
        |> should equal [ Heading (1, [ text "Another title" ]); Paragraph [ text "\nSee  here." ] ]

    [<Fact>]
    let ``Is its Markdown without HTML`` () =
        Article.text "One<br>two <span>three</span>" |> should equal "One\ntwo three"
