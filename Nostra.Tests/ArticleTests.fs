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

type ``A new version of an article``() =
    let author = SecretKey.createNewRandom ()
    let someone = SecretKey.getPubKey (SecretKey.createNewRandom ())
    let someoneElse = SecretKey.getPubKey (SecretKey.createNewRandom ())
    let mention (key: AuthorId) = "nostr:" + Shareable.encodeNpub key
    let original =
        { Event.create Kind.Article
            [ Tag ("d", [ "my-article" ])
              Tag ("title", [ "Old title" ])
              Tag ("summary", [ "Old summary" ])
              Tag ("t", [ "bitcoin" ])
              Tag ("imeta", [ "url https://example.com/kept.png"; "m image/png" ])
              Tag ("imeta", [ "url https://example.com/gone.png"; "m image/png" ])
              Tag ("nonce", [ "42"; "8" ])
              Tag ("client", [ "another app" ]) ]
            ""
          with CreatedAt = DateTime.UtcNow.AddDays -3.0 }
        |> fun unsigned ->
            let content = $"Thanks {mention someone}\n\nhttps://example.com/kept.png\nhttps://example.com/gone.png"
            { unsigned with Content = content; Tags = unsigned.Tags @ Markdown.referenceTags content }
        |> Event.sign author
    let valuesOf (name: string) (event: Event.UnsignedEvent) =
        event.Tags |> List.choose (function Tag (key, values) when key = name -> Some values | _ -> None)

    [<Fact>]
    let ``Keeps its "d" tag and its topics, with the new text, title, summary and picture`` () =
        let edited = Article.newVersion original "New text\n\nhttps://example.com/kept.png" " New title " "" "https://example.com/cover.jpg"
        edited.Kind |> should equal Kind.Article
        edited.Content |> should equal "New text\n\nhttps://example.com/kept.png"
        valuesOf "d" edited |> should equal [ [ "my-article" ] ]
        valuesOf "t" edited |> should equal [ [ "bitcoin" ] ]
        valuesOf "title" edited |> should equal [ [ "New title" ] ]
        // A blank one is left out
        valuesOf "summary" edited |> should equal ([]: string list list)
        valuesOf "image" edited |> should equal [ [ "https://example.com/cover.jpg" ] ]
        // In the place the original had it
        edited.Tags |> List.findIndex (function Tag ("title", _) -> true | _ -> false) |> should equal 1
        Article.ofTags edited.Tags |> _.Identifier |> should equal "my-article"

    [<Fact>]
    let ``Says when it was first published, and is dated after the original`` () =
        let edited = Article.newVersion original "New text" "Title" "" ""
        valuesOf "published_at" edited |> should equal [ [ string (Utils.toUnixTime original.CreatedAt) ] ]
        edited.CreatedAt |> should be (greaterThan original.CreatedAt)
        // A date the original gives stays
        let published = { Event.create Kind.Article [ Tag ("d", [ "x" ]); Tag ("published_at", [ "1700000000" ]) ] "text" with CreatedAt = DateTime.UtcNow.AddSeconds 60.0 } |> Event.sign author
        let again = Article.newVersion published "text" "" "" ""
        valuesOf "published_at" again |> should equal [ [ "1700000000" ] ]
        // A clock behind the original's still dates it after
        again.CreatedAt |> should be (greaterThan published.CreatedAt)

    [<Fact>]
    let ``The tags its text gives are those of the new text, and an imeta stays while the text links to its file`` () =
        let edited = Article.newVersion original $"For {mention someoneElse}\n\nhttps://example.com/kept.png" "Title" "" ""
        valuesOf "p" edited |> should equal [ [ AuthorId.toHex someoneElse ] ]
        valuesOf "imeta" edited |> should equal [ [ "url https://example.com/kept.png"; "m image/png" ] ]
        // The original's proof of work is not the new version's; the client tag is set as it is published
        valuesOf "nonce" edited |> should equal ([]: string list list)
