module MarkdownTests

open Xunit
open FsUnit.Xunit
open Nostra
open Nostra.Markdown

let private text s = Part (Content.TextPart s, plain)
let private bold s = Part (Content.TextPart s, { plain with Bold = true })
let private italic s = Part (Content.TextPart s, { plain with Italic = true })

type ``Plain text``() =

    [<Fact>]
    let ``A note without Markdown is one paragraph with its text`` () =
        Markdown.parse "Hello world.\n\nSecond line, with 2 * 3 = 6 and a_b_c."
        |> should equal [ Paragraph [ text "Hello world.\n\nSecond line, with 2 * 3 = 6 and a_b_c." ] ]

    [<Fact>]
    let ``Asterisks and underscores inside words are not emphasis`` () =
        Markdown.parse "snake_case_name and 2*3*4 and file_name.txt"
        |> should equal [ Paragraph [ text "snake_case_name and 2*3*4 and file_name.txt" ] ]

    [<Fact>]
    let ``Marks next to spaces are not emphasis`` () =
        Markdown.parse "a * b * c and a _ b _ c"
        |> should equal [ Paragraph [ text "a * b * c and a _ b _ c" ] ]

    [<Fact>]
    let ``Emphasis does not cross lines`` () =
        Markdown.parse "*one\ntwo*"
        |> should equal [ Paragraph [ text "*one\ntwo*" ] ]

    [<Fact>]
    let ``A hashtag at the start of a line is not a heading`` () =
        Markdown.parse "#nostr is great"
        |> should equal [ Paragraph [ Part (Content.HashtagPart "nostr", plain); text " is great" ] ]

    [<Fact>]
    let ``Underscores in a link are not emphasis`` () =
        Markdown.parse "see https://example.com/a_b_c_d here"
        |> should equal [ Paragraph [ text "see "; Part (Content.UrlPart "https://example.com/a_b_c_d", plain); text " here" ] ]

type ``Inline Markdown``() =

    [<Fact>]
    let ``Bold and italic`` () =
        Markdown.parse "a **bold** and *italic* and __b__ and _i_ word"
        |> should equal [ Paragraph [
            text "a "; bold "bold"; text " and "; italic "italic"; text " and "; bold "b"; text " and "; italic "i"; text " word" ] ]

    [<Fact>]
    let ``Italic inside bold, and both at once`` () =
        Markdown.parse "**bold *both* bold** ***all***"
        |> should equal [ Paragraph [
            bold "bold "; Part (Content.TextPart "both", { Bold = true; Italic = true }); bold " bold"; text " "
            Part (Content.TextPart "all", { Bold = true; Italic = true }) ] ]

    [<Fact>]
    let ``Code is kept as it is`` () =
        Markdown.parse "run `rm *.tmp_files*` now"
        |> should equal [ Paragraph [ text "run "; Code "rm *.tmp_files*"; text " now" ] ]

    [<Fact>]
    let ``A link shows its own text`` () =
        Markdown.parse "live in [Awesome Marmot](https://marmot.build/awesome/)."
        |> should equal [ Paragraph [ text "live in "; Link ("Awesome Marmot", "https://marmot.build/awesome/", plain); text "." ] ]

    [<Fact>]
    let ``An image is an image`` () =
        Markdown.parse "![a cat](https://example.com/cat)"
        |> should equal [ Paragraph [ Part (Content.ImagePart "https://example.com/cat", plain) ] ]

    [<Fact>]
    let ``A video in an image's syntax is a video`` () =
        Markdown.parse "![a cat](https://example.com/cat.mp4)"
        |> should equal [ Paragraph [ Part (Content.VideoPart "https://example.com/cat.mp4", plain) ] ]

    [<Fact>]
    let ``A link in angle brackets is a link`` () =
        Markdown.parse "<https://example.com>"
        |> should equal [ Paragraph [ Part (Content.UrlPart "https://example.com", plain) ] ]

    [<Fact>]
    let ``Escaped marks are text`` () =
        Markdown.parse @"\*not italic\* and \[\[alloc] init]"
        |> should equal [ Paragraph [ text "*not italic* and [[alloc] init]" ] ]

    [<Fact>]
    let ``A hashtag can be bold`` () =
        Markdown.parse "**#bitcoin**"
        |> should equal [ Paragraph [ Part (Content.HashtagPart "bitcoin", { plain with Bold = true }) ] ]

type ``Blocks``() =

    [<Fact>]
    let ``Headings`` () =
        Markdown.parse "# Title\n### Smaller ###\ntext"
        |> should equal [ Heading (1, [ text "Title" ]); Heading (3, [ text "Smaller" ]); Paragraph [ text "text" ] ]

    [<Fact>]
    let ``Quotes`` () =
        Markdown.parse "Someone said:\n> first\n> second\nand then"
        |> should equal [ Paragraph [ text "Someone said:" ]; Quote [ text "first\nsecond" ]; Paragraph [ text "and then" ] ]

    [<Fact>]
    let ``Code blocks keep their text`` () =
        Markdown.parse "Code:\n```fsharp\nlet x = *y*\n\n# not a heading\n```\nafter"
        |> should equal [ Paragraph [ text "Code:" ]; CodeBlock "let x = *y*\n\n# not a heading"; Paragraph [ text "after" ] ]

    [<Fact>]
    let ``A code block without its closing fence runs to the end`` () =
        Markdown.parse "```\ncode"
        |> should equal [ CodeBlock "code" ]

    [<Fact>]
    let ``Rules`` () =
        Markdown.parse "above\n---\nbelow\n* * *"
        |> should equal [ Paragraph [ text "above" ]; Rule; Paragraph [ text "below" ]; Rule ]

    [<Fact>]
    let ``List items`` () =
        Markdown.parse "Highlights:\n- one\n* **two**\n+ three\n1. four\n-5 degrees"
        |> should equal [
            Paragraph [ text "Highlights:" ]
            ListItem (0, None, [ text "one" ])
            ListItem (0, None, [ bold "two" ])
            ListItem (0, None, [ text "three" ])
            ListItem (0, Some "1.", [ text "four" ])
            Paragraph [ text "-5 degrees" ] ]

    [<Fact>]
    let ``Indented list items are inside the item above them`` () =
        Markdown.parse "* top\n  * inner\n  * inner 2\n      * deeper\n* top 2"
        |> should equal [
            ListItem (0, None, [ text "top" ])
            ListItem (1, None, [ text "inner" ])
            ListItem (1, None, [ text "inner 2" ])
            ListItem (2, None, [ text "deeper" ])
            ListItem (0, None, [ text "top 2" ]) ]

    [<Fact>]
    let ``An indented line goes on with its list item, a line that is not indented ends the list`` () =
        Markdown.parse "- item\n  goes on\nThanks!"
        |> should equal [ ListItem (0, None, [ text "item\ngoes on" ]); Paragraph [ text "Thanks!" ] ]

    [<Fact>]
    let ``A blank line between list items keeps them in their list`` () =
        Markdown.parse "- a\n\n  - b"
        |> should equal [ ListItem (0, None, [ text "a" ]); ListItem (1, None, [ text "b" ]) ]

    [<Fact>]
    let ``HTML entities are read before hashtags`` () =
        Markdown.parse "@monerosta&#x72; &amp; AT&T"
        |> should equal [ Paragraph [ text "@monerostar & AT&T" ] ]

    [<Fact>]
    let ``The invisible object replacement character is left out`` () =
        Markdown.parse "￼* item"
        |> should equal [ ListItem (0, None, [ text "item" ]) ]

    [<Fact>]
    let ``Line endings with carriage returns`` () =
        Markdown.parse "# Title\r\ntext\r\nmore"
        |> should equal [ Heading (1, [ text "Title" ]); Paragraph [ text "text\nmore" ] ]

type ``Content parts``() =

    [<Fact>]
    let ``Links shown as text and code are not parts`` () =
        Markdown.parse "[site](https://a.com) `https://b.com` https://c.com #tag"
        |> Markdown.parts
        |> should equal [ Content.TextPart " "; Content.TextPart " "; Content.UrlPart "https://c.com"; Content.TextPart " "; Content.HashtagPart "tag" ]
