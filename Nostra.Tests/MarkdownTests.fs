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
    let ``An image with a title is the image alone`` () =
        Markdown.parse "![Havana rooftops](https://example.com/havana.jpg \"Havana rooftops\") and ![](<https://example.com/b.png> 'b')"
        |> should equal [ Paragraph [
            Part (Content.ImagePart "https://example.com/havana.jpg", plain); text " and "
            Part (Content.ImagePart "https://example.com/b.png", plain) ] ]

    [<Fact>]
    let ``An image inside a link is the image`` () =
        Markdown.parse "[![a cat](https://example.com/cat.png)](https://example.com/cats)"
        |> should equal [ Paragraph [ Part (Content.ImagePart "https://example.com/cat.png", plain) ] ]

    [<Fact>]
    let ``A link with a title shows its own text`` () =
        Markdown.parse "[the docs](https://example.com/docs \"Docs\")"
        |> should equal [ Paragraph [ Link ("the docs", "https://example.com/docs", plain) ] ]

    [<Fact>]
    let ``A link's text made bold or italic is drawn so, without its marks`` () =
        Markdown.parse "[*site*](https://a.com) [**bold**](https://b.com) [a *word*](https://c.com)"
        |> should equal [ Paragraph [
            Link ("site", "https://a.com", { plain with Italic = true }); text " "
            Link ("bold", "https://b.com", { plain with Bold = true }); text " "
            Link ("a *word*", "https://c.com", plain) ] ]

    [<Fact>]
    let ``A space written as an entity does not end emphasis`` () =
        Markdown.parse "*More:&#x20;*[*site*](https://a.com) and 1&nbsp;km"
        |> should equal [ Paragraph [
            italic "More: "; Link ("site", "https://a.com", { plain with Italic = true }); text " and 1 km" ] ]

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

type ``Without HTML``() =

    [<Fact>]
    let ``A tag is left out and its text kept`` () =
        Markdown.withoutHtml "a <span id=\"quote-1\">quoted</span> word and <a href=\"https://a.com\">a link</a>"
        |> should equal "a quoted word and a link"

    [<Fact>]
    let ``A line break or a block's tag leaves a line break`` () =
        Markdown.withoutHtml "one<br>two<br/>three<p>four</p>"
        |> should equal "one\ntwo\nthree\nfour\n"

    [<Fact>]
    let ``Comments, scripts and styles are left out whole`` () =
        Markdown.withoutHtml "a<!-- HEADER\nEND -->b<script>alert(1)</script>c<STYLE>p { color: red }</STYLE>d"
        |> should equal "abcd"

    [<Fact>]
    let ``A picture's tag is a picture`` () =
        Markdown.withoutHtml "<img src=\"https://example.com/a.png?x=1&amp;y=2\" alt=\"a [cat]\"/>"
        |> should equal "![a  cat ](https://example.com/a.png?x=1&y=2)"

    [<Fact>]
    let ``Links in angle brackets and text that is no tag stay`` () =
        let text = "<https://example.com> <Dānalinavihāra-nidāna> 1 < 2 > 0 <3"
        Markdown.withoutHtml text |> should equal text

    [<Fact>]
    let ``Code keeps its HTML`` () =
        Markdown.withoutHtml "use `<br>` here<br>\n```html\n<div>\n```\n<b>bold</b>"
        |> should equal "use `<br>` here\n\n```html\n<div>\n```\nbold"

type ``Links to NIP-19 codes``() =

    let nevent = "nevent1qqswdshtyvpxkfelmzrmk9uk35vm0762mmt5pde600ljstswzd275hcpp4mhxue69uhkummn9ekx7mqpr4mhxue69uhkummnw3ez6ur4vgh8wetvd3hhyer9wghxuet5qgsfuv8fgq3cek0ta0rr9qtkm4x3pxqjz22y9u4xcwrj0lrxlfl2jzsrqsqqqqqpx9tsca"
    let noteId = "e6c2eb23026b273fd887bb17968d19b7fb4aded740b73a7bff282e0e1355ea5f"
    let npub = "npub1nccwjspr3nv7h67xx2qhdh2dzzvpyy55gte2dsu8yl7xd7n74y9qydz7mj"
    let authorHex = "9e30e940238cd9ebebc6328176dd4d109812129442f2a6c38727fc66fa7ea90a"

    // An inline in words, as AuthorId and EventId are compared by reference
    let describe (item: Inline) =
        match item with
        | Part (Content.TextPart text, _) -> $"text {text}"
        | NostrLink (label, Content.EventPart (id, _, _), _) -> $"link {label} to note {EventId.toHex id}"
        | NostrLink (label, Content.MentionPart (author, _), _) -> $"link {label} to profile {AuthorId.toHex author}"
        | Part (Content.EventPart (id, _, _), _) -> $"quote {EventId.toHex id}"
        | other -> $"%A{other}"

    let inlines (text: string) =
        match Markdown.parse text with
        | [ Paragraph inlines ] -> inlines |> List.map describe
        | blocks -> [ $"%A{blocks}" ]

    [<Fact>]
    let ``A link to a nostr: reference is a link, not a quote`` () =
        inlines $"Prices rose [↗](nostr:{nevent})."
        |> should equal [ "text Prices rose "; $"link ↗ to note {noteId}"; "text ." ]

    [<Fact>]
    let ``A link to a bare code is a link too`` () =
        inlines $"Prices rose [↗]({nevent})."
        |> should equal [ "text Prices rose "; $"link ↗ to note {noteId}"; "text ." ]

    [<Fact>]
    let ``A link to a profile keeps its label`` () =
        inlines $"Ask [the author](nostr:{npub})"
        |> should equal [ "text Ask "; $"link the author to profile {authorHex}" ]

    [<Fact>]
    let ``A link to a code that names nothing stays text`` () =
        inlines "See [this](nostr:note1zzzz)."
        |> should equal [ "text See [this](nostr:note1zzzz)." ]

    [<Fact>]
    let ``A bare reference is still a quote`` () =
        inlines $"Look nostr:{nevent}"
        |> should equal [ "text Look "; $"quote {noteId}" ]

    [<Fact>]
    let ``A note's parts leave out what its links name`` () =
        Markdown.parse $"Read [↗](nostr:{nevent})" |> Markdown.parts |> List.length |> should equal 1
        Markdown.parse $"Read [↗](nostr:{nevent})" |> Markdown.linked |> List.length |> should equal 1

    [<Fact>]
    let ``A link to a note gets no q tag, a link to a profile a p tag`` () =
        Markdown.referenceTags $"Prices rose [↗](nostr:{nevent}), says [the author](nostr:{npub})."
        |> should equal [ Tag ("p", [ authorHex ]) ]

    [<Fact>]
    let ``A bare reference is tagged as a quote, as before`` () =
        Markdown.referenceTags $"Look nostr:{nevent}"
        |> should equal (Content.referenceTags $"Look nostr:{nevent}")

    [<Fact>]
    let ``Code tags nothing`` () =
        Markdown.referenceTags $"Write `nostr:{npub}` to mention someone"
        |> should be Empty
