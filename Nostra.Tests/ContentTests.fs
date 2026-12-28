module ContentTests

open Xunit
open Xunit.Abstractions
open FsUnit.Xunit
open Nostra

type ``Nip27 Mentions``(output:ITestOutputHelper) =

    [<Fact>]
    let ``Parse npub reference`` () =
        "Hello nostr:npub1nccwjspr3nv7h67xx2qhdh2dzzvpyy55gte2dsu8yl7xd7n74y9qydz7mj !"
        |> Content.extractReferences
        |> should equal  [Tag ("p", ["9e30e940238cd9ebebc6328176dd4d109812129442f2a6c38727fc66fa7ea90a"])]

    [<Fact>]
    let ``Parse multiple npub references`` () =
        "Hello nostr:npub1nccwjspr3nv7h67xx2qhdh2dzzvpyy55gte2dsu8yl7xd7n74y9qydz7mj and nostr:npub14zln9kg0yx7qdn2kx8p2z9zdrz3ujfhyx6adeepmjsl98gjlfj5sr6fcn4!"
        |> Content.extractReferences
        |> should equal [
            Tag ("p", ["9e30e940238cd9ebebc6328176dd4d109812129442f2a6c38727fc66fa7ea90a"])
            Tag ("p", ["a8bf32d90f21bc06cd5631c2a1144d18a3c926e436badce43b943e53a25f4ca9"])
        ]

module private Parts =
    // A part in words, as AuthorId and EventId are compared by reference
    let describe (part: Content.ContentPart) =
        match part with
        | Content.TextPart text -> $"text {text}"
        | Content.MentionPart (author, relays) -> $"""mention {AuthorId.toHex author} {String.concat "," relays}"""
        | Content.EventPart (id, relays, author) ->
            $"""note {EventId.toHex id} {String.concat "," relays} {author |> Option.map AuthorId.toHex |> Option.defaultValue "-"}"""
        | Content.UrlPart url -> $"link {url}"
        | Content.AddressPart (kind, author, identifier, relays) ->
            $"""address {int kind}:{AuthorId.toHex author}:{identifier} {String.concat "," relays}"""
        | other -> $"%A{other}"

    let of' (content: string) = Content.parseContent content |> List.map describe

type ``Bare NIP-19 codes``(output:ITestOutputHelper) =

    [<Fact>]
    let ``A bare npub is a mention, as with nostr: before it`` () =
        Parts.of' "Hello npub1nccwjspr3nv7h67xx2qhdh2dzzvpyy55gte2dsu8yl7xd7n74y9qydz7mj !"
        |> should equal [
            "text Hello "
            "mention 9e30e940238cd9ebebc6328176dd4d109812129442f2a6c38727fc66fa7ea90a "
            "text  !" ]

    [<Fact>]
    let ``A bare nevent is a quoted note, with its relays and author`` () =
        Parts.of' "did you see this: nevent1qqswdshtyvpxkfelmzrmk9uk35vm0762mmt5pde600ljstswzd275hcpp4mhxue69uhkummn9ekx7mqpr4mhxue69uhkummnw3ez6ur4vgh8wetvd3hhyer9wghxuet5qgsfuv8fgq3cek0ta0rr9qtkm4x3pxqjz22y9u4xcwrj0lrxlfl2jzsrqsqqqqqpx9tsca"
        |> should equal [
            "text did you see this: "
            "note e6c2eb23026b273fd887bb17968d19b7fb4aded740b73a7bff282e0e1355ea5f wss://nos.lol,wss://nostr-pub.wellorder.net 9e30e940238cd9ebebc6328176dd4d109812129442f2a6c38727fc66fa7ea90a" ]

    [<Fact>]
    let ``An naddr is an event quoted by its address, with or without nostr: before it`` () =
        let author = AuthorId.parse "9e30e940238cd9ebebc6328176dd4d109812129442f2a6c38727fc66fa7ea90a" |> Result.toOption |> Option.get
        let naddr = Shareable.encodeNaddr (Kind.Article, author, "my-article", [ "wss://relay.example.com" ])
        let quoted = "address 30023:9e30e940238cd9ebebc6328176dd4d109812129442f2a6c38727fc66fa7ea90a:my-article wss://relay.example.com"
        Parts.of' $"Read nostr:{naddr} and {naddr}"
        |> should equal [ "text Read "; quoted; "text  and "; quoted ]

    [<Fact>]
    let ``A code in a link stays part of the link`` () =
        Parts.of' "See https://njump.me/npub1nccwjspr3nv7h67xx2qhdh2dzzvpyy55gte2dsu8yl7xd7n74y9qydz7mj."
        |> should equal [
            "text See "
            "link https://njump.me/npub1nccwjspr3nv7h67xx2qhdh2dzzvpyy55gte2dsu8yl7xd7n74y9qydz7mj"
            "text ." ]

    [<Fact>]
    let ``Words that only look like a code stay text`` () =
        Parts.of' "a note1 here, a note1xyz there, and denote1abc"
        |> should equal [ "text a note1 here, a "; "text note1xyz"; "text  there, and denote1abc" ]

    [<Fact>]
    let ``A bare npub gives the note a p tag`` () =
        "Hello npub1nccwjspr3nv7h67xx2qhdh2dzzvpyy55gte2dsu8yl7xd7n74y9qydz7mj"
        |> Content.referenceTags
        |> should equal [ Tag ("p", [ "9e30e940238cd9ebebc6328176dd4d109812129442f2a6c38727fc66fa7ea90a" ]) ]

type ``Simple references``(output:ITestOutputHelper) =

    [<Fact>]
    let ``Parse hashtag reference`` () =
        "Hello #nostr world"
        |> Content.extractReferences
        |> should equal  [Tag ("t", ["nostr"])]

    [<Fact>]
    let ``Parse web reference reference`` () =
        "My repo https://github.com/lontivero/Nostra"
        |> Content.extractReferences
        |> should equal  [Tag ("r", ["https://github.com/lontivero/Nostra"])]

    [<Fact>]
    let ``A link keeps its final slash`` () =
        "Look https://example.com/\nand https://github.com/lontivero/Nostra/ too"
        |> Content.parseContent
        |> should equal [
            Content.TextPart "Look "
            Content.UrlPart "https://example.com/"
            Content.TextPart "\nand "
            Content.UrlPart "https://github.com/lontivero/Nostra/"
            Content.TextPart " too" ]

    [<Fact>]
    let ``A link leaves out the punctuation after it`` () =
        "See https://example.com/page. Or (https://example.com/a?b=c), or https://example.com/!"
        |> Content.parseContent
        |> List.choose (function Content.UrlPart url -> Some url | _ -> None)
        |> should equal [ "https://example.com/page"; "https://example.com/a?b=c"; "https://example.com/" ]

    [<Fact>]
    let ``A link to a video file is a video`` () =
        "Watch https://example.com/clip.mp4 and https://example.com/a/b.WebM?token=1 now"
        |> Content.parseContent
        |> should equal [
            Content.TextPart "Watch "
            Content.VideoPart "https://example.com/clip.mp4"
            Content.TextPart " and "
            Content.VideoPart "https://example.com/a/b.WebM?token=1"
            Content.TextPart " now" ]

    [<Fact>]
    let ``A note's imeta tags describe its files by their URL`` () =
        let media =
            Content.mediaOf [
                Tag ("imeta", [ "url https://a.com/v.mp4"; "m video/mp4"; "image https://a.com/v.jpg"; "dim 1280x720" ])
                Tag ("imeta", [ "url https://a.com/w.mp4"; "thumb https://a.com/w.jpg"; "thumb https://a.com/w2.jpg" ])
                Tag ("imeta", [ "url https://a.com/v.mp4"; "image https://a.com/other.jpg" ])
                Tag ("imeta", [ "m image/png"; "image https://a.com/x.jpg" ])
                Tag ("e", [ "abc" ]) ]
        media |> Map.keys |> List.ofSeq |> should equal [ "https://a.com/v.mp4"; "https://a.com/w.mp4" ]
        media["https://a.com/v.mp4"]["m"] |> should equal "video/mp4"
        media |> Map.map (fun _ fields -> Content.previewOf fields) |> Map.toList
        |> should equal [ "https://a.com/v.mp4", Some "https://a.com/v.jpg"; "https://a.com/w.mp4", Some "https://a.com/w.jpg" ]

    [<Fact>]
    let ``A preview that is not a web address is none`` () =
        Content.previewOf (Map.ofList [ "url", "https://a.com/v.mp4"; "image", "javascript:alert(1)" ])
        |> should equal None

    [<Fact>]
    let ``A link that only mentions a video extension is a link`` () =
        "https://example.com/clip.mp4/page https://example.com/?file=clip.mp4"
        |> Content.parseContent
        |> List.choose (function Content.UrlPart url -> Some url | _ -> None)
        |> should equal [ "https://example.com/clip.mp4/page"; "https://example.com/?file=clip.mp4" ]

type ``Composed references``(output:ITestOutputHelper) =

    [<Fact>]
    let ``Parse all kind of references/mentions`` () =
        "hello #nostr look at my repo https://github.com/lontivero/Nostra nostr:nevent1qqswdshtyvpxkfelmzrmk9uk35vm0762mmt5pde600ljstswzd275hcpp4mhxue69uhkummn9ekx7mqpr4mhxue69uhkummnw3ez6ur4vgh8wetvd3hhyer9wghxuet5qgsfuv8fgq3cek0ta0rr9qtkm4x3pxqjz22y9u4xcwrj0lrxlfl2jzsrqsqqqqqpx9tsca"
        |> Content.extractReferences
        |> should equal [
           Tag ("t", ["nostr"])
           Tag ("r", ["https://github.com/lontivero/Nostra"])
           Tag ("e", ["e6c2eb23026b273fd887bb17968d19b7fb4aded740b73a7bff282e0e1355ea5f"; "wss://nos.lol"; "wss://nostr-pub.wellorder.net"])]
module private Notes =
    let sign (secret: SecretKey) (note: Event.UnsignedEvent) = Event.sign secret note

    let note (content: string) =
        Event.createNote content |> sign (SecretKey.createNewRandom ())

    let hexOf (author: AuthorId) = AuthorId.toHex author

    let eventTags (event: Event) =
        event.Tags |> List.filter (fun (Tag (key, _)) -> key = "e")

    let authorTags (event: Event) =
        event.Tags |> List.choose (function Tag ("p", [ pubkey ]) -> Some pubkey | _ -> None)

open Notes

type ``Reference tags``(output:ITestOutputHelper) =

    [<Fact>]
    let ``A mentioned profile becomes a p tag`` () =
        "Hello nostr:npub1nccwjspr3nv7h67xx2qhdh2dzzvpyy55gte2dsu8yl7xd7n74y9qydz7mj !"
        |> Content.referenceTags
        |> should equal [Tag ("p", ["9e30e940238cd9ebebc6328176dd4d109812129442f2a6c38727fc66fa7ea90a"])]

    [<Fact>]
    let ``Hashtags become lowercase t tags, each once`` () =
        "#Nostr is #nostr"
        |> Content.referenceTags
        |> should equal [Tag ("t", ["nostr"])]

    [<Fact>]
    let ``A quoted note becomes a q tag`` () =
        let quoted = note "quoted"
        $"Look: nostr:{Shareable.encodeNote quoted.Id}"
        |> Content.referenceTags
        |> should equal [Tag ("q", [EventId.toHex quoted.Id])]

    [<Fact>]
    let ``A quoted nevent keeps its relay and tags its author`` () =
        let quoted = note "quoted"
        let nevent = Shareable.encodeNevent (quoted.Id, ["wss://relay.example.com"], Some quoted.PubKey, Some Kind.Text)
        $"Look: nostr:{nevent}"
        |> Content.referenceTags
        |> should equal [
            Tag ("q", [EventId.toHex quoted.Id; "wss://relay.example.com"; hexOf quoted.PubKey])
            Tag ("p", [hexOf quoted.PubKey]) ]

    [<Fact>]
    let ``An naddr becomes a q tag of its address, with its relay, and tags its author`` () =
        let author = (note "by the author").PubKey
        let naddr = Shareable.encodeNaddr (Kind.Article, author, "my-article", [ "wss://relay.example.com"; "wss://other.example.com" ])
        $"Read this: nostr:{naddr}"
        |> Content.referenceTags
        |> should equal [
            Tag ("q", [ $"30023:{hexOf author}:my-article"; "wss://relay.example.com" ])
            Tag ("p", [ hexOf author ]) ]

    [<Fact>]
    let ``Links and plain text add no tags`` () =
        "see https://example.com/page and https://example.com/a.png"
        |> Content.referenceTags
        |> should be Empty

type ``Replies (NIP-10)``(output:ITestOutputHelper) =

    [<Fact>]
    let ``A reply to a root note marks it as root and tags its author`` () =
        let root = note "root"
        let replier = SecretKey.createNewRandom ()

        let reply = Event.createReplyEvent root "wss://relay.example.com" "hi" |> sign replier

        reply.Kind |> should equal Kind.Text
        eventTags reply |> should equal [
            Tag ("e", [EventId.toHex root.Id; "wss://relay.example.com"; "root"; hexOf root.PubKey]) ]
        authorTags reply |> should equal [hexOf root.PubKey]

    [<Fact>]
    let ``A reply to a reply keeps the thread's root and marks its parent as reply`` () =
        let root = note "root"
        let parent = Event.createReplyEvent root "wss://root.example.com" "first" |> sign (SecretKey.createNewRandom ())

        let reply = Event.createReplyEvent parent "" "second" |> sign (SecretKey.createNewRandom ())

        eventTags reply |> should equal [
            Tag ("e", [EventId.toHex root.Id; "wss://root.example.com"; "root"; hexOf root.PubKey])
            Tag ("e", [EventId.toHex parent.Id; ""; "reply"; hexOf parent.PubKey]) ]
        authorTags reply |> should equal [hexOf parent.PubKey; hexOf root.PubKey]

    [<Fact>]
    let ``The first e tag of a parent without markers is the root`` () =
        let root = note "root"
        let other = note "other"
        let parent =
            Event.create Kind.Text [Tag.eventRefTag root.Id; Tag.eventRefTag other.Id] "old style reply"
            |> sign (SecretKey.createNewRandom ())

        let reply = Event.createReplyEvent parent "" "new style reply" |> sign (SecretKey.createNewRandom ())

        eventTags reply |> should equal [
            Tag ("e", [EventId.toHex root.Id; ""; "root"])
            Tag ("e", [EventId.toHex parent.Id; ""; "reply"; hexOf parent.PubKey]) ]

    [<Fact>]
    let ``Mentions in a reply are added to its tags once`` () =
        let root = note "root"
        let content = $"hi nostr:{Shareable.encodeNpub root.PubKey} #Thread"

        let reply =
            Event.createReplyEvent root "" content
            |> Content.withReferenceTags
            |> sign (SecretKey.createNewRandom ())

        authorTags reply |> should equal [hexOf root.PubKey]
        reply.Tags |> should contain (Tag ("t", ["thread"]))

type ``Reposts (NIP-18)``(output:ITestOutputHelper) =

    [<Fact>]
    let ``A repost names the note and its author and carries the note`` () =
        let original = note "worth sharing"

        let repost = Event.createRepost original "wss://relay.example.com" |> sign (SecretKey.createNewRandom ())

        repost.Kind |> should equal Kind.Repost
        repost.Tags |> should equal [
            Tag ("e", [EventId.toHex original.Id; "wss://relay.example.com"])
            Tag ("p", [hexOf original.PubKey]) ]
        Thoth.Json.Net.Decode.fromString Event.Decode.event repost.Content
        |> Result.map (_.Id >> EventId.toHex)
        |> should equal (Ok (EventId.toHex original.Id) : Result<string, string>)

type ``Custom emoji (NIP-30)``(output:ITestOutputHelper) =

    // The example of NIP-30's kind 1
    let gleasonator = [
        Tag ("emoji", ["ablobcatrainbow"; "https://gleasonator.com/emoji/blobcat/ablobcatrainbow.png"; "30030:79c2cae114ea28a981e7559b4fe7854a473521a8d22a66bbab9fa248eb820ff6:blobcats"])
        Tag ("emoji", ["disputed"; "https://gleasonator.com/emoji/Fun/disputed.png"])
        Tag ("emoji", ["gleasonator"; "https://gleasonator.com/emoji/Gleasonator/gleasonator.png"]) ]

    [<Fact>]
    let ``The emoji tags give each shortcode its picture`` () =
        CustomEmoji.ofTags (Tag ("p", ["79c2cae114ea28a981e7559b4fe7854a473521a8d22a66bbab9fa248eb820ff6"]) :: gleasonator)
        |> Map.toList
        |> should equal [
            "ablobcatrainbow", "https://gleasonator.com/emoji/blobcat/ablobcatrainbow.png"
            "disputed", "https://gleasonator.com/emoji/Fun/disputed.png"
            "gleasonator", "https://gleasonator.com/emoji/Gleasonator/gleasonator.png" ]

    [<Fact>]
    let ``A tag that is not a shortcode with a web address is left out, and the first of two is kept`` () =
        CustomEmoji.ofTags [
            Tag ("emoji", ["has space"; "https://example.com/a.png"])
            Tag ("emoji", ["colon:"; "https://example.com/b.png"])
            Tag ("emoji", ["script"; "javascript:alert(1)"])
            Tag ("emoji", ["alone"])
            Tag ("emoji", ["blob-cat_2"; "https://example.com/first.png"])
            Tag ("emoji", ["blob-cat_2"; "https://example.com/second.png"]) ]
        |> Map.toList
        |> should equal [ "blob-cat_2", "https://example.com/first.png" ]

    [<Fact>]
    let ``A text is cut where it writes an emoji its tags give`` () =
        "Hello :gleasonator: 😂 :ablobcatrainbow: :disputed: yolo"
        |> CustomEmoji.split (CustomEmoji.ofTags gleasonator)
        |> should equal [
            CustomEmoji.Text "Hello "
            CustomEmoji.Emoji ("gleasonator", "https://gleasonator.com/emoji/Gleasonator/gleasonator.png")
            CustomEmoji.Text " 😂 "
            CustomEmoji.Emoji ("ablobcatrainbow", "https://gleasonator.com/emoji/blobcat/ablobcatrainbow.png")
            CustomEmoji.Text " "
            CustomEmoji.Emoji ("disputed", "https://gleasonator.com/emoji/Fun/disputed.png")
            CustomEmoji.Text " yolo" ]

    [<Fact>]
    let ``Other text between colons stays text`` () =
        let emoji = Map.ofList [ "cat", "https://example.com/cat.png" ]
        CustomEmoji.split emoji "at 10:30:45, :dog: and a:b:cat::cat:"
        |> should equal [
            CustomEmoji.Text "at 10:30:45, :dog: and a:b"
            CustomEmoji.Emoji ("cat", "https://example.com/cat.png")
            CustomEmoji.Emoji ("cat", "https://example.com/cat.png") ]

    [<Fact>]
    let ``Without emoji a text is one piece`` () =
        CustomEmoji.split Map.empty "a :cat: here" |> should equal [ CustomEmoji.Text "a :cat: here" ]
        CustomEmoji.split (Map.ofList [ "cat", "https://example.com/cat.png" ]) "" |> should be Empty

    [<Fact>]
    let ``A reaction reacts with a custom emoji when its content is one of its shortcodes alone`` () =
        let tags = [ Tag ("emoji", ["dezh"; "https://example.com/dezh.png"]) ]
        CustomEmoji.ofReaction ":dezh:" tags |> should equal (Some ("dezh", "https://example.com/dezh.png"))
        CustomEmoji.ofReaction " :dezh: " tags |> should equal (Some ("dezh", "https://example.com/dezh.png"))
        CustomEmoji.ofReaction ":other:" tags |> should equal (None: (string * string) option)
        CustomEmoji.ofReaction "+" tags |> should equal (None: (string * string) option)
        CustomEmoji.ofReaction "::" tags |> should equal (None: (string * string) option)
        CustomEmoji.ofReaction ":dezh: :dezh:" tags |> should equal (None: (string * string) option)
