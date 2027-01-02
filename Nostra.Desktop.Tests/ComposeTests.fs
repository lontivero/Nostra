module ComposeTests

open Xunit
open FsUnit.Xunit
open Nostra
open Nostra.Desktop
open Fixtures

let private alice, bob = person (), person ()

/// Alice has her secret key here, Bob has not
let private update = Compose.update (fun account -> hex account = hex alice.Key)

/// What Home and App are asked to do, one message each
let rec private asked (msg: Compose.ExternalMsg) =
    match msg with
    | Compose.Batch msgs -> List.collect asked msgs
    | Compose.NoOp -> []
    | msg -> [ msg ]

/// The compose box open as Alice, with a text typed
let private writing (text: string) =
    Compose.init () |> run update [ Compose.OpenComposer alice.Key; Compose.UpdateComposeText text ]

let private file (url: string) : Blossom.BlobDescriptor =
    { Url = url; Sha256 = ""; Size = None; Type = None; Uploaded = None; Nip94 = [] }

let private picture : ClipboardMedia.Media = { Bytes = [| 1uy |]; ContentType = "image/png"; Name = Some "cat.png" }

[<Fact>]
let ``The compose box opens only for an account whose secret key is here`` () =
    (Compose.init () |> run update [ Compose.OpenComposer bob.Key ]).Open |> should equal false
    let opened = Compose.init () |> run update [ Compose.OpenComposer alice.Key ]
    opened.Open |> should equal true
    opened.Account |> Option.map hex |> should equal (Some (hex alice.Key))

[<Fact>]
let ``Send publishes the text trimmed, with the uploaded files it links, and clears the box`` () =
    let model =
        { writing "  hello https://cdn.example/a.png  " with Uploaded = [ file "https://cdn.example/a.png"; file "https://cdn.example/removed.png" ] }
    let sent, msg = update Compose.SendNote model
    match msg with
    | Compose.PublishNote (account, text, media, proofOfWork) ->
        hex account |> should equal (hex alice.Key)
        text |> should equal "hello https://cdn.example/a.png"
        media |> List.map _.Url |> should equal [ "https://cdn.example/a.png" ]
        proofOfWork |> should equal None
    | other -> failwith $"Expected PublishNote, got {other}"
    (sent.Text, sent.Open, sent.Uploaded) |> should equal ("", false, List.empty<Blossom.BlobDescriptor>)

[<Fact>]
let ``A reply is published as a reply, with the proof of work chosen in the box`` () =
    let parent = note bob 1.0 "a note"
    let model = writing "an answer" |> Compose.startReply alice.Key parent |> run update [ Compose.SetComposerProofOfWork 12 ]
    match update Compose.SendNote model |> snd with
    | Compose.PublishReply (_, replied, text, _, proofOfWork) ->
        (replied.Id, text, proofOfWork) |> should equal (parent.Id, "an answer", Some 12)
    | other -> failwith $"Expected PublishReply, got {other}"

[<Fact>]
let ``Nothing is sent while a file uploads, without text or without the secret key`` () =
    let uploading, _ = update (Compose.MediaAdded ("cat.png", Ok picture)) (writing "a note")
    update Compose.SendNote uploading |> snd |> should equal Compose.NoOp
    update Compose.SendNote (writing "   ") |> snd |> should equal Compose.NoOp
    update Compose.SendNote { writing "a note" with Account = Some bob.Key } |> snd |> should equal Compose.NoOp

[<Fact>]
let ``A file added is uploaded as the account, and its address goes on a line of its own`` () =
    let model, msg = update (Compose.MediaAdded ("cat.png", Ok picture)) (writing "look")
    match msg with
    | Compose.UploadMedia (account, id, _) ->
        hex account |> should equal (hex alice.Key)
        let uploaded = model |> run update [ Compose.MediaUploaded (id, Ok (file "https://cdn.example/cat.png")) ]
        uploaded.Text |> should equal "look\nhttps://cdn.example/cat.png"
        uploaded.Uploads |> should be Empty
        Compose.isUploading uploaded |> should equal false
    | other -> failwith $"Expected UploadMedia, got {other}"

[<Fact>]
let ``A failed upload keeps its reason until dismissed`` () =
    let model, _ = update (Compose.MediaAdded ("cat.png", Ok picture)) (writing "")
    let id = model.Uploads.Head.Id
    let failed = model |> run update [ Compose.MediaUploaded (id, Error "too large") ]
    failed.Uploads |> List.map _.Failure |> should equal [ Some "too large" ]
    (failed |> run update [ Compose.DismissUpload id ]).Uploads |> should be Empty

[<Fact>]
let ``A quote goes under the text once, and taking it out leaves the text`` () =
    let quoted = note bob 1.0 "quoted"
    let reference = "nostr:" + Shareable.encodeNevent (quoted.Id, [], Some quoted.Author, Some quoted.Kind)
    let model = writing "my words" |> Compose.startQuote alice.Key reference
    model.Text |> should equal ("my words\n\n" + reference)
    (model |> Compose.startQuote alice.Key reference).Text |> should equal model.Text
    let removed = model |> run update [ Compose.RemoveQuote (Compose.quotedIn model.Text).Head ]
    removed.Text |> should equal "my words"

[<Fact>]
let ``An article can be reposted and is quoted by its address, under the text once`` () =
    let article = Event.create Kind.Article [ Tag ("d", [ "my-article" ]) ] "# Title" |> signed bob 1.0 |> shown
    let comment = Event.create Kind.Comment [] "a comment" |> signed bob 1.0 |> shown
    Feed.acceptsReposts article |> should equal true
    Feed.acceptsReposts comment |> should equal false
    let reference = Feed.quoteReference (Feed.init ()) article
    match Shareable.decode (reference.Substring "nostr:".Length) with
    | Some (NAddr (kind, author, identifier, _)) -> (kind, hex author, identifier) |> should equal (Kind.Article, hex bob.Key, "my-article")
    | other -> failwith $"not an naddr: {other}"
    let model = writing "my words" |> Compose.startQuote alice.Key reference
    model.Text |> should equal ("my words\n\n" + reference)
    (model |> Compose.startQuote alice.Key reference).Text |> should equal model.Text

[<Fact>]
let ``Typing asks for the quoted notes, and for the preview's links only while it is shown`` () =
    let text = "see https://example.com/page and more"
    let wanted (msgs: Compose.ExternalMsg list) =
        msgs |> List.map (function Compose.QuotesWanted _ -> "quotes" | Compose.PreviewsWanted urls -> $"previews {urls}" | other -> $"{other}")
    update (Compose.UpdateComposeText text) (writing "") |> snd |> asked |> wanted |> should equal [ "quotes" ]
    let previewing = writing "" |> run update [ Compose.ToggleComposerPreview ]
    update (Compose.UpdateComposeText text) previewing |> snd |> asked |> wanted
    |> should equal [ "quotes"; "previews [https://example.com/page]" ]

[<Fact>]
let ``Through Home, a note the text quotes is asked of App with the relay and author its code names, and a mining stopped is too`` () =
    let rec askedOfApp (msg: Home.ExternalMsg) =
        match msg with
        | Home.Batch msgs -> List.collect askedOfApp msgs
        | Home.NoOp -> []
        | msg -> [ msg ]
    let quoted = note bob 1.0 "quoted"
    let relay = "wss://quoted.example.com"
    let reference = "nostr:" + Shareable.encodeNevent (quoted.Id, [ relay ], Some quoted.Author, Some quoted.Kind)
    let home, msg = Home.update (Home.ComposeMsg (Compose.UpdateComposeText reference)) (Home.init ())
    // AuthorId compares by reference
    let named (eventId, relays, author) = EventId.toHex eventId, relays, author |> Option.map AuthorId.toHex
    home.Compose.Text |> should equal reference
    askedOfApp msg
    |> List.choose (function Home.RequestEvents notes -> Some (List.map named notes) | _ -> None)
    |> should equal [ [ EventId.toHex quoted.Id, [ relay ], Some (AuthorId.toHex quoted.Author) ] ]
    Home.update (Home.ComposeMsg (Compose.CancelMining 3)) home |> snd |> should equal (Home.StopMining 3)
