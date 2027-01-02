namespace Nostra.Desktop

open Nostra
open Nostra.Desktop.Infrastructure

/// The compose box's state: the account it writes as, its text, the note it answers, its
/// uploads, the "@name" being typed, its preview and its proof of work; its messages and
/// `update`. Home holds it (`Home.Model.Compose`), `ComposeBox` draws it.
module Compose =
    /// A picture or video pasted in the compose box, dropped on it or chosen, on its way to the
    /// account's media servers
    type Upload = {
        Id: int
        /// What it is: its file's name, or "a picture", and its size
        Label: string
        /// Why it was not uploaded; None while it is uploading
        Failure: string option
    }

    type Model = {
        // The account the compose box writes as: the one it was opened for (a reply, a quote,
        // the "+" button's), or the one picked in it
        Account: AuthorId option
        Text: string
        // What was pasted in the compose box, dropped on it or chosen, and is being uploaded, or
        // could not be
        Uploads: Upload list
        NextUploadId: int
        // Files are dragged over the compose box: it shows they can be dropped
        DraggingFiles: bool
        // The files uploaded for the compose box: the note says what each it links to is (imeta)
        Uploaded: Blossom.BlobDescriptor list
        // The note the compose box answers, when it is writing a reply
        ReplyingTo: FeedEvent option
        // Whether the compose box is shown above the feed, in place of the button that opens it
        Open: bool
        // The height of the compose box's text, which the user can drag
        Height: float
        // The "@name" being typed in the compose box, and the authors listed for it
        Mention: Mentions.State option
        // Whether the compose box shows how the note will look, as it is typed. Kept for the
        // next note.
        Preview: bool
        // The bits of proof of work (NIP-13) of the note being written, when they were changed in
        // the compose box. None: the account's, from Settings > Content.
        ProofOfWork: int option
    }

    type Msg =
        // The "+" button: the compose box opens, to write as the account
        | OpenComposer of AuthorId
        // The compose box is to write as another account
        | ComposeAs of AuthorId
        | ResizeComposer of height: float
        | UpdateComposeText of string
        // Publishes the note or reply and closes the compose box
        | SendNote
        // Clears and closes the compose box
        | CancelCompose
        // Takes a quoted note (or an article quoted by its address) out of the text
        | RemoveQuote of Content.ContentPart
        // Turns the reply back into a note, keeping its text
        | CancelReply
        // A note or reply that could not be published goes back into the compose box, which opens,
        // writing as the account it was to be published as
        | RestoreDraft of AuthorId * string * FeedEvent option * Blossom.BlobDescriptor list * proofOfWork: int option
        // A picture or video pasted in the compose box, dropped on it or chosen in the file dialog,
        // or why it cannot be uploaded, with what it is called then (see ClipboardMedia)
        | MediaAdded of what: string * Result<ClipboardMedia.Media, string>
        // Files are dragged over the compose box (true), or were taken away or dropped (false)
        | FilesDragged of bool
        // The app's answer: what the server that took the file says of it, or why none did
        | MediaUploaded of id: int * Result<Blossom.BlobDescriptor, string>
        // Takes away the message of an upload that failed
        | DismissUpload of int
        // The "@name" at the compose box's caret, being typed; None: the caret is at none
        | MentionTyped of Mentions.Typed option
        // The arrow keys move the author picked in the list by that many places
        | MoveMentionChoice of int
        // Escape closes the list until another "@" is typed
        | DismissMention
        // Shows or hides how the note will look
        | ToggleComposerPreview
        // The bits of proof of work the note being written gets
        | SetComposerProofOfWork of bits: int
        // Stops computing the proof of work of an event, which is then not published
        | CancelMining of id: int

    /// What Home and App do for the compose box
    type ExternalMsg =
        | NoOp
        // With the proof of work the compose box gave it, if it changed it
        | PublishNote of account: AuthorId * string * media: Blossom.BlobDescriptor list * proofOfWork: int option
        | PublishReply of account: AuthorId * parent: FeedEvent * content: string * media: Blossom.BlobDescriptor list * proofOfWork: int option
        // Stops computing the proof of work of an event (see `Mining`)
        | StopMining of id: int
        // A file pasted in the compose box is to be uploaded to the account's media servers
        | UploadMedia of account: AuthorId * id: int * ClipboardMedia.Media
        // The notes the text quotes, for their cards: the feed asks for those it lacks
        | QuotesWanted of Content.ContentPart list
        // The links of the preview, for their cards
        | PreviewsWanted of string list
        | Batch of ExternalMsg list

    let init () = {
        Account = None
        Text = ""
        Uploads = []
        NextUploadId = 0
        DraggingFiles = false
        Uploaded = []
        ReplyingTo = None
        Open = false
        Height = 130.0
        Mention = None
        Preview = false
        ProofOfWork = None
    }

    /// The account the compose box writes as when it opens without a reply or a quote: the one
    /// it wrote as last, while it has its secret key, else the first account that has its key
    let openingAccount (feed: Feed.Model) (model: Model) =
        match model.Account with
        | Some account when Feed.canPublishAs account feed -> Some account
        | _ -> feed.Accounts |> List.tryFind (_.Signing >> Signing.isReady) |> Option.map _.Key

    /// Whether a file pasted in the compose box is still uploading
    let isUploading (model: Model) = model.Uploads |> List.exists (fun upload -> upload.Failure.IsNone)

    /// What a text quotes, each once, in the order it quotes them: notes, and events by their
    /// address (naddr). Read as a note is, as Markdown: a link to a note cites it, and quotes nothing.
    let quotedIn (text: string) =
        Markdown.parts (Markdown.parse text)
        |> List.choose (fun part -> NoteContent.quoteKey part |> Option.map (fun key -> key, part))
        |> List.distinctBy (fst >> System.Convert.ToHexString)
        |> List.map snd

    /// The links of a text that get a preview card and are typed to their end: something
    /// follows them, a space or a new line. A link being typed is not fetched at each letter.
    let private finishedPreviewUrls (text: string) =
        NoteContent.previewUrlsOf text
        |> List.filter (fun url -> System.Text.RegularExpressions.Regex.IsMatch(text, System.Text.RegularExpressions.Regex.Escape url + @"\s"))

    // Whether a text quotes what a reference does: a note by its id, an article by its address
    let private quotesAlready (reference: string) (text: string) =
        let keysOf text = quotedIn text |> List.choose NoteContent.quoteKey |> List.map System.Convert.ToHexString
        let wanted = keysOf reference
        not wanted.IsEmpty && keysOf text |> List.exists (fun key -> List.contains key wanted)

    // A reference to a note in a text (NIP-21), with the blank lines or the spaces before it. Not
    // where a link goes ("[↗](nostr:...)"): the link stays.
    let private noteReference =
        System.Text.RegularExpressions.Regex(@"(?:(?:\r?\n)+|[ \t]+)?(?<!\]\()\bnostr:(?:note|nevent|naddr)1\w+\b", System.Text.RegularExpressions.RegexOptions.Compiled)

    /// The text without its references to what it quotes (`quotedIn`'s part)
    let private withoutQuote (quote: Content.ContentPart) (text: string) =
        let key = NoteContent.quoteKey quote
        noteReference.Replace(text, fun reference ->
            let written = Content.parseContent (reference.Value.Trim())
            match written with
            | [ part ] when key.IsSome && NoteContent.quoteKey part = key -> ""
            | _ -> reference.Value)

    /// The compose box opens to write a reply, as the account the card acts as
    let startReply (account: AuthorId) (parent: FeedEvent) (model: Model) =
        { model with ReplyingTo = Some parent; Open = true; Account = Some account }

    /// The compose box opens to quote a note or an article, as the account the card acts as: its
    /// reference (`Feed.quoteReference`) is added under what was written, unless quoted already,
    /// with an empty line above it to write in: the caret starts there
    let startQuote (account: AuthorId) (reference: string) (model: Model) =
        if quotesAlready reference model.Text then { model with Open = true; Account = Some account }
        else { model with Text = model.Text.TrimEnd() + "\n\n" + reference; Open = true; Account = Some account }

    /// The compose box's message. `canPublishAs` says whether an account has its secret key
    /// here, which signs the note.
    let update (canPublishAs: AuthorId -> bool) (msg: Msg) (model: Model) : Model * ExternalMsg =
        match msg with
        // A note is signed with the account's secret key: the button is disabled without it
        | OpenComposer account when not (canPublishAs account) -> model, NoOp
        | OpenComposer account ->
            { model with Open = true; Account = Some account }, NoOp

        | ComposeAs account -> { model with Account = Some account }, NoOp

        | ResizeComposer height ->
            { model with Height = height }, NoOp

        | UpdateComposeText text ->
            // The notes it quotes that are not loaded are asked for, for their cards, and the
            // preview's link cards, of the links typed to their end
            { model with Text = text },
            Batch [ QuotesWanted (quotedIn text); if model.Preview then PreviewsWanted (finishedPreviewUrls text) ]

        | ToggleComposerPreview ->
            let shown = not model.Preview
            // Opened: its link cards are fetched, the last link's too
            { model with Preview = shown }, (if shown then PreviewsWanted (NoteContent.previewUrlsOf model.Text) else NoOp)

        | RemoveQuote quote ->
            { model with Text = withoutQuote quote model.Text }, NoOp

        | SendNote ->
            // Without the blank lines around it, as a quote leaves above itself
            let text = model.Text.Trim()
            // A file still uploading would be missing from the note
            match model.Account with
            | Some account when text.Length > 0 && not (isUploading model) && canPublishAs account ->
                let media = model.Uploaded |> List.filter (fun file -> text.Contains file.Url)
                let publication =
                    match model.ReplyingTo with
                    | Some parent -> PublishReply (account, parent, text, media, model.ProofOfWork)
                    | None -> PublishNote (account, text, media, model.ProofOfWork)
                { model with
                    Text = ""; ReplyingTo = None; Open = false; Uploads = []; Uploaded = []; Mention = None
                    ProofOfWork = None },
                publication
            | _ -> model, NoOp

        | CancelCompose ->
            // An upload still going on is forgotten: its answer finds no upload to finish
            { model with
                Text = ""; ReplyingTo = None; Open = false; Uploads = []; Uploaded = []; Mention = None
                ProofOfWork = None },
            NoOp

        | CancelReply ->
            { model with ReplyingTo = None }, NoOp

        | RestoreDraft (account, text, replyingTo, media, proofOfWork) ->
            { model with
                Text = text; ReplyingTo = replyingTo; Open = true; Uploaded = media
                ProofOfWork = proofOfWork; Account = Some account },
            NoOp

        | SetComposerProofOfWork bits ->
            { model with ProofOfWork = Some (ProofOfWork.clamp bits) }, NoOp

        | CancelMining id ->
            model, StopMining id

        | MentionTyped None ->
            { model with Mention = None }, NoOp

        | MentionTyped (Some typed) ->
            let mention =
                match model.Mention with
                // The same "@" typed further: the list starts again from the best match, and
                // stays closed if Escape closed it
                | Some mention when mention.Typed.Start = typed.Start ->
                    { mention with Typed = typed; Selected = (if typed.Query = mention.Typed.Query then mention.Selected else 0) }
                | _ -> { Mentions.Typed = typed; Selected = 0; Dismissed = false }
            { model with Mention = Some mention }, NoOp

        | MoveMentionChoice delta ->
            { model with Mention = model.Mention |> Option.map (fun mention -> { mention with Selected = mention.Selected + delta }) }, NoOp

        | DismissMention ->
            { model with Mention = model.Mention |> Option.map (fun mention -> { mention with Dismissed = true }) }, NoOp

        | MediaAdded (what, media) ->
            let id = model.NextUploadId
            // To the media servers of the account it writes as
            let upload, extMsg =
                match media, model.Account with
                | Ok media, Some account -> { Id = id; Label = ClipboardMedia.describe media; Failure = None }, UploadMedia (account, id, media)
                | Ok media, None -> { Id = id; Label = ClipboardMedia.describe media; Failure = Some "There is no account to upload it as." }, NoOp
                | Error reason, _ -> { Id = id; Label = what; Failure = Some reason }, NoOp
            { model with Uploads = model.Uploads @ [ upload ]; NextUploadId = id + 1 }, extMsg

        | FilesDragged dragging ->
            { model with DraggingFiles = dragging }, NoOp

        | MediaUploaded (id, result) ->
            match model.Uploads |> List.tryFind (fun upload -> upload.Id = id), result with
            | None, _ -> model, NoOp
            // Its address goes at the end of the text, on a line of its own
            | Some _, Ok file ->
                let text = model.Text.TrimEnd()
                { model with
                    Text = (if text = "" then file.Url else text + "\n" + file.Url)
                    Uploads = model.Uploads |> List.filter (fun upload -> upload.Id <> id)
                    Uploaded = model.Uploaded @ [ file ] },
                NoOp
            | Some _, Error reason ->
                { model with
                    Uploads = model.Uploads |> List.map (fun upload -> if upload.Id = id then { upload with Failure = Some reason } else upload) },
                NoOp

        | DismissUpload id ->
            { model with Uploads = model.Uploads |> List.filter (fun upload -> upload.Id <> id) }, NoOp
