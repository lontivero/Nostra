namespace Nostra.Desktop

open System
open Avalonia
open Avalonia.Controls
open Avalonia.FuncUI
open Avalonia.FuncUI.DSL
open Avalonia.FuncUI.Types
open Avalonia.Layout
open Avalonia.Media
open Nostra
open Styles

/// The account's profile (kind 0: NIP-01, NIP-24), edited and sent again from Settings > Account.
/// The account's page there (Author.content) gets the buttons, and while the profile is edited,
/// draws the picture, banner, name and NIP-05 as they will be, with the form in place of the
/// about. App fetches the profile with the account's lists. Each change publishes it whole, with
/// the fields the form does not edit and the event's tags kept as they were.
module ProfileEditor =

    /// A field of the profile the form edits
    type Field =
        | DisplayName
        | Name
        | About
        | Picture
        | Banner
        | Nip05
        | Lightning
        | Website

    module Field =
        /// In the form's order
        let all = [ DisplayName; Name; About; Picture; Banner; Nip05; Lightning; Website ]

        /// Its name in the profile's content
        let key = function
            | DisplayName -> "display_name"
            | Name -> "name"
            | About -> "about"
            | Picture -> "picture"
            | Banner -> "banner"
            | Nip05 -> "nip05"
            | Lightning -> "lud16"
            | Website -> "website"

        let label = function
            | DisplayName -> "Display name"
            | Name -> "Name"
            | About -> "About"
            | Picture -> "Picture"
            | Banner -> "Banner"
            | Nip05 -> "NIP-05 address"
            | Lightning -> "Lightning address"
            | Website -> "Website"

        let placeholder = function
            | DisplayName -> "Alice Liddell"
            | Name -> "alice"
            | About -> "A few words about you"
            | Picture
            | Banner -> "https://…"
            | Nip05 -> "alice@example.com"
            | Lightning -> "alice@wallet.example.com"
            | Website -> "https://example.com"

        let hint = function
            | DisplayName -> "The name shown above your notes. It can have spaces, accents and emoji."
            | Name -> "A short name, without spaces: some clients show it after an @."
            | About -> "What your page says about you, under your name."
            | Picture -> "The address of your picture. Upload puts a file on your media servers (Settings > Media) and writes its address here."
            | Banner -> "The address of the wide picture at the top of your page. Upload puts a file on your media servers (Settings > Media) and writes its address here."
            | Nip05 -> "An address a web site vouches for (NIP-05): its /.well-known/nostr.json names your public key. _@example.com shows as example.com."
            | Lightning -> "Where zaps to you are paid (LUD-16): the address your lightning wallet gives you."
            | Website -> "Your web site, linked from your page."

        /// The fields filled with a picture's address, which a file can be uploaded for
        let isPicture = function
            | Picture
            | Banner -> true
            | _ -> false

        let private isWebAddress (text: string) =
            match Uri.TryCreate(text, UriKind.Absolute) with
            | true, NonNull uri -> (uri.Scheme = Uri.UriSchemeHttps || uri.Scheme = Uri.UriSchemeHttp) && uri.Host <> ""
            | _ -> false

        // name@domain, with a dot inside the domain
        let private isInternetAddress (text: string) =
            match text.Split '@' with
            | [| name; domain |] ->
                name <> "" && not (name.Contains ' ')
                && domain.Contains '.' && not (domain.StartsWith '.') && not (domain.EndsWith '.') && not (domain.Contains ' ')
            | _ -> false

        /// What is wrong with a field's text, if anything. An empty field is taken out of the profile.
        let problemOf (field: Field) (text: string) =
            let text = text.Trim()
            if text = "" then None
            else
                match field with
                | Picture
                | Banner
                | Website when not (isWebAddress text) -> Some "Not a web address: it starts with https://."
                | Nip05 when not (isInternetAddress text) -> Some "A NIP-05 address reads name@domain, or _@domain for the domain alone."
                | Lightning when not (isInternetAddress text) -> Some "A lightning address reads name@domain."
                | _ -> None

    /// The form's fields, and what they held when editing began: only the fields changed are
    /// written, into the profile as it is when saved
    type Draft = {
        Values: Map<Field, string>
        Started: Map<Field, string>
    }

    /// A file being uploaded for the picture or the banner, or why it was not
    type PictureUpload =
        | Uploading of id: int * name: string
        | UploadFailed of name: string * reason: string

    type Model = {
        /// The profile's content, as published: a change sets the fields edited and keeps the
        /// others, other clients' among them
        Content: string
        /// Its tags, kept as they are (NIP-39 identities...)
        Tags: Tag list
        /// When the profile shown was published; None while none is known
        PublishedAt: DateTime option
        Status: AccountList.Status
        /// The form, while the profile is edited
        Draft: Draft option
        /// The files being uploaded for the picture and the banner, or why they were not
        Uploads: Map<Field, PictureUpload>
        /// The id of the next upload: the answer to one given up is ignored
        NextUpload: int
        /// What became of the profile last published or broadcast from here
        Delivery: string option
    }

    type Msg =
        | Edit
        | Cancel
        | SetField of Field * string
        | Save
        | Broadcast
        /// A file chosen in the file dialog for the picture or the banner, with its name, or why
        /// it cannot be uploaded
        | PictureChosen of Field * name: string * Result<ClipboardMedia.Media, string>
        /// From the app: the address of the file uploaded, or why no server took it
        | PictureUploaded of Field * id: int * Result<string, string>
        /// From the app: a version of the account's profile, from Ndk's store, a relay or here
        | ProfileReceived of Event
        /// From the app: the relays answered for the account's profile, or took too long
        | SearchEnded
        /// From the app: what the relays did with the profile sent from here
        | DeliveryChanged of string

    type ExternalMsg =
        | NoOp
        /// The profile changed: App publishes it, dated at that time
        | ProfileChanged of content: string * tags: Tag list * publishedAt: DateTime
        /// App sends the profile again, as it was published, to the app's relays and the account's
        | BroadcastProfile
        /// App uploads the file to the account's media servers, and answers PictureUploaded with its id
        | UploadPicture of Field * id: int * ClipboardMedia.Media

    let init () = {
        Content = ""
        Tags = []
        PublishedAt = None
        Status = AccountList.Searching
        Draft = None
        Uploads = Map.empty
        NextUpload = 0
        Delivery = None
    }

    /// Whether the profile can be changed: not while the account's own may still arrive, as the
    /// profile published would replace it, losing what another client changed there
    let isEditable (model: Model) = model.Status = AccountList.Searched

    /// Why the profile cannot be changed now, if it cannot
    let whyNotEditable (canPublish: bool) (model: Model) =
        if not canPublish then Some "This account has no secret key here: its profile cannot be changed."
        elif not (isEditable model) then Some "Looking for your profile on your relays: it can be changed once they answer."
        else None

    /// The text of a field in the form
    let valueOf (field: Field) (draft: Draft) =
        draft.Values |> Map.tryFind field |> Option.defaultValue ""

    // The text of each field in the profile's content
    let private fieldsOf (content: string) =
        let fields = Profile.Fields.read content
        Field.all
        |> List.map (fun field -> field, Profile.Fields.text (Field.key field) fields)
        |> Map.ofList

    /// The fields changed since editing began, by their names in the content, trimmed: a field
    /// left as it was is written as it was, spaces and all
    let changes (draft: Draft) =
        Field.all
        |> List.choose (fun field ->
            let value = (valueOf field draft).Trim()
            let started = (draft.Started |> Map.tryFind field |> Option.defaultValue "").Trim()
            if value <> started then Some (Field.key field, value) else None)

    let private problems (draft: Draft) =
        Field.all |> List.choose (fun field -> Field.problemOf field (valueOf field draft))

    let private isUploading (model: Model) =
        model.Uploads |> Map.exists (fun _ upload -> upload.IsUploading)

    /// Why the form cannot be saved now, if it cannot
    let whyNotSaved (canPublish: bool) (model: Model) (draft: Draft) =
        match whyNotEditable canPublish model with
        | Some reason -> Some reason
        | None when isUploading model -> Some "A picture is being uploaded: it can be saved once its address is in."
        | None when not (List.isEmpty (problems draft)) -> Some "Correct the fields marked in red first."
        | None -> None

    let update (msg: Msg) (model: Model) : Model * ExternalMsg =
        match msg with
        | Edit when isEditable model ->
            let values = fieldsOf model.Content
            { model with Draft = Some { Values = values; Started = values }; Uploads = Map.empty; Delivery = None }, NoOp
        | Edit -> model, NoOp

        | Cancel -> { model with Draft = None; Uploads = Map.empty }, NoOp

        // A box reports the text the model gave it too, as when an upload writes its address
        | SetField (field, text) ->
            match model.Draft with
            | Some draft when valueOf field draft <> text ->
                // An address typed in replaces the file being uploaded, whose answer is then
                // ignored, and a failure to upload one is forgotten
                { model with
                    Draft = Some { draft with Values = Map.add field text draft.Values }
                    Uploads = Map.remove field model.Uploads },
                NoOp
            | _ -> model, NoOp

        | Save ->
            match model.Draft with
            | Some draft when isEditable model && not (isUploading model) && List.isEmpty (problems draft) ->
                match changes draft with
                | [] -> { model with Draft = None; Uploads = Map.empty }, NoOp
                | changed ->
                    // Into the profile as it is now: a newer one may have come while it was edited
                    let content = Profile.Fields.withChanges changed model.Content
                    // Taken as published at once, so the next change is dated after it
                    let publishedAt = AccountList.publicationTime DateTime.UtcNow model.PublishedAt
                    { model with
                        Content = content
                        PublishedAt = Some publishedAt
                        Draft = None
                        Uploads = Map.empty
                        Delivery = None },
                    ProfileChanged (content, model.Tags, publishedAt)
            | _ -> model, NoOp

        | Broadcast ->
            if model.PublishedAt.IsSome then model, BroadcastProfile else model, NoOp

        | PictureChosen (field, name, chosen) ->
            match model.Draft, chosen with
            | Some _, Ok media when media.ContentType.StartsWith "image/" ->
                let id = model.NextUpload
                { model with Uploads = Map.add field (Uploading (id, name)) model.Uploads; NextUpload = id + 1 },
                UploadPicture (field, id, media)
            | Some _, Ok _ ->
                { model with Uploads = Map.add field (UploadFailed (name, "it is not a picture")) model.Uploads }, NoOp
            | Some _, Error reason ->
                { model with Uploads = Map.add field (UploadFailed (name, reason)) model.Uploads }, NoOp
            | None, _ -> model, NoOp

        | PictureUploaded (field, id, result) ->
            match model.Draft, Map.tryFind field model.Uploads with
            | Some draft, Some (Uploading (uploading, name)) when uploading = id ->
                match result with
                | Ok url ->
                    { model with
                        Draft = Some { draft with Values = Map.add field url draft.Values }
                        Uploads = Map.remove field model.Uploads },
                    NoOp
                | Error reason ->
                    { model with Uploads = Map.add field (UploadFailed (name, reason)) model.Uploads }, NoOp
            | _ -> model, NoOp

        // Relays send outdated versions
        | ProfileReceived event when event.Kind = Kind.Metadata && AccountList.isNewer event model.PublishedAt ->
            { model with Content = event.Content; Tags = event.Tags; PublishedAt = Some event.CreatedAt }, NoOp
        | ProfileReceived _ -> model, NoOp

        | SearchEnded -> { model with Status = AccountList.Searched }, NoOp

        | DeliveryChanged text -> { model with Delivery = Some text }, NoOp

    // ---- View ----

    let private showOnDisabled =
        Builder.AttrBuilder<Button>.CreateProperty<bool>(ToolTip.ShowOnDisabledProperty, true, ValueNone)

    // A button of the page's head, as Notes is. Each has a key: a handler is kept from the first
    // render, and these take each other's places as the form opens and closes.
    let private headButton (key: string) (primary: bool) (text: string) (whyNot: string option) (tip: string) (onClick: unit -> unit) : IView =
        Button.create ((if primary then Attrs.primaryButton else Attrs.secondaryButton) @ [
            Button.padding (Thickness(14.0, 6.0))
            Button.content text
            match whyNot with
            | Some reason ->
                Button.isEnabled false
                showOnDisabled
                ToolTip.tip reason
            | None ->
                Button.isEnabled true
                ToolTip.tip tip
            Button.onClick (fun _ -> onClick ())
        ])
        |> View.withKey key
        :> IView

    // Not Attrs.tinyText, which has a foreground: of two, a patch kept the first, and an error
    // drawn red at first turned grey at the next render
    let private line (color: IBrush) (text: string) : IView =
        TextBlock.create (Attrs.wrappedText @ [
            TextBlock.fontSize FontSizes.tiny
            TextBlock.foreground color
            TextBlock.text text
        ])

    // Opens the file dialog for a file to upload for the picture or the banner
    let private pickPicture (field: Field) dispatch (e: Interactivity.RoutedEventArgs) =
        match e.Source with
        | :? Visual as button ->
            match TopLevel.GetTopLevel button with
            | NonNull window ->
                let title = if field = Banner then "Choose your banner" else "Choose your picture"
                ClipboardMedia.pickPicture title window.StorageProvider (fun (name, chosen) -> dispatch (PictureChosen (field, name, chosen)))
                |> ignore
            | Null -> ()
        | _ -> ()

    /// A field: its label, its box (with Upload for a picture), and under it what is wrong with
    /// it or what became of its upload
    let private fieldRow (model: Model) (draft: Draft) (field: Field) dispatch : IView =
        let value = valueOf field draft
        let upload = Map.tryFind field model.Uploads
        Grid.create [
            Grid.columnDefinitions "150,*"
            Grid.children [
                TextBlock.create [
                    Grid.column 0
                    TextBlock.verticalAlignment VerticalAlignment.Top
                    TextBlock.margin (Thickness(0.0, 6.0, 12.0, 0.0))
                    TextBlock.text (Field.label field)
                    ToolTip.tip (Field.hint field)
                ]
                StackPanel.create [
                    Grid.column 1
                    StackPanel.orientation Orientation.Vertical
                    StackPanel.spacing 4.0
                    StackPanel.children [
                        DockPanel.create [
                            DockPanel.children [
                                if Field.isPicture field then
                                    Button.create [
                                        Button.dock Dock.Right
                                        Button.margin (Thickness(8.0, 0.0, 0.0, 0.0))
                                        Button.content "Upload"
                                        Button.isEnabled (not (upload |> Option.exists _.IsUploading))
                                        ToolTip.tip "Choose a picture to put on your media servers (Settings > Media): its address goes in the box."
                                        Button.onClick (pickPicture field dispatch)
                                    ]
                                TextBox.create [
                                    TextBox.text value
                                    TextBox.placeHolderText (Field.placeholder field)
                                    ToolTip.tip (Field.hint field)
                                    if field = About then
                                        TextBox.acceptsReturn true
                                        TextBox.textWrapping TextWrapping.Wrap
                                        TextBox.minHeight 80.0
                                        TextBox.maxHeight 240.0
                                    TextBox.onTextChanged (fun text -> dispatch (SetField (field, text)))
                                ]
                            ]
                        ]
                        match Field.problemOf field value with
                        | Some problem -> line Colors.error problem
                        | None -> ()
                        match upload with
                        | Some (Uploading (_, name)) -> line Colors.muted $"Uploading {name} to your media servers…"
                        | Some (UploadFailed (name, reason)) -> line Colors.error $"{name} was not uploaded: {reason}."
                        | None -> ()
                    ]
                ]
            ]
        ]

    let private form (model: Model) (draft: Draft) dispatch : IView =
        StackPanel.create [
            StackPanel.orientation Orientation.Vertical
            StackPanel.spacing 10.0
            StackPanel.margin (Spacing.top 8.0)
            StackPanel.children [
                for field in Field.all do
                    fieldRow model draft field dispatch
                TextBlock.create (Attrs.caption @ Attrs.wrappedText @ [
                    TextBlock.text (
                        "Save publishes your profile on your relays and the app's. A field left empty is taken "
                        + "out. What the form does not show, such as other clients' fields and the profile's "
                        + "tags, is kept as it is.")
                ])
            ]
        ]

    /// What the account's own page gets (Author.content): Edit profile and Broadcast, or while the
    /// profile is edited, Cancel and Save, the form, and the profile as it will be. `shown` is the
    /// account's profile as the app draws it, `pictures` the choice for profile pictures (Settings
    /// > Content) and `canPublish` whether the account has its secret key here.
    let own (model: Model) (canPublish: bool) (author: AuthorId) (shown: UserProfile option) (pictures: PictureChoice) dispatch : Author.Own =
        let lines =
            model.Delivery |> Option.map (line Colors.muted) |> Option.toList
        match model.Draft with
        | None ->
            { Buttons = [
                headButton "edit-profile" false "Edit profile" (whyNotEditable canPublish model)
                    "Change your name, picture, banner, about and addresses. Save publishes your profile on your relays."
                    (fun () -> dispatch Edit)
                headButton "broadcast-profile" false "Broadcast"
                    (if model.PublishedAt.IsNone then Some "No profile of yours was found to send." else None)
                    "Send your profile again, as published, to the app's relays and to the relays of your relay list: those that lost it or never had it get it."
                    (fun () -> dispatch Broadcast) ]
              Lines = lines
              Editing = None }
        | Some draft ->
            // A field the form shows as it is typed, when it reads right
            let typed (field: Field) =
                let text = (valueOf field draft).Trim()
                if text = "" || (Field.problemOf field text).IsSome then None else Some text
            let current = shown |> Option.defaultValue (UserProfile.empty author)
            let picture = typed Picture
            let profile =
                { current with
                    Name = typed Name
                    DisplayName = typed DisplayName
                    About = typed About
                    Picture = picture
                    // The copy loaded already, while the picture is the same
                    PictureData = if picture = current.Picture then current.PictureData else None
                    Nip05 = typed Nip05 }
                |> Feed.withPictureShown pictures
            { Buttons = [
                headButton "cancel-profile" false "Cancel" None "Close the form: your profile stays as it was." (fun () -> dispatch Cancel)
                headButton "save-profile" true "Save" (whyNotSaved canPublish model draft)
                    "Publish your profile with these changes on your relays and the app's."
                    (fun () -> dispatch Save) ]
              Lines = lines
              Editing = Some { Profile = profile; Banner = typed Banner; Form = form model draft dispatch } }
