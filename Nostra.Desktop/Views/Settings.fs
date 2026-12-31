namespace Nostra.Desktop

open Avalonia
open Avalonia.Controls
open Avalonia.FuncUI.DSL
open Avalonia.FuncUI.Types
open Avalonia.Layout
open Nostra
open Nostra.Desktop.Common
open Styles

module Settings =

    /// The tabs, in the order they are shown: an account's Settings has Account, Relays (its
    /// lists of relays), Follows, Muted, Media and Publishing; the app's settings Relays (the
    /// shared relays), Spam, Content and Appearance (`Scope`)
    type SettingsTab =
        | AccountTab
        | RelaysTab
        | FollowsTab
        | MutesTab
        | SpamTab
        | MediaTab
        | PublishingTab
        | ContentTab
        | AppearanceTab

    /// Whose settings a column shows: an account's, or the app's, the same for every account
    type Scope =
        | AccountSettings
        | AppSettings

    module Scope =
        let tabs = function
            | AccountSettings -> [ AccountTab, "Account"; RelaysTab, "Relays"; FollowsTab, "Follows"; MutesTab, "Muted"; MediaTab, "Media"; PublishingTab, "Publishing" ]
            | AppSettings -> [ RelaysTab, "Relays"; SpamTab, "Spam"; ContentTab, "Content"; AppearanceTab, "Appearance" ]

    type Model = {
        CurrentTab: SettingsTab
        // The shared relays: the app's own, the same for every account
        Relays: Relays.Model
        // The account's relays, published as its kind 10002 event
        AccountRelays: AccountRelays.Model
        // The relays the account receives private messages on, published as its kind 10050 event
        MessageRelays: RelayTagList.Model
        // The relays the account searches on (NIP-50), published as its kind 10007 event
        SearchRelays: RelayTagList.Model
        // The account's Blossom servers, published as its kind 10063 event
        MediaServers: MediaServers.Model
        // The accounts the account follows, published as its kind 3 event
        Follows: Follows.Model
        // What the account does not want to see, published as its kind 10000 event, partly private
        Mutes: MuteEditor.Model
        // The account's profile, published as its kind 0 event, edited on the Account tab
        ProfileEditor: ProfileEditor.Model
        // The nsec being typed. It is cleared as soon as it is submitted.
        SecretKeyInput: string
        // Why the last key submitted was not taken. Whether the account has a key is the
        // account's, not the tab's.
        KeyRefusal: string option
        // Whether the secret key is shown. It is hidden again when the tab or the account changes.
        ShowSecretKey: bool
        // Which pictures are shown, and kept on disk. App saves them in the settings file.
        Pictures: PictureSettings
        // The spam rules (spam-rules.cel), which App writes and applies
        SpamRules: SpamRulesEditor.Model
        // What events open with (Settings > Content), which App saves in config.json
        Applications: Applications.Model
        // The bits of proof of work (NIP-13) the account shown gives the events it publishes. App
        // sets it for each account, and saves it in the settings file.
        ProofOfWork: int
        // Whether the events of the account shown say they were published with the app (NIP-89's
        // "client" tag). App sets it for each account, and saves it in the settings file.
        NamesClient: bool
        // The account's own page, as an author's page shows it (Author.fs), which the Account tab
        // shows with its secret key. App sets it when it shows the account. None without one.
        Profile: Author.Model option
    }

    type Msg =
        | SwitchTab of SettingsTab
        | RelaysMsg of Relays.Msg
        | AccountRelaysMsg of AccountRelays.Msg
        | MessageRelaysMsg of RelayTagList.Msg
        | SearchRelaysMsg of RelayTagList.Msg
        | MediaServersMsg of MediaServers.Msg
        | FollowsMsg of Follows.Msg
        | MutesMsg of MuteEditor.Msg
        | ProfileEditorMsg of ProfileEditor.Msg
        | UpdateSecretKeyInput of string
        | SubmitSecretKey
        | ForgetSecretKey
        | ToggleSecretKey
        // The app's answer to a submitted key
        | SecretKeyAccepted
        | SecretKeyRefused of reason: string
        | ChoosePicture of PictureKind * PictureChoice
        | SetProofOfWork of bits: int
        | SetNamesClient of bool
        | ApplicationsMsg of Applications.Msg
        | SpamRulesMsg of SpamRulesEditor.Msg
        | ProfileMsg of Author.Msg
        // What the account's page opens: a relay's page, an event's info, its notes...
        | ProfileFeedMsg of Feed.Msg

    type ExternalMsg =
        | NoOp
        | ConnectToRelay of string
        | DisconnectFromRelay of string
        // A relay was clicked: its page is wanted, in Home, where `Opening` says
        | OpenRelay of string * Opening
        | SecretKeyEntered of SecretKey
        | SecretKeyForgotten
        | PicturesChanged of PictureSettings
        // The applications events open with changed: App saves them in config.json
        | ApplicationsChanged of ExternalApp list
        // The spam rules were edited: App writes them in spam-rules.cel and applies them
        | SaveSpamRules of string
        // App reads spam-rules.cel again and applies it
        | ReloadSpamRules
        // The account shown wants this many bits of proof of work in its events
        | ProofOfWorkChanged of bits: int
        // The account shown wants its events to say they were published with the app, or not
        | NamesClientChanged of bool
        // The account's media servers changed: App publishes the list
        | MediaServersChanged of tags: Tag list * content: string * publishedAt: System.DateTime
        // The account's follow list changed: App publishes it
        | FollowListChanged of Tag list * content: string * publishedAt: System.DateTime
        // App sends the account's follow list again, as published
        | BroadcastFollowList
        // The account's mute list changed: App encrypts its private items and publishes it
        | MuteListChanged of PrivateList.Change
        // The account's relay list changed: App publishes it
        | RelayListChanged of Tag list * content: string * publishedAt: System.DateTime
        // App sends the account's relay list again, as published
        | BroadcastRelayList
        // The relays the account receives private messages on changed: App publishes the list
        | MessageRelaysChanged of Tag list * content: string * publishedAt: System.DateTime
        // The relays the account searches on changed: App publishes the list
        | SearchRelaysChanged of Tag list * content: string * publishedAt: System.DateTime
        // The account's profile changed: App publishes it
        | ProfileChanged of content: string * Tag list * publishedAt: System.DateTime
        // App sends the account's profile again, as published
        | BroadcastProfile
        // App uploads a file for the profile's picture or banner to the account's media servers
        | UploadProfilePicture of ProfileEditor.Field * id: int * ClipboardMedia.Media
        // An author was clicked: their page is wanted, in Home, where `Opening` says
        | OpenAuthor of AuthorId * Opening
        // What a feed message opens, in Home: an author's page, a relay's, a list of notes (in place
        // of Settings, or right of it: `Feed.OpenRight`)
        | Open of Feed.Msg
        // An event Ndk holds is to be shown in Event Info, in Home
        | Inspect of EventId * Opening
        // A list Ndk holds is to be shown as it reads, in Home (ListPage.fs)
        | ShowList of EventId * Opening
        // The newest of the account's events of a kind (one of its lists) is to be shown in Event Info
        | InspectList of Kind * Opening

    let init (pictures: PictureSettings) (sharedRelays: string list) (apps: ExternalApp list) (spamRules: SpamRulesEditor.Model) = {
        CurrentTab = AccountTab
        Relays = Relays.init sharedRelays
        AccountRelays = AccountRelays.init ()
        MessageRelays = RelayTagList.init ()
        SearchRelays = RelayTagList.init ()
        MediaServers = MediaServers.init ()
        Follows = Follows.init ()
        Mutes = MuteEditor.init ()
        ProfileEditor = ProfileEditor.init ()
        SecretKeyInput = ""
        KeyRefusal = None
        ShowSecretKey = false
        Pictures = pictures
        Applications = Applications.init apps
        SpamRules = spamRules
        ProofOfWork = 0
        NamesClient = true
        Profile = None
    }

    /// The tab for another account: what was typed or refused for the previous one is dropped, and
    /// so are its lists of relays (its own, for messages and for search), media servers, follows and mutes, its profile, its proof of work, whether its events name the app and its page, which App sets when it shows the account
    let forAnotherAccount (model: Model) =
        { model with
            SecretKeyInput = ""
            KeyRefusal = None
            ShowSecretKey = false
            MediaServers = MediaServers.init ()
            Follows = Follows.init ()
            Mutes = MuteEditor.init ()
            ProfileEditor = ProfileEditor.init ()
            AccountRelays = AccountRelays.init ()
            MessageRelays = RelayTagList.init ()
            SearchRelays = RelayTagList.init ()
            ProofOfWork = 0
            NamesClient = true
            Profile = None }

    let update (msg: Msg) (model: Model) : Model * ExternalMsg =
        match msg with
        | SwitchTab tab ->
            { model with CurrentTab = tab; ShowSecretKey = false }, NoOp

        | ToggleSecretKey ->
            { model with ShowSecretKey = not model.ShowSecretKey }, NoOp

        | UpdateSecretKeyInput text ->
            { model with SecretKeyInput = text }, NoOp

        | SubmitSecretKey ->
            match TypedKey.read model.SecretKeyInput with
            | TypedKey.Secret (Some secret) -> { model with SecretKeyInput = "" }, SecretKeyEntered secret
            | _ -> { model with SecretKeyInput = ""; KeyRefusal = Some "That is not a valid nsec key." }, NoOp

        | ForgetSecretKey ->
            { model with KeyRefusal = None; ShowSecretKey = false }, SecretKeyForgotten

        | SecretKeyAccepted ->
            { model with KeyRefusal = None }, NoOp

        | ChoosePicture (kind, choice) ->
            let pictures = PictureSettings.withChoice kind choice model.Pictures
            if pictures = model.Pictures then model, NoOp
            else { model with Pictures = pictures }, PicturesChanged pictures

        | SetProofOfWork bits ->
            let bits = ProofOfWork.clamp bits
            if bits = model.ProofOfWork then model, NoOp
            else { model with ProofOfWork = bits }, ProofOfWorkChanged bits

        | SetNamesClient namesClient ->
            if namesClient = model.NamesClient then model, NoOp
            else { model with NamesClient = namesClient }, NamesClientChanged namesClient

        | ApplicationsMsg subMsg ->
            let apps, extMsg = Applications.update subMsg model.Applications
            let externalMsg =
                match extMsg with
                | Applications.NoOp -> NoOp
                | Applications.Save list -> ApplicationsChanged list
            { model with Applications = apps }, externalMsg

        | SpamRulesMsg subMsg ->
            let rules, extMsg = SpamRulesEditor.update subMsg model.SpamRules
            let externalMsg =
                match extMsg with
                | SpamRulesEditor.NoOp -> NoOp
                | SpamRulesEditor.SaveRules text -> SaveSpamRules text
                | SpamRulesEditor.ReloadRules -> ReloadSpamRules
            { model with SpamRules = rules }, externalMsg

        | SecretKeyRefused reason ->
            { model with KeyRefusal = Some reason }, NoOp

        | RelaysMsg subMsg ->
            let newRelays, extMsg = Relays.update subMsg model.Relays
            let externalMsg =
                match extMsg with
                | Relays.NoOp -> NoOp
                | Relays.ConnectToRelay url -> ConnectToRelay url
                | Relays.DisconnectFromRelay url -> DisconnectFromRelay url
                | Relays.OpenRelay (url, opening) -> OpenRelay (url, opening)
            { model with Relays = newRelays }, externalMsg

        | MediaServersMsg subMsg ->
            let servers, extMsg = MediaServers.update subMsg model.MediaServers
            let externalMsg =
                match extMsg with
                | MediaServers.NoOp -> NoOp
                | MediaServers.ListChanged (tags, content, publishedAt) -> MediaServersChanged (tags, content, publishedAt)
                | MediaServers.InspectList opening -> InspectList (Kind.BlossomServerList, opening)
            { model with MediaServers = servers }, externalMsg

        | AccountRelaysMsg subMsg ->
            let relays, extMsg = AccountRelays.update subMsg model.AccountRelays
            let externalMsg =
                match extMsg with
                | AccountRelays.NoOp -> NoOp
                | AccountRelays.ListChanged (tags, content, publishedAt) -> RelayListChanged (tags, content, publishedAt)
                | AccountRelays.BroadcastList -> BroadcastRelayList
                | AccountRelays.OpenRelay (url, opening) -> OpenRelay (url, opening)
                | AccountRelays.InspectList opening -> InspectList (Kind.RelayList, opening)
            { model with AccountRelays = relays }, externalMsg

        | MessageRelaysMsg subMsg ->
            let relays, extMsg = RelayTagList.update subMsg model.MessageRelays
            let externalMsg =
                match extMsg with
                | RelayTagList.NoOp -> NoOp
                | RelayTagList.ListChanged (tags, content, publishedAt) -> MessageRelaysChanged (tags, content, publishedAt)
                | RelayTagList.OpenRelay (url, opening) -> OpenRelay (url, opening)
                | RelayTagList.InspectList opening -> InspectList (Kind.DirectMessageRelays, opening)
            { model with MessageRelays = relays }, externalMsg

        | SearchRelaysMsg subMsg ->
            let relays, extMsg = RelayTagList.update subMsg model.SearchRelays
            let externalMsg =
                match extMsg with
                | RelayTagList.NoOp -> NoOp
                | RelayTagList.ListChanged (tags, content, publishedAt) -> SearchRelaysChanged (tags, content, publishedAt)
                | RelayTagList.OpenRelay (url, opening) -> OpenRelay (url, opening)
                | RelayTagList.InspectList opening -> InspectList (Kind.SearchRelays, opening)
            { model with SearchRelays = relays }, externalMsg

        | FollowsMsg subMsg ->
            let follows, extMsg = Follows.update subMsg model.Follows
            let externalMsg =
                match extMsg with
                | Follows.NoOp -> NoOp
                | Follows.ListChanged (tags, content, publishedAt) -> FollowListChanged (tags, content, publishedAt)
                | Follows.BroadcastList -> BroadcastFollowList
                | Follows.OpenAuthor (author, opening) -> OpenAuthor (author, opening)
                | Follows.InspectList opening -> InspectList (Kind.Contacts, opening)
            { model with Follows = follows }, externalMsg

        | MutesMsg subMsg ->
            let mutes, extMsg = MuteEditor.update subMsg model.Mutes
            let externalMsg =
                match extMsg with
                | MuteEditor.NoOp -> NoOp
                | MuteEditor.ListChanged change -> MuteListChanged change
                | MuteEditor.OpenAuthor (author, opening) -> OpenAuthor (author, opening)
                | MuteEditor.InspectList opening -> InspectList (Kind.MuteList, opening)
            { model with Mutes = mutes }, externalMsg

        | ProfileEditorMsg subMsg ->
            let editor, extMsg = ProfileEditor.update subMsg model.ProfileEditor
            let externalMsg =
                match extMsg with
                | ProfileEditor.NoOp -> NoOp
                | ProfileEditor.ProfileChanged (content, tags, publishedAt) -> ProfileChanged (content, tags, publishedAt)
                | ProfileEditor.BroadcastProfile -> BroadcastProfile
                | ProfileEditor.UploadPicture (field, id, media) -> UploadProfilePicture (field, id, media)
            { model with ProfileEditor = editor }, externalMsg

        | ProfileMsg subMsg ->
            match model.Profile with
            | Some profile ->
                let profile, extMsg = Author.update subMsg profile
                let externalMsg =
                    match extMsg with
                    // A follow of the account's was clicked: their page opens in Home
                    | Author.OpenAuthor (author, opening) -> Open (Feed.placed opening (Feed.ViewAuthor author))
                    | Author.ShowNotes (source, opening) -> Open (Feed.placed opening (Feed.ViewNotes source))
                    // The account's own page has no Follow, Feed or Message
                    | Author.NoOp | Author.FollowChanged _ | Author.MuteChanged _ | Author.ShowFeedOf _ | Author.MessageTo _ -> NoOp
                { model with Profile = Some profile }, externalMsg
            | None -> model, NoOp

        | ProfileFeedMsg feedMsg ->
            // In place of Settings, or right of it
            let opening, shown =
                match feedMsg with
                | Feed.OpenRight shown -> Right, shown
                | shown -> Here, shown
            match shown with
            | Feed.ShowList eventId -> model, ShowList (eventId, opening)
            | Feed.InspectEvent eventId -> model, Inspect (eventId, opening)
            | _ -> model, Open feedMsg

    let private tabOf (currentTab: SettingsTab) (tab: SettingsTab) (label: string) dispatch =
        Common.tab (currentTab = tab) label 0 "" (fun () -> dispatch (SwitchTab tab))

    /// Where the QR code of the secret key goes while the key is hidden
    let private hiddenQrCode dispatch : IView =
        Border.create [
            Border.width qrCodeSize
            Border.height qrCodeSize
            Border.cornerRadius Radius.medium
            Border.background Colors.inputBackground
            Border.child (
                Button.create [
                    Button.horizontalAlignment HorizontalAlignment.Center
                    Button.verticalAlignment VerticalAlignment.Center
                    Button.content "Show"
                    Button.onClick (fun _ -> dispatch ToggleSecretKey)
                ]
            )
        ]

    /// The account's secret key: nsec and hex, hidden until asked for, in the style of the cards
    /// of its page. A read-only account gets a box to enter it. Under it, why a key was refused.
    let private secretKeyCard (model: Model) (account: Account) (accountsFile: string) dispatch : IView =
        let refusal : IView list =
            match model.KeyRefusal with
            | Some reason ->
                [ TextBlock.create (Attrs.wrappedText @ [
                      TextBlock.foreground Colors.error
                      TextBlock.text reason
                  ]) ]
            | None -> []
        match account.SecretKey with
        | Some secret ->
            let nsec = Shareable.encodeNsec secret
            let hidden = not model.ShowSecretKey
            infoCard "Secret key"
                [ Button.create [
                      Button.content (if hidden then "Show" else "Hide")
                      Button.onClick (fun _ -> dispatch ToggleSecretKey)
                  ]
                  Button.create (Attrs.dangerButton @ [
                      Button.content "Forget key"
                      Button.onClick (fun _ -> dispatch ForgetSecretKey)
                  ]) ]
                $"Anyone who has it can publish as this account: never share it. It is saved without encryption in {accountsFile}, which only your user can read. Forget key removes it from this computer and leaves the account read only."
                [ besideFields
                      (if hidden then hiddenQrCode dispatch else qrCode nsec qrCodeSize)
                      [ copyableField "nsec (bech32)" nsec hidden
                        copyableField "Hex" (SecretKey.toHex secret) hidden ]
                  yield! refusal ]
        | None ->
            infoCard "Secret key" []
                "This account is read only. Publishing notes, replies, reposts, reactions, its profile and its lists needs its secret key (nsec)."
                [ DockPanel.create [
                      DockPanel.children [
                          Button.create (Attrs.primaryButton @ [
                              Button.dock Dock.Right
                              Button.content "Use key"
                              Button.isEnabled (model.SecretKeyInput.Trim().Length > 0)
                              Button.onClick (fun _ -> dispatch SubmitSecretKey)
                          ])
                          TextBox.create [
                              TextBox.margin (Thickness(0.0, 0.0, 10.0, 0.0))
                              TextBox.passwordChar '•'
                              TextBox.placeHolderText "nsec1..."
                              TextBox.text model.SecretKeyInput
                              TextBox.onTextChanged (UpdateSecretKeyInput >> dispatch)
                          ]
                      ]
                  ]
                  yield! refusal ]

    /// The account shown, as its author page shows it (Author.content: its banner, name, keys,
    /// lists and events), with its secret key after its public key and nprofile, and the buttons
    /// and form to edit its profile (ProfileEditor.fs). `followed` holds the accounts it follows,
    /// by public key bytes.
    let private accountTabView (model: Model) (store: Store.DomainStore) (feed: Feed.Model) (followed: Set<byte[]>) (account: Account option) (accountsFile: string) dispatch : IView =
        match account, model.Profile with
        | Some account, Some profile ->
            let own =
                ProfileEditor.own model.ProfileEditor account.SecretKey.IsSome account.PublicKey
                    (Feed.profileOf store feed account.PublicKey) feed.Pictures.ProfilePictures (ProfileEditorMsg >> dispatch)
            ScrollViewer.create [
                ScrollViewer.verticalScrollBarVisibility Primitives.ScrollBarVisibility.Auto
                ScrollViewer.content (
                    Border.create [
                        // Room for the scroll bar
                        Border.margin (Thickness(0.0, 0.0, 16.0, 12.0))
                        Border.child (
                            Author.content store feed followed None None (Some own) [ secretKeyCard model account accountsFile dispatch ] profile
                                (ProfileFeedMsg >> dispatch) (ProfileMsg >> dispatch))
                    ])
            ]
            // A new page for each account, which starts at the top
            |> View.withKey (AuthorId.toHex account.PublicKey)
            :> IView
        | _ ->
            StackPanel.create [
                StackPanel.orientation Orientation.Vertical
                StackPanel.spacing 10.0
                StackPanel.children [
                    TextBlock.create (Attrs.subheading @ [ TextBlock.text "Account" ])
                    TextBlock.create (Attrs.caption @ Attrs.wrappedText @ [
                        TextBlock.text "There is no account yet. Add one from the account switcher at the bottom of the sidebar."
                    ])
                ]
            ]

    let private pictureChoices = [ DoNotDisplay; Display; DisplayAndCache ]

    let private choiceLabel = function
        | DoNotDisplay -> "Do not display"
        | Display -> "Display"
        | DisplayAndCache -> "Display and cache"

    let private pictureKindText = function
        | ProfilePictures ->
            "Profile pictures",
            "Authors' pictures, and the banners of their pages. Not displayed, an author shows as the first letter of their name."
        | NotePictures ->
            "Note pictures",
            "The pictures in notes, those of their videos (the picture the note gives, or a frame of the video, for which its start is downloaded) and the custom emoji of notes and reactions. Not displayed, a picture shows as its link, a video as a dark card and a custom emoji as its :name:."
        | LinkPreviewPictures ->
            "Link preview pictures",
            "The pictures of the cards under links, and of the posts on X that notes link to. Not displayed, a card shows its text only."
        | FullSizePictures ->
            "Full-size pictures",
            "A note's picture opened in the image viewer, downloaded at its own size. Not displayed, the viewer shows the picture as the note does."

    /// Where each kind's pictures are kept when they are cached, and for how long
    let private cacheText (kind: PictureKind) =
        let keptFor (folder: string) =
            $"kept {PictureCache.daysKept folder} days after they are downloaded, in {PictureCache.folderOf folder}"
        match kind with
        | ProfilePictures ->
            $"Kept in {Nostra.Ndk.Library.defaultCacheDir} until the author changes their picture, which "
            + $"replaces it. Banners are {keptFor PictureCache.banners}."
        | NotePictures ->
            $"Cached pictures are {keptFor PictureCache.notes}. Frames of videos and custom emoji are kept as long, in "
            + $"{PictureCache.folderOf PictureCache.videoFrames} and {PictureCache.folderOf PictureCache.emoji}."
        | LinkPreviewPictures -> $"Cached pictures are {keptFor PictureCache.previews}."
        | FullSizePictures -> $"Cached pictures are {keptFor PictureCache.fullSize}."

    /// A position of a switch: its label, what it means (on hover), whether it is chosen, and
    /// what choosing it sends
    type private SwitchPosition = { Label: string; Tip: string; Chosen: bool; Choose: Msg }

    /// A switch with a position for each choice: buttons side by side, the one chosen colored.
    /// `blocked` disables it, with the reason: faded, the choice still shown.
    let private switch (positions: SwitchPosition list) (blocked: string option) dispatch : IView =
        let last = positions.Length - 1
        StackPanel.create [
            StackPanel.orientation Orientation.Horizontal
            StackPanel.opacity (if blocked.IsSome then 0.5 else 1.0)
            StackPanel.children [
                for index, position in List.indexed positions do
                    let background = if position.Chosen then Colors.primaryButton else Colors.cardBackground
                    let foreground = if position.Chosen then Colors.buttonText else Colors.normalText
                    Button.create [
                        Button.content position.Label
                        Button.padding (Thickness(12.0, 6.0))
                        // Rounded at the ends of the switch only
                        Button.cornerRadius (
                            if index = 0 then CornerRadius(6.0, 0.0, 0.0, 6.0)
                            elif index = last then CornerRadius(0.0, 6.0, 6.0, 0.0)
                            else CornerRadius 0.0)
                        Button.background background
                        Button.foreground foreground
                        // Fluent draws every disabled button alike, which hid the choice
                        Button.init (fun button ->
                            button.Resources["ButtonBackgroundDisabled"] <- background
                            button.Resources["ButtonForegroundDisabled"] <- foreground)
                        Button.onClick (fun _ -> dispatch position.Choose)
                        yield! Common.blockedBy blocked position.Tip
                    ]
            ]
        ]
        // Made again when the choice changes, as `init` gives each button its colors once
        |> View.withKey (positions |> List.map (fun position -> if position.Chosen then "1" else "0") |> String.concat "")
        :> IView

    let private choiceTip = function
        | DoNotDisplay -> "Not downloaded"
        | Display -> "Downloaded each time the app starts"
        | DisplayAndCache -> "Downloaded once, and kept on disk"

    /// A switch with a position for each choice of a kind of pictures
    let private choiceSwitch (kind: PictureKind) (chosen: PictureChoice) dispatch : IView =
        let positions = [
            for choice in pictureChoices ->
                { Label = choiceLabel choice; Tip = choiceTip choice; Chosen = (choice = chosen); Choose = ChoosePicture (kind, choice) } ]
        switch positions None dispatch

    /// The bits of proof of work (NIP-13) the events of the account shown get. Each account has its own.
    let private proofOfWorkCard (model: Model) (account: Account option) dispatch : IView =
        let canPublish = account |> Option.exists _.SecretKey.IsSome
        let description =
            "Each event the account publishes (notes, replies, reposts, reactions, its profile and its lists) gets an id that "
            + "starts with this many zero bits (NIP-13). Some relays only take events with some, and some clients "
            + "rank them higher. Each bit doubles the time it takes to compute: 20 bits take a moment, 30 take "
            + "minutes. 0 gives none. The compose box can give a note another number."
        let status =
            match account with
            | None -> "There is no account yet."
            | Some _ when not canPublish -> Common.noSecretKey "publish events"
            | Some account when model.ProofOfWork = 0 -> $"{account.Name} publishes its events without proof of work."
            | Some account -> $"{account.Name} gives its events {model.ProofOfWork} bits of proof of work."
        infoCard "Proof of work" [ proofOfWorkInput model.ProofOfWork canPublish (SetProofOfWork >> dispatch) ] description [
            TextBlock.create (Attrs.tinyText @ Attrs.wrappedText @ [ TextBlock.text status ])
        ]

    /// Whether the events of the account shown say they were published with the app (NIP-89's
    /// "client" tag). Each account has its own.
    let private clientTagCard (model: Model) (account: Account option) dispatch : IView =
        let app = NostrService.clientName
        let canPublish = account |> Option.exists _.SecretKey.IsSome
        let description =
            $"Each event the account publishes (notes, replies, reposts, reactions, its profile and its lists) says it was "
            + $"published with {app}, in a \"client\" tag (NIP-89), which other apps may show: Event Info shows it as \"via {app}\". "
            + "It also tells everyone which app the account uses, which an account may want to keep to itself. Private "
            + "messages never say it. A list published again loses the tag of the app that published it before."
        let status =
            match account with
            | None -> "There is no account yet."
            | Some _ when not canPublish -> Common.noSecretKey "publish events"
            | Some account when model.NamesClient -> $"{account.Name}'s events say they were published with {app}."
            | Some account -> $"{account.Name}'s events do not say which app published them."
        let positions = [
            { Label = $"Name {app}"; Tip = $"Its events say they were published with {app}"; Chosen = model.NamesClient; Choose = SetNamesClient true }
            { Label = "Leave it out"; Tip = "Its events do not say which app published them"; Chosen = not model.NamesClient; Choose = SetNamesClient false } ]
        infoCard "Client tag" [ switch positions (Common.needsSecretKey canPublish "publish events") dispatch ] description [
            TextBlock.create (Attrs.tinyText @ Attrs.wrappedText @ [ TextBlock.text status ])
        ]

    /// What an account's events get: their proof of work and whether they name the app
    let private publishingTabView (model: Model) (account: Account option) dispatch : IView =
        ScrollViewer.create [
            ScrollViewer.content (
                StackPanel.create [
                    StackPanel.orientation Orientation.Vertical
                    StackPanel.spacing 12.0
                    StackPanel.children [
                        TextBlock.create (Attrs.subheading @ [ TextBlock.text "Publishing" ])
                        proofOfWorkCard model account dispatch
                        clientTagCard model account dispatch
                    ]
                ]
            )
        ]

    /// What the app does with events, for every account: what opens them, and which pictures show
    let private contentTabView (model: Model) dispatch : IView =
        ScrollViewer.create [
            ScrollViewer.content (
                StackPanel.create [
                    StackPanel.orientation Orientation.Vertical
                    StackPanel.spacing 12.0
                    StackPanel.children [
                        TextBlock.create (Attrs.subheading @ [ TextBlock.text "Opening events" ])
                        Applications.view model.Applications (ApplicationsMsg >> dispatch)
                        TextBlock.create (Attrs.subheading @ [ TextBlock.text "Pictures" ])
                        TextBlock.create (Attrs.caption @ Attrs.wrappedText @ [
                            TextBlock.text (
                                "Displayed pictures are downloaded again each time the app starts. Cached ones are kept "
                                + "on disk, and read from there for as long as each kind says.")
                        ])
                        for kind in PictureSettings.kinds do
                            let title, description = pictureKindText kind
                            infoCard title [ choiceSwitch kind (PictureSettings.choiceOf kind model.Pictures) dispatch ] description [
                                TextBlock.create (Attrs.tinyText @ Attrs.wrappedText @ [
                                    TextBlock.text (cacheText kind)
                                ])
                            ]
                    ]
                ]
            )
        ]

    // In place of a list of the account's, when there is no account
    let private noAccount (title: string) (text: string) : IView =
        StackPanel.create [
            StackPanel.orientation Orientation.Vertical
            StackPanel.spacing 10.0
            StackPanel.children [
                TextBlock.create (Attrs.subheading @ [ TextBlock.text title ])
                TextBlock.create (Attrs.caption @ Attrs.wrappedText @ [
                    TextBlock.foreground Colors.muted
                    TextBlock.text text
                ])
            ]
        ]

    /// The settings `scope` says: an account's (`account`), or the app's. `accountsFile` is
    /// where accounts are saved, `store` and `feed` what the app knows of relays and authors,
    /// `followed` the accounts the account follows, by public key bytes, and `relayStatusOf`
    /// how Ndk gets on with a relay. The tab shown is one of the scope's: the first while the
    /// model's is another's.
    let view (scope: Scope) (model: Model) (account: Account option) (accountsFile: string) (store: Store.DomainStore) (feed: Feed.Model) (followed: Set<byte[]>) (relayStatusOf: string -> RelayStatus) (frame: Common.ColumnFrame) dispatch =
        let relayDocumentOf relay = Store.DomainStore.relayDocument relay store
        let profileOf = Feed.profileOf store feed
        let tabs = Scope.tabs scope
        let shownTab = if tabs |> List.exists (fst >> (=) model.CurrentTab) then model.CurrentTab else fst tabs.Head
        let title =
            match scope, account with
            | AppSettings, _ -> "App settings"
            | AccountSettings, Some account -> $"Settings of {account.Name}"
            | AccountSettings, None -> "Settings"
        DockPanel.create [
            DockPanel.children [
                columnHeader title [] frame

                Common.tabBar [ WrapPanel.dock Dock.Top; WrapPanel.margin (Spacing.bottom 10.0) ] [
                    for tab, label in tabs -> tabOf shownTab tab label dispatch
                ]

                // Tab content
                Border.create [
                    Border.child (
                        match shownTab with
                        | AccountTab ->
                            accountTabView model store feed followed account accountsFile dispatch

                        // The app's: its shared relays
                        | RelaysTab when scope = AppSettings ->
                            ScrollViewer.create [
                                ScrollViewer.verticalScrollBarVisibility Primitives.ScrollBarVisibility.Auto
                                ScrollViewer.content (
                                    StackPanel.create [
                                        // Room for the scroll bar
                                        StackPanel.margin (Thickness(0.0, 0.0, 16.0, 12.0))
                                        StackPanel.children [ Relays.view model.Relays relayDocumentOf (RelaysMsg >> dispatch) ]
                                    ])
                            ] :> IView

                        | RelaysTab ->
                            // The account's lists of relays, in one scroll
                            ScrollViewer.create [
                                ScrollViewer.verticalScrollBarVisibility Primitives.ScrollBarVisibility.Auto
                                ScrollViewer.content (
                                    StackPanel.create [
                                        StackPanel.orientation Orientation.Vertical
                                        StackPanel.spacing 30.0
                                        // Room for the scroll bar
                                        StackPanel.margin (Thickness(0.0, 0.0, 16.0, 12.0))
                                        StackPanel.children [
                                            match account with
                                            | Some account ->
                                                AccountRelays.view model.AccountRelays account.SecretKey.IsSome relayDocumentOf relayStatusOf (AccountRelaysMsg >> dispatch)
                                                RelayTagList.view RelayTagList.messageRelays model.MessageRelays account.SecretKey.IsSome relayDocumentOf relayStatusOf (MessageRelaysMsg >> dispatch)
                                                RelayTagList.view RelayTagList.searchRelays model.SearchRelays account.SecretKey.IsSome relayDocumentOf relayStatusOf (SearchRelaysMsg >> dispatch)
                                            | None ->
                                                noAccount "Your relays" "Add an account to see its relays here: its relay list (NIP-65)."
                                        ]
                                    ])
                            ] :> IView

                        | FollowsTab ->
                            match account with
                            | Some account -> Follows.view model.Follows account.SecretKey.IsSome profileOf (Feed.follows feed) (FollowsMsg >> dispatch)
                            | None -> noAccount "Following" "Add an account to see whom it follows here: its follow list (NIP-02)."

                        | MutesTab ->
                            match account with
                            | Some account -> MuteEditor.view model.Mutes account.SecretKey.IsSome profileOf (Feed.follows feed) (MutesMsg >> dispatch)
                            | None -> noAccount "Muted" "Add an account to see what it muted here: its mute list (NIP-51)."

                        | SpamTab ->
                            SpamRulesEditor.view model.SpamRules (SpamRulesMsg >> dispatch)

                        | MediaTab ->
                            let canPublish = account |> Option.exists _.SecretKey.IsSome
                            MediaServers.view model.MediaServers canPublish (MediaServersMsg >> dispatch)

                        | PublishingTab ->
                            publishingTabView model account dispatch

                        | ContentTab ->
                            contentTabView model dispatch

                        | AppearanceTab ->
                            StackPanel.create [
                                StackPanel.orientation Orientation.Vertical
                                StackPanel.children [
                                    TextBlock.create (Attrs.subheading @ [
                                        TextBlock.text "Appearance"
                                    ])
                                    TextBlock.create [
                                        TextBlock.text "Appearance settings coming soon..."
                                        TextBlock.foreground Colors.muted
                                        TextBlock.margin (Spacing.top 10.0)
                                    ]
                                ]
                            ] :> IView
                    )
                ]
            ]
        ]
