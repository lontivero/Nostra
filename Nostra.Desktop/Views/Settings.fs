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

    type SettingsTab =
        | RelaysTab
        | MediaTab
        | AccountTab
        | ContentTab
        | AppearanceTab

    type Model = {
        CurrentTab: SettingsTab
        Relays: Relays.Model
        // The account's Blossom servers, published as its kind 10063 event
        MediaServers: MediaServers.Model
        // The nsec being typed. It is cleared as soon as it is submitted.
        SecretKeyInput: string
        // Why the last key submitted was not taken. Whether the account has a key is the
        // account's, not the tab's.
        KeyRefusal: string option
        // Whether the secret key is shown. It is hidden again when the tab or the account changes.
        ShowSecretKey: bool
        // Which pictures are shown, and kept on disk. App saves them in the settings file.
        Pictures: PictureSettings
        // The bits of proof of work (NIP-13) the account shown gives the events it publishes. App
        // sets it for each account, and saves it in the settings file.
        ProofOfWork: int
    }

    type Msg =
        | SwitchTab of SettingsTab
        | RelaysMsg of Relays.Msg
        | MediaServersMsg of MediaServers.Msg
        | UpdateSecretKeyInput of string
        | SubmitSecretKey
        | ForgetSecretKey
        | ToggleSecretKey
        // The app's answer to a submitted key
        | SecretKeyAccepted
        | SecretKeyRefused of reason: string
        | ChoosePicture of PictureKind * PictureChoice
        | SetProofOfWork of bits: int

    type ExternalMsg =
        | NoOp
        | ConnectToRelay of string
        | DisconnectFromRelay of string
        // A relay was clicked: its page is wanted, in Home
        | OpenRelay of string
        | SecretKeyEntered of SecretKey
        | SecretKeyForgotten
        | PicturesChanged of PictureSettings
        // The account shown wants this many bits of proof of work in its events
        | ProofOfWorkChanged of bits: int
        // The account's media servers changed: App publishes the list
        | MediaServersChanged of System.Uri list * publishedAt: System.DateTime

    let init (pictures: PictureSettings) = {
        CurrentTab = RelaysTab
        Relays = Relays.init ()
        MediaServers = MediaServers.init ()
        SecretKeyInput = ""
        KeyRefusal = None
        ShowSecretKey = false
        Pictures = pictures
        ProofOfWork = 0
    }

    /// The tab for another account: what was typed or refused for the previous one is dropped, and
    /// so are its list of media servers and its proof of work, which App sets when it shows the account
    let forAnotherAccount (model: Model) =
        { model with SecretKeyInput = ""; KeyRefusal = None; ShowSecretKey = false; MediaServers = MediaServers.init (); ProofOfWork = 0 }

    let private tryDecodeNsec (text: string) =
        try Shareable.decodeNsec (text.Trim())
        with _ -> None

    let update (msg: Msg) (model: Model) : Model * ExternalMsg =
        match msg with
        | SwitchTab tab ->
            { model with CurrentTab = tab; ShowSecretKey = false }, NoOp

        | ToggleSecretKey ->
            { model with ShowSecretKey = not model.ShowSecretKey }, NoOp

        | UpdateSecretKeyInput text ->
            { model with SecretKeyInput = text }, NoOp

        | SubmitSecretKey ->
            match tryDecodeNsec model.SecretKeyInput with
            | Some secret -> { model with SecretKeyInput = "" }, SecretKeyEntered secret
            | None -> { model with SecretKeyInput = ""; KeyRefusal = Some "That is not a valid nsec key." }, NoOp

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

        | SecretKeyRefused reason ->
            { model with KeyRefusal = Some reason }, NoOp

        | RelaysMsg subMsg ->
            let newRelays, extMsg = Relays.update subMsg model.Relays
            let externalMsg =
                match extMsg with
                | Relays.NoOp -> NoOp
                | Relays.ConnectToRelay url -> ConnectToRelay url
                | Relays.DisconnectFromRelay url -> DisconnectFromRelay url
                | Relays.OpenRelay url -> OpenRelay url
            { model with Relays = newRelays }, externalMsg

        | MediaServersMsg subMsg ->
            let servers, extMsg = MediaServers.update subMsg model.MediaServers
            let externalMsg =
                match extMsg with
                | MediaServers.NoOp -> NoOp
                | MediaServers.ListChanged (list, publishedAt) -> MediaServersChanged (list, publishedAt)
            { model with MediaServers = servers }, externalMsg

    let private tabButton (currentTab: SettingsTab) (tab: SettingsTab) (label: string) dispatch =
        let isSelected = currentTab = tab
        Button.create [
            Button.content label
            Button.padding (Thickness(15.0, 8.0))
            Button.margin (Thickness(0.0, 0.0, 5.0, 0.0))
            Button.background (if isSelected then Colors.primaryButton else Colors.cardBackground)
            Button.foreground (if isSelected then Colors.buttonText else Colors.normalText)
            Button.onClick (fun _ -> dispatch (SwitchTab tab))
        ]

    let private qrSize = 168.0

    /// A card for one of the account's keys: its title and actions, what it is, then its QR code
    /// beside its fields
    let private keyCard (title: string) (actions: IView list) (description: string) (qr: IView) (fields: IView list) =
        Border.create (Attrs.card @ [
            Border.child (
                StackPanel.create [
                    StackPanel.orientation Orientation.Vertical
                    StackPanel.spacing 10.0
                    StackPanel.children [
                        DockPanel.create [
                            DockPanel.children [
                                StackPanel.create [
                                    StackPanel.dock Dock.Right
                                    StackPanel.orientation Orientation.Horizontal
                                    StackPanel.spacing 6.0
                                    StackPanel.children actions
                                ]
                                TextBlock.create (Attrs.subheading @ [
                                    TextBlock.verticalAlignment VerticalAlignment.Center
                                    TextBlock.text title
                                ])
                            ]
                        ]
                        TextBlock.create (Attrs.caption @ Attrs.wrappedText @ [ TextBlock.text description ])
                        Grid.create [
                            Grid.columnDefinitions "Auto,*"
                            Grid.children [
                                Border.create [
                                    Grid.column 0
                                    Border.verticalAlignment VerticalAlignment.Top
                                    Border.child qr
                                ]
                                StackPanel.create [
                                    Grid.column 1
                                    StackPanel.margin (Thickness(15.0, 0.0, 0.0, 0.0))
                                    StackPanel.orientation Orientation.Vertical
                                    StackPanel.spacing 10.0
                                    StackPanel.children fields
                                ]
                            ]
                        ]
                    ]
                ]
            )
        ])

    /// Where the QR code of the secret key goes while the key is hidden
    let private hiddenQrCode dispatch : IView =
        Border.create [
            Border.width qrSize
            Border.height qrSize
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

    /// The account's public key: npub and hex
    let private publicKeyCard (account: Account) =
        let npub = Shareable.encodeNpub account.PublicKey
        keyCard "Public key" [] "Who the account is. Share it so others can find and follow it."
            (qrCode npub qrSize)
            [ copyableField "npub (bech32)" npub false
              copyableField "Hex" (AuthorId.toHex account.PublicKey) false ]

    /// The account's public key with relays to find it on (NIP-19 nprofile). Its hex is the TLV
    /// data that the bech32 text encodes.
    let private profileCard (account: Account) =
        // Few relays keep the QR code readable
        let relays = account.Relays |> List.truncate 3
        let nprofile = Shareable.encodeNprofile (account.PublicKey, relays)
        let tlv = Bech32.decode nprofile |> Option.map (snd >> Utils.toHex) |> Option.defaultValue ""
        let description =
            if relays.IsEmpty then
                "The public key with relays to find the account on. Its relay list is not known yet, so it names none."
            else
                let names = String.concat ", " relays
                $"The public key with relays to find the account on, from its relay list: {names}."
        keyCard "Profile" [] description
            (qrCode nprofile qrSize)
            [ copyableField "nprofile (bech32)" nprofile false
              copyableField "Hex (TLV: public key and relays)" tlv false ]

    /// The account's secret key: nsec and hex, hidden until asked for. A read-only account gets
    /// a box to enter it.
    let private secretKeyCard (model: Model) (account: Account) (accountsFile: string) dispatch =
        match account.SecretKey with
        | Some secret ->
            let nsec = Shareable.encodeNsec secret
            let hidden = not model.ShowSecretKey
            keyCard "Secret key"
                [ Button.create [
                      Button.content (if hidden then "Show" else "Hide")
                      Button.onClick (fun _ -> dispatch ToggleSecretKey)
                  ]
                  Button.create (Attrs.dangerButton @ [
                      Button.content "Forget key"
                      Button.onClick (fun _ -> dispatch ForgetSecretKey)
                  ]) ]
                $"Anyone who has it can publish as this account: never share it. It is saved without encryption in {accountsFile}, which only your user can read. Forget key removes it from this computer and leaves the account read only."
                (if hidden then hiddenQrCode dispatch else qrCode nsec qrSize)
                [ copyableField "nsec (bech32)" nsec hidden
                  copyableField "Hex" (SecretKey.toHex secret) hidden ]
            :> IView
        | None ->
            Border.create (Attrs.card @ [
                Border.child (
                    StackPanel.create [
                        StackPanel.orientation Orientation.Vertical
                        StackPanel.spacing 10.0
                        StackPanel.children [
                            TextBlock.create (Attrs.subheading @ [ TextBlock.text "Secret key" ])
                            TextBlock.create (Attrs.caption @ Attrs.wrappedText @ [
                                TextBlock.text "This account is read only. Publishing notes, replies and reposts needs its secret key (nsec)."
                            ])
                            DockPanel.create [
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
                        ]
                    ]
                )
            ])

    /// The keys of the account shown, each as bech32, hex and a QR code
    let private accountTabView (model: Model) (account: Account option) (accountsFile: string) dispatch =
        ScrollViewer.create [
            ScrollViewer.verticalScrollBarVisibility Primitives.ScrollBarVisibility.Auto
            ScrollViewer.content (
                StackPanel.create [
                    StackPanel.orientation Orientation.Vertical
                    StackPanel.spacing 15.0
                    StackPanel.maxWidth 760.0
                    StackPanel.margin (Thickness(0.0, 0.0, 15.0, 0.0))
                    StackPanel.horizontalAlignment HorizontalAlignment.Left
                    StackPanel.children [
                        match account with
                        | Some account ->
                            TextBlock.create (Attrs.subheading @ [ TextBlock.text $"Account: {account.Name}" ])
                            publicKeyCard account
                            profileCard account
                            secretKeyCard model account accountsFile dispatch
                        | None ->
                            TextBlock.create (Attrs.subheading @ [ TextBlock.text "Account" ])
                            TextBlock.create (Attrs.caption @ Attrs.wrappedText @ [
                                TextBlock.text "There is no account yet. Add one from the account switcher at the bottom of the sidebar."
                            ])
                        match model.KeyRefusal with
                        | Some reason ->
                            TextBlock.create (Attrs.wrappedText @ [
                                TextBlock.foreground Colors.error
                                TextBlock.text reason
                            ])
                        | None -> ()
                    ]
                ]
            )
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
            "The pictures in notes, and those of their videos: the picture the note gives, or a frame of the video, for which its start is downloaded. Not displayed, a picture shows as its link and a video as a dark card."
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
            $"Cached pictures are {keptFor PictureCache.notes}. Frames of videos are kept as long, in {PictureCache.folderOf PictureCache.videoFrames}."
        | LinkPreviewPictures -> $"Cached pictures are {keptFor PictureCache.previews}."
        | FullSizePictures -> $"Cached pictures are {keptFor PictureCache.fullSize}."

    /// A switch with a position for each choice: buttons side by side, the one chosen colored
    let private choiceSwitch (kind: PictureKind) (chosen: PictureChoice) dispatch : IView =
        let last = pictureChoices.Length - 1
        StackPanel.create [
            StackPanel.orientation Orientation.Horizontal
            StackPanel.children [
                for index, choice in List.indexed pictureChoices do
                    let isChosen = choice = chosen
                    Button.create [
                        Button.content (choiceLabel choice)
                        Button.padding (Thickness(12.0, 6.0))
                        // Rounded at the ends of the switch only
                        Button.cornerRadius (
                            if index = 0 then CornerRadius(6.0, 0.0, 0.0, 6.0)
                            elif index = last then CornerRadius(0.0, 6.0, 6.0, 0.0)
                            else CornerRadius 0.0)
                        Button.background (if isChosen then Colors.primaryButton else Colors.cardBackground)
                        Button.foreground (if isChosen then Colors.buttonText else Colors.normalText)
                        Button.onClick (fun _ -> dispatch (ChoosePicture (kind, choice)))
                    ]
            ]
        ]

    /// The bits of proof of work (NIP-13) the events of the account shown get. Each account has its own.
    let private proofOfWorkCard (model: Model) (account: Account option) dispatch : IView =
        let canPublish = account |> Option.exists _.SecretKey.IsSome
        let description =
            "Each event the account publishes (notes, replies, reposts and its list of media servers) gets an id that "
            + "starts with this many zero bits (NIP-13). Some relays only take events with some, and some clients "
            + "rank them higher. Each bit doubles the time it takes to compute: 20 bits take a moment, 30 take "
            + "minutes. 0 gives none. The compose box can give a note another number."
        let status =
            match account with
            | None -> "There is no account yet."
            | Some account when not canPublish -> $"{account.Name} is read only here: it publishes nothing."
            | Some account when model.ProofOfWork = 0 -> $"{account.Name} publishes its events without proof of work."
            | Some account -> $"{account.Name} gives its events {model.ProofOfWork} bits of proof of work."
        infoCard "Proof of work" [ proofOfWorkInput model.ProofOfWork canPublish (SetProofOfWork >> dispatch) ] description [
            TextBlock.create (Attrs.tinyText @ Attrs.wrappedText @ [ TextBlock.text status ])
        ]

    let private contentTabView (model: Model) (account: Account option) dispatch : IView =
        ScrollViewer.create [
            ScrollViewer.content (
                StackPanel.create [
                    StackPanel.orientation Orientation.Vertical
                    StackPanel.spacing 12.0
                    StackPanel.children [
                        TextBlock.create (Attrs.subheading @ [ TextBlock.text "Publishing" ])
                        proofOfWorkCard model account dispatch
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

    /// `account` is the account the app shows, `accountsFile` where accounts are saved, and
    /// `relayDocumentOf` gives the information document (NIP-11) of a relay
    let view (model: Model) (account: Account option) (accountsFile: string) (relayDocumentOf: string -> RelayDocument option) (onBack: unit -> unit) dispatch =
        DockPanel.create [
            DockPanel.margin Spacing.medium
            DockPanel.children [
                headerWithBack "Settings" onBack

                // Tab bar
                StackPanel.create [
                    StackPanel.dock Dock.Top
                    StackPanel.orientation Orientation.Horizontal
                    StackPanel.margin (Spacing.bottom 15.0)
                    StackPanel.children [
                        tabButton model.CurrentTab RelaysTab "Relays" dispatch
                        tabButton model.CurrentTab MediaTab "Media" dispatch
                        tabButton model.CurrentTab AccountTab "Account" dispatch
                        tabButton model.CurrentTab ContentTab "Content" dispatch
                        tabButton model.CurrentTab AppearanceTab "Appearance" dispatch
                    ]
                ]

                // Tab content
                Border.create [
                    Border.child (
                        match model.CurrentTab with
                        | RelaysTab ->
                            Relays.view model.Relays relayDocumentOf (RelaysMsg >> dispatch)

                        | MediaTab ->
                            let canPublish = account |> Option.exists _.SecretKey.IsSome
                            MediaServers.view model.MediaServers canPublish (MediaServersMsg >> dispatch)

                        | AccountTab ->
                            accountTabView model account accountsFile dispatch :> IView

                        | ContentTab ->
                            contentTabView model account dispatch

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
