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
        | AccountTab
        | AppearanceTab

    type Model = {
        CurrentTab: SettingsTab
        Relays: Relays.Model
        // The nsec being typed. It is cleared as soon as it is submitted.
        SecretKeyInput: string
        // Why the last key submitted was not taken. Whether the account has a key is the
        // account's, not the tab's.
        KeyRefusal: string option
        // Whether the secret key is shown. It is hidden again when the tab or the account changes.
        ShowSecretKey: bool
    }

    type Msg =
        | SwitchTab of SettingsTab
        | RelaysMsg of Relays.Msg
        | UpdateSecretKeyInput of string
        | SubmitSecretKey
        | ForgetSecretKey
        | ToggleSecretKey
        // The app's answer to a submitted key
        | SecretKeyAccepted
        | SecretKeyRefused of reason: string

    type ExternalMsg =
        | NoOp
        | ConnectToRelay of string
        | DisconnectFromRelay of string
        // A relay was clicked: its page is wanted, in Home
        | OpenRelay of string
        | SecretKeyEntered of SecretKey
        | SecretKeyForgotten

    let init () = {
        CurrentTab = RelaysTab
        Relays = Relays.init ()
        SecretKeyInput = ""
        KeyRefusal = None
        ShowSecretKey = false
    }

    /// The tab for another account: what was typed or refused for the previous one is dropped
    let forAnotherAccount (model: Model) =
        { model with SecretKeyInput = ""; KeyRefusal = None; ShowSecretKey = false }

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

    /// `account` is the account the app shows, `accountsFile` where accounts are saved, and
    /// `relayDocumentOf` gives the information document (NIP-11) of a relay
    let view (model: Model) (account: Account option) (accountsFile: string) (relayDocumentOf: string -> RelayDocument option) dispatch =
        DockPanel.create [
            DockPanel.margin Spacing.medium
            DockPanel.children [
                header "Settings"

                // Tab bar
                StackPanel.create [
                    StackPanel.dock Dock.Top
                    StackPanel.orientation Orientation.Horizontal
                    StackPanel.margin (Spacing.bottom 15.0)
                    StackPanel.children [
                        tabButton model.CurrentTab RelaysTab "Relays" dispatch
                        tabButton model.CurrentTab AccountTab "Account" dispatch
                        tabButton model.CurrentTab AppearanceTab "Appearance" dispatch
                    ]
                ]

                // Tab content
                Border.create [
                    Border.child (
                        match model.CurrentTab with
                        | RelaysTab ->
                            Relays.view model.Relays relayDocumentOf (RelaysMsg >> dispatch)

                        | AccountTab ->
                            accountTabView model account accountsFile dispatch :> IView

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
