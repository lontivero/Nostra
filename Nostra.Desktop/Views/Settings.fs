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
    }

    type Msg =
        | SwitchTab of SettingsTab
        | RelaysMsg of Relays.Msg
        | UpdateSecretKeyInput of string
        | SubmitSecretKey
        | ForgetSecretKey
        // The app's answer to a submitted key
        | SecretKeyAccepted
        | SecretKeyRefused of reason: string

    type ExternalMsg =
        | NoOp
        | ConnectToRelay of string
        | DisconnectFromRelay of string
        | FetchRelayInfo of string
        | SecretKeyEntered of SecretKey
        | SecretKeyForgotten

    let init () = {
        CurrentTab = RelaysTab
        Relays = Relays.init ()
        SecretKeyInput = ""
        KeyRefusal = None
    }

    /// The tab for another account: what was typed or refused for the previous one is dropped
    let forAnotherAccount (model: Model) =
        { model with SecretKeyInput = ""; KeyRefusal = None }

    let private tryDecodeNsec (text: string) =
        try Shareable.decodeNsec (text.Trim())
        with _ -> None

    let update (msg: Msg) (model: Model) : Model * ExternalMsg =
        match msg with
        | SwitchTab tab ->
            { model with CurrentTab = tab }, NoOp

        | UpdateSecretKeyInput text ->
            { model with SecretKeyInput = text }, NoOp

        | SubmitSecretKey ->
            match tryDecodeNsec model.SecretKeyInput with
            | Some secret -> { model with SecretKeyInput = "" }, SecretKeyEntered secret
            | None -> { model with SecretKeyInput = ""; KeyRefusal = Some "That is not a valid nsec key." }, NoOp

        | ForgetSecretKey ->
            { model with KeyRefusal = None }, SecretKeyForgotten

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
                | Relays.FetchRelayInfo url -> FetchRelayInfo url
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

    /// The secret key of the account shown
    let private accountTabView (model: Model) (account: Account option) dispatch =
        StackPanel.create [
            StackPanel.orientation Orientation.Vertical
            StackPanel.spacing 10.0
            StackPanel.maxWidth 600.0
            StackPanel.horizontalAlignment HorizontalAlignment.Left
            StackPanel.children [
                TextBlock.create (Attrs.subheading @ [
                    TextBlock.text (account |> Option.map (fun account -> $"Account: {account.Name}") |> Option.defaultValue "Account")
                ])
                match account with
                | Some account ->
                    TextBlock.create (Attrs.caption @ [
                        TextBlock.text (Shareable.encodeNpub account.PublicKey)
                    ])
                | None -> ()
                TextBlock.create (Attrs.caption @ Attrs.wrappedText @ [
                    TextBlock.text "Publishing notes, replies and reposts needs the secret key (nsec) of the account. It is kept in memory only, never written to disk, so it has to be entered again after a restart."
                ])
                match account |> Option.bind _.SecretKey with
                | Some _ ->
                    DockPanel.create [
                        DockPanel.children [
                            Button.create [
                                Button.dock Dock.Right
                                Button.content "Forget key"
                                Button.onClick (fun _ -> dispatch ForgetSecretKey)
                            ]
                            TextBlock.create [
                                TextBlock.verticalAlignment VerticalAlignment.Center
                                TextBlock.foreground Colors.connected
                                TextBlock.text "Secret key loaded: you can publish."
                            ]
                        ]
                    ]
                | None ->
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
                match model.KeyRefusal with
                | Some reason ->
                    TextBlock.create (Attrs.wrappedText @ [
                        TextBlock.foreground Colors.error
                        TextBlock.text reason
                    ])
                | None -> ()
            ]
        ]

    /// `account` is the account the app shows
    let view (model: Model) (account: Account option) dispatch =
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
                            Relays.view model.Relays (RelaysMsg >> dispatch)

                        | AccountTab ->
                            accountTabView model account dispatch :> IView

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
