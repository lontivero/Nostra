namespace Nostra.Desktop

open System
open Avalonia
open Avalonia.Controls
open Avalonia.FuncUI.DSL
open Avalonia.FuncUI.Types
open Avalonia.Layout
open Styles

/// The relays the app connects to, in Settings. A click on one opens its page in Home, with
/// its information (NIP-11) and the errors the app had with it.
module Relays =

    type Model = {
        Relays: RelayConfig list
        NewRelayUrl: string
    }

    type Msg =
        | AddRelay
        | RemoveRelay of string
        | UpdateNewRelayUrl of string
        | ToggleRelay of string
        | Connect of string
        | RelayStatusChanged of string * RelayStatus
        // A relay was clicked: its page is wanted
        | ViewRelay of string

    type ExternalMsg =
        | NoOp
        | ConnectToRelay of string
        | DisconnectFromRelay of string
        | OpenRelay of string

    let defaultRelays = [
        { Url = "wss://relay.damus.io"; Status = RelayDisconnected; Enabled = true }
        { Url = "wss://relay.primal.net"; Status = RelayDisconnected; Enabled = true }
        { Url = "wss://nos.lol"; Status = RelayDisconnected; Enabled = true }
        { Url = "wss://relay.wasabiwallet.io"; Status = RelayDisconnected; Enabled = true }
    ]

    let init () = {
        Relays = defaultRelays
        NewRelayUrl = ""
    }

    let update (msg: Msg) (model: Model) : Model * ExternalMsg =
        match msg with
        | AddRelay ->
            if model.NewRelayUrl.StartsWith("wss://") || model.NewRelayUrl.StartsWith("ws://") then
                let newRelay = { Url = model.NewRelayUrl; Status = RelayDisconnected; Enabled = true }
                let exists = model.Relays |> List.exists (fun r -> r.Url = model.NewRelayUrl)
                if exists then
                    model, NoOp
                else
                    { model with
                        Relays = model.Relays @ [newRelay]
                        NewRelayUrl = "" }, NoOp
            else
                model, NoOp

        | RemoveRelay url ->
            { model with Relays = model.Relays |> List.filter (fun r -> r.Url <> url) }, NoOp

        | UpdateNewRelayUrl url ->
            { model with NewRelayUrl = url }, NoOp

        | ToggleRelay url ->
            let updatedRelays =
                model.Relays
                |> List.map (fun r ->
                    if r.Url = url then { r with Enabled = not r.Enabled }
                    else r)
            let relay = updatedRelays |> List.tryFind (fun r -> r.Url = url)
            let extMsg =
                match relay with
                | Some r when r.Enabled -> ConnectToRelay url
                | Some _ -> DisconnectFromRelay url
                | None -> NoOp
            { model with Relays = updatedRelays }, extMsg

        | Connect url ->
            let updatedRelays =
                model.Relays
                |> List.map (fun r ->
                    if r.Url = url then { r with Status = RelayConnecting }
                    else r)
            { model with Relays = updatedRelays }, ConnectToRelay url

        | RelayStatusChanged (url, status) ->
            let updatedRelays =
                model.Relays
                |> List.map (fun r ->
                    if r.Url = url then { r with Status = status }
                    else r)
            { model with Relays = updatedRelays }, NoOp

        | ViewRelay url ->
            model, OpenRelay url

    let private relayItemView (relay: RelayConfig) (document: RelayDocument option) dispatch =
        Border.create [
            Border.margin (Thickness(0.0, 0.0, 0.0, 8.0))
            Border.padding Spacing.small
            Border.cornerRadius Radius.medium
            Border.background Colors.cardBackground
            Border.child (
                DockPanel.create [
                    DockPanel.children [
                        // Remove button
                        Button.create [
                            Button.dock Dock.Right
                            Button.content "X"
                            Button.padding (Thickness(8.0, 4.0))
                            Button.margin (Thickness(5.0, 0.0, 0.0, 0.0))
                            Button.onClick (fun _ -> dispatch (RemoveRelay relay.Url))
                        ]

                        // Its page: its information (NIP-11) and the errors the app had with it
                        Button.create [
                            Button.dock Dock.Right
                            Button.content "Info"
                            Button.padding (Thickness(8.0, 4.0))
                            Button.margin (Thickness(5.0, 0.0, 0.0, 0.0))
                            ToolTip.tip "Show the relay's page"
                            Button.onClick (fun _ -> dispatch (ViewRelay relay.Url))
                        ]

                        // Connect button
                        Button.create [
                            Button.dock Dock.Right
                            Button.content (
                                match relay.Status with
                                | RelayDisconnected -> "Connect"
                                | RelayConnecting -> "..."
                                | RelayConnected -> "Connected"
                                | RelayError _ -> "Retry"
                            )
                            Button.isEnabled (relay.Enabled && relay.Status <> RelayConnecting && relay.Status <> RelayConnected)
                            Button.padding (Thickness(10.0, 4.0))
                            Button.onClick (fun _ -> dispatch (Connect relay.Url))
                        ]

                        // Toggle button (instead of checkbox)
                        Button.create [
                            Button.dock Dock.Left
                            Button.content (if relay.Enabled then "✓" else "○")
                            Button.padding (Thickness(5.0, 2.0))
                            Button.margin (Thickness(0.0, 0.0, 10.0, 0.0))
                            Button.onClick (fun _ -> dispatch (ToggleRelay relay.Url))
                        ]

                        // Status, then the relay's icon, name and address
                        TextBlock.create (Attrs.relayStatusDot relay.Status @ [
                            TextBlock.dock Dock.Left
                            TextBlock.verticalAlignment VerticalAlignment.Center
                            TextBlock.text (
                                match relay.Status with
                                | RelayConnected -> "●"
                                | RelayConnecting -> "◐"
                                | RelayDisconnected -> "○"
                                | RelayError _ -> "✕"
                            )
                            TextBlock.margin (Thickness(0.0, 0.0, 8.0, 0.0))
                        ])
                        Border.create [
                            // A relay the app does not use looks it
                            Border.opacity (if relay.Enabled then 1.0 else 0.5)
                            Border.child (Common.relayRow relay.Url document (fun () -> dispatch (ViewRelay relay.Url)) [])
                        ]
                    ]
                ]
            )
        ]

    let private relayListView (model: Model) (documentOf: string -> RelayDocument option) dispatch =
        StackPanel.create [
            StackPanel.orientation Orientation.Vertical
            StackPanel.spacing 10.0
            StackPanel.children [
                TextBlock.create (Attrs.subheading @ [
                    TextBlock.text "Relays"
                    TextBlock.margin (Spacing.bottom 10.0)
                ])

                // Add new relay
                DockPanel.create [
                    DockPanel.margin (Spacing.bottom 15.0)
                    DockPanel.children [
                        Button.create [
                            Button.dock Dock.Right
                            Button.content "Add"
                            Button.margin (Thickness(10.0, 0.0, 0.0, 0.0))
                            Button.isEnabled (model.NewRelayUrl.Length > 0)
                            Button.onClick (fun _ -> dispatch AddRelay)
                        ]
                        TextBox.create [
                            TextBox.placeHolderText "wss://relay.example.com"
                            TextBox.text model.NewRelayUrl
                            TextBox.onTextChanged (UpdateNewRelayUrl >> dispatch)
                            TextBox.onKeyDown (fun e ->
                                if e.Key = Avalonia.Input.Key.Enter then
                                    dispatch AddRelay
                            )
                        ]
                    ]
                ]

                // Relay list
                ScrollViewer.create [
                    ScrollViewer.verticalScrollBarVisibility Primitives.ScrollBarVisibility.Auto
                    ScrollViewer.content (
                        StackPanel.create [
                            StackPanel.orientation Orientation.Vertical
                            StackPanel.children [
                                for relay in model.Relays do
                                    relayItemView relay (documentOf relay.Url) dispatch
                            ]
                        ]
                    )
                ]
            ]
        ]

    /// The relays, each with its icon and name from its information document (`documentOf`)
    let view (model: Model) (documentOf: string -> RelayDocument option) dispatch : IView =
        relayListView model documentOf dispatch
