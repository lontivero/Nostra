namespace Nostra.Desktop

open System
open Avalonia
open Avalonia.Controls
open Avalonia.FuncUI.DSL
open Avalonia.FuncUI.Types
open Avalonia.Layout
open Avalonia.Media
open Nostra
open Styles

/// The account's media servers, in Settings: the Blossom servers that keep the pictures and
/// videos it posts, the default one first. The list is one of the account's events (kind 10063,
/// BUD-03), published on its relays, so other clients go by the same list. App fetches it with
/// the account's profile, and publishes it again after each change.
module MediaServers =

    /// What the app knows of the account's list
    type ListStatus =
        /// It is looking for it on the relays. A list Ndk stored is not waited for.
        | Searching
        /// The list as published at that time; None: the relays had none
        | Known of DateTime option

    type Model = {
        /// The default server first: an upload goes to it, or else to the next one that takes it
        Servers: Uri list
        Status: ListStatus
        /// The server being typed
        NewServer: string
        /// Why the server typed was not added
        Refusal: string option
        /// What became of the list last published from here
        Delivery: string option
    }

    type Msg =
        | UpdateNewServer of string
        | AddServer
        | RemoveServer of Uri
        | MakeDefault of Uri
        /// From the app: the account's list, published at that time, from Ndk's store, a relay or here
        | ListReceived of DateTime * Uri list
        /// From the app: the relays answered without a list, or took too long
        | SearchEnded
        /// From the app: what the relays did with the list published from here
        | DeliveryChanged of string

    type ExternalMsg =
        | NoOp
        /// The list changed: App publishes it, dated at that time
        | ListChanged of Uri list * DateTime

    let init () = {
        Servers = []
        Status = Searching
        NewServer = ""
        Refusal = None
        Delivery = None
    }

    /// Whether the list can be changed: not while the account's own may still arrive, as the
    /// list published would replace it
    let isEditable (model: Model) =
        match model.Status with
        | Searching -> false
        | Known _ -> true

    /// When a list published now is dated: in whole seconds, as events are, and after the list it
    /// replaces. Of two versions of a replaceable event, relays keep the later one, and of two
    /// dated the same second, the one with the lower id: a quick second change could be lost.
    let publicationTime (now: DateTime) (model: Model) =
        let now = DateTime(now.Ticks - now.Ticks % TimeSpan.TicksPerSecond, DateTimeKind.Utc)
        match model.Status with
        | Known (Some known) when now <= known -> known.AddSeconds 1.0
        | _ -> now

    // The list is taken as published at once, so the next change is dated after it
    let private change (servers: Uri list) (model: Model) =
        if not (isEditable model) || servers = model.Servers then model, NoOp
        else
            let publishedAt = publicationTime DateTime.UtcNow model
            { model with Servers = servers; Status = Known (Some publishedAt); Refusal = None; Delivery = None },
            ListChanged (servers, publishedAt)

    let update (msg: Msg) (model: Model) : Model * ExternalMsg =
        match msg with
        | UpdateNewServer text ->
            { model with NewServer = text; Refusal = None }, NoOp

        | AddServer ->
            match Blossom.parseServer model.NewServer with
            | None when model.NewServer.Trim() = "" -> model, NoOp
            | None ->
                { model with Refusal = Some "That is not a server's address: type its domain (blossom.example.com) or its https:// address." }, NoOp
            | Some server when model.Servers |> List.contains server ->
                { model with Refusal = Some "That server is in the list already." }, NoOp
            | Some server ->
                let changed, external = change (model.Servers @ [ server ]) model
                (if external = NoOp then changed else { changed with NewServer = "" }), external

        | RemoveServer server ->
            change (model.Servers |> List.filter ((<>) server)) model

        | MakeDefault server ->
            change (server :: (model.Servers |> List.filter ((<>) server))) model

        | ListReceived (publishedAt, servers) ->
            match model.Status with
            // An older version, from a relay that did not have the latest
            | Known (Some known) when publishedAt <= known -> model, NoOp
            | _ -> { model with Servers = servers; Status = Known (Some publishedAt) }, NoOp

        | SearchEnded ->
            match model.Status with
            | Searching -> { model with Status = Known None }, NoOp
            | Known _ -> model, NoOp

        | DeliveryChanged text ->
            { model with Delivery = Some text }, NoOp

    /// How a server is named in the list: its host, and its path if it has one
    let serverName (server: Uri) =
        Common.relayHost (string server)

    // The site's icon: its favicon, or its first letter on a color of its own
    let private serverIcon (server: Uri) =
        let favicon = server.GetLeftPart UriPartial.Authority + "/favicon.ico"
        Common.siteIcon server.Host (serverName server) (Some favicon) 28.0

    // A server of the list, drawn as Settings > Relays draws a relay: a card with its icon, name
    // and address, and its buttons on the right
    let private serverRow (editable: bool) (isDefault: bool) (server: Uri) dispatch : IView =
        Border.create [
            Border.padding Spacing.small
            Border.cornerRadius Radius.medium
            Border.background Colors.cardBackground
            Border.child (
                DockPanel.create [
                    DockPanel.children [
                        Button.create [
                            Button.dock Dock.Right
                            Button.content "X"
                            Button.padding (Thickness(8.0, 4.0))
                            Button.margin (Thickness(5.0, 0.0, 0.0, 0.0))
                            Button.verticalAlignment VerticalAlignment.Center
                            Button.isVisible editable
                            ToolTip.tip "Take it out of the list"
                            Button.onClick (fun _ -> dispatch (RemoveServer server))
                        ]
                        if isDefault then
                            // The size of the buttons, in the color of the one chosen
                            Border.create [
                                Border.dock Dock.Right
                                Border.verticalAlignment VerticalAlignment.Center
                                Border.padding (Thickness(10.0, 5.0))
                                Border.cornerRadius Radius.small
                                Border.background Colors.primaryButton
                                ToolTip.tip "Uploads go to this server first"
                                Border.child (
                                    TextBlock.create [
                                        TextBlock.text "Default"
                                        TextBlock.foreground Colors.buttonText
                                    ])
                            ]
                        else
                            Button.create [
                                Button.dock Dock.Right
                                Button.content "Make default"
                                Button.padding (Thickness(10.0, 4.0))
                                Button.verticalAlignment VerticalAlignment.Center
                                Button.isVisible editable
                                ToolTip.tip "Put it first: uploads go to it before the others"
                                Button.onClick (fun _ -> dispatch (MakeDefault server))
                            ]
                        Border.create [
                            Border.dock Dock.Left
                            Border.verticalAlignment VerticalAlignment.Center
                            Border.margin (Thickness(0.0, 0.0, 10.0, 0.0))
                            Border.child (serverIcon server)
                        ]
                        StackPanel.create [
                            StackPanel.verticalAlignment VerticalAlignment.Center
                            StackPanel.children [
                                TextBlock.create (Attrs.ellipsisText @ [
                                    TextBlock.fontWeight FontWeight.SemiBold
                                    TextBlock.text (serverName server)
                                ])
                                TextBlock.create (Attrs.caption @ Attrs.ellipsisText @ [ TextBlock.text (Blossom.serverText server) ])
                            ]
                        ]
                    ]
                ])
        ]

    // A line of text, hidden when there is none. Every child is always there: FuncUI matches
    // children by position, and a shift would make a new text box, which loses the focus.
    let private note (color: IBrush) (text: string option) : IView =
        TextBlock.create (Attrs.caption @ Attrs.wrappedText @ [
            TextBlock.foreground color
            TextBlock.text (text |> Option.defaultValue "")
            TextBlock.isVisible text.IsSome
        ])

    /// The list and the box to add a server, laid out as Settings > Relays: the title, the box,
    /// then the list, across the page. `canPublish`: the account has its secret key here.
    let view (model: Model) (canPublish: bool) dispatch : IView =
        let editable = canPublish && isEditable model
        ScrollViewer.create [
            ScrollViewer.verticalScrollBarVisibility Primitives.ScrollBarVisibility.Auto
            ScrollViewer.content (
                StackPanel.create [
                    StackPanel.orientation Orientation.Vertical
                    StackPanel.spacing 10.0
                    StackPanel.children [
                        TextBlock.create (Attrs.subheading @ [
                            TextBlock.text "Media servers"
                            TextBlock.margin (Spacing.bottom 10.0)
                        ])

                        // Right under the title: the texts after it, shown or not, cannot move it
                        DockPanel.create [
                            DockPanel.children [
                                Button.create [
                                    Button.dock Dock.Right
                                    Button.content "Add"
                                    Button.margin (Thickness(10.0, 0.0, 0.0, 0.0))
                                    Button.isEnabled (editable && model.NewServer.Trim() <> "")
                                    Button.onClick (fun _ -> dispatch AddServer)
                                ]
                                TextBox.create [
                                    TextBox.placeHolderText "https://blossom.example.com"
                                    TextBox.text model.NewServer
                                    TextBox.isEnabled editable
                                    TextBox.onTextChanged (UpdateNewServer >> dispatch)
                                    TextBox.onKeyDown (fun e ->
                                        if e.Key = Avalonia.Input.Key.Enter then
                                            dispatch AddServer)
                                ]
                            ]
                        ]
                        note Colors.error model.Refusal

                        note Colors.warning (
                            if canPublish then None
                            else Some "This account has no secret key here: its list can be seen, not changed.")

                        note Colors.muted (
                            match model.Status with
                            | Searching -> Some "Looking for your list on your relays…"
                            | Known None when model.Servers.IsEmpty -> Some "Your relays have no list of yours. The servers you add start one."
                            | Known _ when model.Servers.IsEmpty -> Some "Your list is empty."
                            | Known _ -> None)

                        // As far from the box as the relays are from theirs
                        StackPanel.create [
                            StackPanel.orientation Orientation.Vertical
                            StackPanel.spacing 8.0
                            StackPanel.margin (Spacing.top 15.0)
                            StackPanel.isVisible (not model.Servers.IsEmpty)
                            StackPanel.children [
                                for index, server in List.indexed model.Servers do
                                    serverRow editable (index = 0) server dispatch
                            ]
                        ]

                        note Colors.muted model.Delivery

                        note Colors.muted (Some (
                            "Blossom servers keep the pictures and videos you post. A picture pasted in a note goes to "
                            + "the default server, or, when it does not take it, to the next one down the list. The list "
                            + "is published on your relays, so other clients use it too."))
                    ]
                ]
            )
        ]
