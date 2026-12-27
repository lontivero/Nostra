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
        /// Info: the list as the event it is, in Event Info
        | ShowInfo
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
        /// The event of the list is to be shown in Event Info: the newest Ndk holds
        | InspectList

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

        | ShowInfo ->
            match model.Status with
            | Known (Some _) -> model, InspectList
            | _ -> model, NoOp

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

    // A line of text, hidden when there is none. Every child is always there: FuncUI matches
    // children by position, and a shift would make a new text box, which loses the focus.
    let private note (color: IBrush) (text: string option) : IView =
        // Not Attrs.caption, which has a foreground: of two, a patch keeps the first
        TextBlock.create (Attrs.wrappedText @ [
            TextBlock.fontSize FontSizes.small
            TextBlock.foreground color
            TextBlock.text (text |> Option.defaultValue "")
            TextBlock.isVisible text.IsSome
        ])

    /// The list and the box to add a server, laid out as Settings > Relays: the title with Info,
    /// what the list is, the box, then the list, its rows those of a list's own page (`EventLists`)
    /// with their buttons. `canPublish`: the account has its secret key here.
    let view (model: Model) (canPublish: bool) dispatch : IView =
        let editable = canPublish && isEditable model
        let published = match model.Status with Known (Some _) -> true | _ -> false
        ScrollViewer.create [
            ScrollViewer.verticalScrollBarVisibility Primitives.ScrollBarVisibility.Auto
            ScrollViewer.content (
                StackPanel.create [
                    StackPanel.orientation Orientation.Vertical
                    StackPanel.spacing 10.0
                    // Room for the scroll bar
                    StackPanel.margin (Thickness(0.0, 0.0, 16.0, 12.0))
                    StackPanel.children [
                        EventLists.settingsHeader (if published then $"Media servers ({model.Servers.Length})" else "Media servers") [
                            EventLists.infoButton "media-servers" published (fun () -> dispatch ShowInfo)
                        ]
                        note Colors.muted (Some (
                            "Your Blossom servers (BUD-03), published on your relays: they keep the pictures and videos you "
                            + "post. A picture pasted in a note goes to the default server, or, when it does not take it, to "
                            + "the next one down the list. Other clients use the list too."))

                        // Right under the description: the texts after it, shown or not, cannot move it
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
                                    TextBox.placeHolderText "Add a server: https://blossom.example.com"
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
                            | Known (Some published) when model.Servers.IsEmpty -> Some $"Your list, published {Common.fullDate published}, names no server."
                            | Known (Some published) -> Some $"Published {Common.fullDate published}."
                            | Known None -> None)

                        note Colors.muted model.Delivery

                        EventLists.rows [
                            for index, server in List.indexed model.Servers ->
                                EventLists.serverRow server (index = 0)
                                    (if editable then Some (fun () -> dispatch (MakeDefault server)) else None)
                                    (if editable then Some (fun () -> dispatch (RemoveServer server)) else None)
                        ]
                    ]
                ]
            )
        ]
