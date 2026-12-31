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

    type Model = {
        /// The list as published: a change changes its "server" tags and keeps the rest
        List: PublishedList.Model
        /// The server being typed
        NewServer: string
        /// Why the server typed was not added
        Refusal: string option
    }

    type Msg =
        | UpdateNewServer of string
        | AddServer
        | RemoveServer of Uri
        | MakeDefault of Uri
        /// Info: the list as the event it is, in Event Info
        | ShowInfo of Opening
        /// From the app: a version of the account's list, from Ndk's store, a relay or here
        | ListReceived of Event
        /// From the app: the relays answered for the account's lists, or took too long
        | SearchEnded
        /// From the app: what the relays did with the list published from here
        | DeliveryChanged of string

    type ExternalMsg =
        | NoOp
        /// The list changed: App publishes it, dated at that time
        | ListChanged of tags: Tag list * content: string * publishedAt: DateTime
        /// The event of the list is to be shown in Event Info: the newest Ndk holds
        | InspectList of Opening

    let init () = {
        List = PublishedList.init ()
        NewServer = ""
        Refusal = None
    }

    /// What the list's head says
    let texts: PublishedList.Texts = {
        Title = "Media servers"
        Name = "list of media servers"
        InfoKey = "media-servers"
        Description =
            "Your Blossom servers (BUD-03), published on your relays: they keep the pictures and videos you "
            + "post. A picture pasted in a note goes to the default server, or, when it does not take it, to "
            + "the next one down the list. Other clients use the list too."
        NoList = "Your relays have no list of yours. The servers you add start one."
        Empty = "names no server."
        Broadcast = None }

    /// The servers, the default one first: an upload goes to it, or else to the next one that takes it
    let servers (model: Model) = Blossom.servers model.List.Tags

    /// Whether the account's list may still be on its way: until then, none is not "none"
    let isSearching (model: Model) = model.List.Status = AccountList.Searching

    let private change (servers: Uri list) (model: Model) =
        match PublishedList.change (Blossom.withServers servers model.List.Tags) model.List.Content model.List with
        | None -> model, NoOp
        | Some (list, publishedAt) -> { model with List = list; Refusal = None }, ListChanged (list.Tags, list.Content, publishedAt)

    let update (msg: Msg) (model: Model) : Model * ExternalMsg =
        match msg with
        // The box reports the text the model gave it too, as when a server added is cleared: that
        // must not clear a refusal
        | UpdateNewServer text when text = model.NewServer -> model, NoOp
        | UpdateNewServer text -> { model with NewServer = text; Refusal = None }, NoOp

        | AddServer ->
            match Blossom.parseServer model.NewServer with
            | None when model.NewServer.Trim() = "" -> model, NoOp
            | None ->
                { model with Refusal = Some "That is not a server's address: type its domain (blossom.example.com) or its https:// address." }, NoOp
            | Some server when servers model |> List.contains server ->
                { model with Refusal = Some "That server is in the list already." }, NoOp
            | Some server ->
                let changed, external = change (servers model @ [ server ]) model
                (if external = NoOp then changed else { changed with NewServer = "" }), external

        | RemoveServer server ->
            change (servers model |> List.filter ((<>) server)) model

        | MakeDefault server ->
            change (server :: (servers model |> List.filter ((<>) server))) model

        | ShowInfo opening ->
            if PublishedList.isPublished model.List then model, InspectList opening else model, NoOp

        | ListReceived event -> { model with List = PublishedList.receive event model.List }, NoOp

        | SearchEnded -> { model with List = PublishedList.searchEnded model.List }, NoOp

        | DeliveryChanged text -> { model with List = PublishedList.delivered text model.List }, NoOp

    /// The list and the box to add a server, laid out as Settings > Relays: the title with Info,
    /// what the list is, the box, then the list, its rows those of a list's own page (`EventLists`)
    /// with their buttons. `canPublish`: the account has its secret key here.
    let view (model: Model) (canPublish: bool) dispatch : IView =
        let blocked = PublishedList.whyNotEditable canPublish texts.Name model.List
        let editable = blocked.IsNone
        let servers = servers model
        ScrollViewer.create [
            ScrollViewer.verticalScrollBarVisibility Primitives.ScrollBarVisibility.Auto
            ScrollViewer.content (
                StackPanel.create [
                    StackPanel.orientation Orientation.Vertical
                    StackPanel.spacing 10.0
                    // Room for the scroll bar
                    StackPanel.margin (Thickness(0.0, 0.0, 16.0, 12.0))
                    StackPanel.children [
                        PublishedList.header texts servers.Length (PublishedList.isPublished model.List) (ShowInfo >> dispatch) ignore
                        Common.note Colors.muted (Some texts.Description)
                        // Right under the description: the lines after it, shown or not, cannot move it
                        PublishedList.addBox texts "Add" "Add a server: https://blossom.example.com" model.NewServer blocked
                            (UpdateNewServer >> dispatch) (fun () -> dispatch AddServer)
                        Common.note Colors.error model.Refusal
                        PublishedList.blockedNote blocked canPublish model.List.Status
                        PublishedList.statusNote texts servers.IsEmpty model.List
                        Common.note Colors.muted model.List.Delivery

                        EventLists.rows [
                            for index, server in List.indexed servers ->
                                EventLists.serverRow server (index = 0)
                                    (if editable then Some (fun () -> dispatch (MakeDefault server)) else None)
                                    (if editable then Some (fun () -> dispatch (RemoveServer server)) else None)
                        ]
                    ]
                ]
            )
        ]
