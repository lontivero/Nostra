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

/// The account's own relays, in Settings > Relays: its relay list (NIP-65, kind 10002), published
/// on its relays. Other clients go by it to find what the account posts (its write relays) and to
/// send it what mentions it (its read relays); Ndk keeps them connected for the account. App
/// fetches it with the account's profile, and publishes the whole list again after each change.
module AccountRelays =

    type Model = {
        /// The list as published: a change adds, changes or removes "r" tags and keeps the rest
        List: PublishedList.Model
        /// The relay being typed
        NewRelay: string
        /// Why the relay typed was not added
        Refusal: string option
        /// The relay last removed, with the tags that listed it, to add it again
        Removed: (string * Tag list) option
    }

    type Msg =
        | UpdateNewRelay of string
        | AddTyped
        /// From a relay's page too: the relay, to read and write
        | Add of string
        | SetUsage of string * RelayUsage
        | Remove of string
        | AddAgain
        | ShowRelay of string * Opening
        | Broadcast
        /// Info: the list as the event it is, in Event Info
        | ShowInfo of Opening
        /// From the app: a version of the account's list, from Ndk's store, a relay or here
        | ListReceived of Event
        /// From the app: the relays answered for the account's list, or took too long
        | SearchEnded
        /// From the app: what the relays did with the list sent from here
        | DeliveryChanged of string

    type ExternalMsg =
        | NoOp
        /// The list changed: App publishes it, dated at that time
        | ListChanged of tags: Tag list * content: string * publishedAt: DateTime
        /// App sends the list again, as it was published, to the shared relays and the account's
        | BroadcastList
        /// A relay of the list was clicked: its page is wanted, in Home
        | OpenRelay of string * Opening
        /// The event of the list is to be shown in Event Info: the newest Ndk holds
        | InspectList of Opening

    let init () = {
        List = PublishedList.init ()
        NewRelay = ""
        Refusal = None
        Removed = None
    }

    /// What the list's head says
    let texts: PublishedList.Texts = {
        Title = "Your relays"
        Name = "relay list"
        InfoKey = "relays"
        Description =
            "Your relay list (NIP-65), published on your relays. Other clients go by it: they look for what you post "
            + "on your Write relays, and send what mentions you to your Read relays. The app keeps them connected "
            + "for this account, besides the shared relays."
        NoList = "Your relays have no relay list of yours. The relays you add start one."
        Empty = "names no relay."
        Broadcast =
            Some "Send your relay list again, as it was published, to the shared relays and to the relays it names: those that lost it or never had it get it." }

    /// Why the list cannot be changed now, if it cannot: a relay's page says it on its button
    let whyNotEditable (canPublish: bool) (model: Model) =
        PublishedList.whyNotEditable canPublish texts.Name model.List

    let relays (model: Model) = RelayList.relays model.List.Tags

    // The relay last removed is forgotten once in the list again
    let private change (tags: Tag list) (model: Model) =
        match PublishedList.change tags model.List.Content model.List with
        | None -> model, NoOp
        | Some (list, publishedAt) ->
            let removed = model.Removed |> Option.filter (fun (url, _) -> not (RelayList.contains url tags))
            { model with List = list; Refusal = None; Removed = removed },
            ListChanged (tags, list.Content, publishedAt)

    // The tags with a relay added: as it was listed when it was just removed, or else to read and write
    let private addedTags (url: string) (model: Model) =
        match model.Removed with
        | Some (removed, tags) when RelayList.contains url [ RelayList.tagOf removed ReadWrite ] && not (RelayList.contains url model.List.Tags) ->
            model.List.Tags @ tags
        | _ when RelayList.contains url model.List.Tags -> model.List.Tags
        | _ -> RelayList.withRelay url ReadWrite model.List.Tags

    let update (msg: Msg) (model: Model) : Model * ExternalMsg =
        match msg with
        // The box reports the text the model gave it too, as when a relay added is cleared: that
        // must not clear a refusal
        | UpdateNewRelay text when text = model.NewRelay -> model, NoOp
        | UpdateNewRelay text -> { model with NewRelay = text; Refusal = None }, NoOp

        | AddTyped ->
            match RelayList.parseUrl model.NewRelay with
            | None when model.NewRelay.Trim() = "" -> model, NoOp
            | None ->
                { model with Refusal = Some "That is not a relay's address: type its domain (relay.example.com) or its wss:// address." }, NoOp
            | Some url when RelayList.contains url model.List.Tags ->
                { model with Refusal = Some "That relay is in your list already." }, NoOp
            | Some url ->
                let changed, external = change (addedTags url model) model
                (if external = NoOp then changed else { changed with NewRelay = "" }), external

        | Add url ->
            change (addedTags url model) model

        | SetUsage (url, usage) ->
            if RelayList.contains url model.List.Tags then change (RelayList.withRelay url usage model.List.Tags) model
            else model, NoOp

        | Remove url ->
            let removed = model.List.Tags |> List.filter (fun tag -> RelayList.contains url [ tag ])
            let changed, external = change (RelayList.without url model.List.Tags) model
            (if external = NoOp then changed else { changed with Removed = Some (url, removed) }), external

        | AddAgain ->
            match model.Removed with
            | Some (url, _) when RelayList.contains url model.List.Tags -> { model with Removed = None }, NoOp
            | Some (url, _) -> change (addedTags url model) model
            | None -> model, NoOp

        | ShowRelay (url, opening) -> model, OpenRelay (url, opening)

        | ShowInfo opening ->
            if PublishedList.isPublished model.List then model, InspectList opening else model, NoOp

        | Broadcast ->
            if PublishedList.isPublished model.List then model, BroadcastList else model, NoOp

        | ListReceived event -> { model with List = PublishedList.receive event model.List }, NoOp

        | SearchEnded -> { model with List = PublishedList.searchEnded model.List }, NoOp

        | DeliveryChanged text -> { model with List = PublishedList.delivered text model.List }, NoOp

    // ---- View ----

    let private reads = function ReadWrite | ReadOnly -> true | WriteOnly -> false
    let private writes = function ReadWrite | WriteOnly -> true | ReadOnly -> false

    /// What the list lacks, or has too much of
    let private advice (relays: RelayList.Relay list) =
        let writing = relays |> List.filter (_.Usage >> writes) |> List.length
        let reading = relays |> List.filter (_.Usage >> reads) |> List.length
        if relays.IsEmpty then None
        elif writing = 0 then Some "No relay is marked Write: others do not know where to find what you post."
        elif reading = 0 then Some "No relay is marked Read: others do not know where to send what mentions you."
        elif writing > 4 || reading > 4 then
            Some "NIP-65 advises 2 to 4 relays of each kind: others connect to each of them to find what you post or to reach you."
        else None

    /// The list and the box to add a relay, laid out as Settings > Media is. `canPublish`: the
    /// account has its secret key here. `documentOf` gives a relay's information document (NIP-11),
    /// and `statusOf` how Ndk gets on with it.
    let view (model: Model) (canPublish: bool) (documentOf: string -> RelayDocument option) (statusOf: string -> RelayStatus) dispatch : IView =
        let blocked = whyNotEditable canPublish model
        let editable = blocked.IsNone
        let relays = relays model
        StackPanel.create [
            StackPanel.orientation Orientation.Vertical
            StackPanel.spacing 10.0
            StackPanel.children [
                PublishedList.header texts relays.Length (PublishedList.isPublished model.List) (ShowInfo >> dispatch) (fun () -> dispatch Broadcast)
                Common.note Colors.muted (Some texts.Description)
                // Right under the description: the lines after it, shown or not, cannot move it
                PublishedList.addBox texts "Add" "Add a relay: wss://relay.example.com" model.NewRelay blocked
                    (UpdateNewRelay >> dispatch) (fun () -> dispatch AddTyped)
                Common.note Colors.error model.Refusal
                PublishedList.blockedNote blocked canPublish model.List.Status
                PublishedList.statusNote texts relays.IsEmpty model.List
                Common.note Colors.warning (advice relays)
                // The relay last removed, until it is added again or the page changes
                PublishedList.undoLine
                    (match model.Removed with
                     | Some (url, _) when editable && not (RelayList.contains url model.List.Tags) -> Some $"You removed {Common.relayHost url}."
                     | _ -> None)
                    "Add again" (fun () -> dispatch AddAgain)
                Common.note Colors.muted model.List.Delivery

                // The rows of a list's own page (ListPage.fs), with their buttons where the list can change
                EventLists.rows [
                    for relay in relays ->
                        let url = relay.Url
                        EventLists.relayRow relay (documentOf url) (Some (statusOf url)) (fun opening -> dispatch (ShowRelay (url, opening)))
                            (if editable then Some (fun usage -> dispatch (SetUsage (url, usage))) else None)
                            (if editable then Some (fun () -> dispatch (Remove url)) else None)
                ]
            ]
        ]
