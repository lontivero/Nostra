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
        /// The list's tags, as published: a change adds, changes or removes "r" tags and keeps the rest
        Tags: Tag list
        /// The list's content, kept as it is
        Content: string
        /// When the list shown was published; None while none is known
        PublishedAt: DateTime option
        Status: AccountList.Status
        /// The relay being typed
        NewRelay: string
        /// Why the relay typed was not added
        Refusal: string option
        /// The relay last removed, with the tags that listed it, to add it again
        Removed: (string * Tag list) option
        /// What became of the list last published or broadcast from here
        Delivery: string option
    }

    type Msg =
        | UpdateNewRelay of string
        | AddTyped
        /// From a relay's page too: the relay, to read and write
        | Add of string
        | SetUsage of string * RelayUsage
        | Remove of string
        | AddAgain
        | ShowRelay of string
        | Broadcast
        /// Info: the list as the event it is, in Event Info
        | ShowInfo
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
        | OpenRelay of string
        /// The event of the list is to be shown in Event Info: the newest Ndk holds
        | InspectList

    let init () = {
        Tags = []
        Content = ""
        PublishedAt = None
        Status = AccountList.Searching
        NewRelay = ""
        Refusal = None
        Removed = None
        Delivery = None
    }

    /// Whether the list can be changed: not while the account's own may still arrive, as the list
    /// published would replace it
    let isEditable (model: Model) = model.Status = AccountList.Searched

    /// Why the list cannot be changed now, if it cannot: a relay's page says it on its button
    let whyNotEditable (canPublish: bool) (model: Model) =
        if not canPublish then Some "This account has no secret key here: its relay list cannot be changed."
        elif not (isEditable model) then Some "Looking for your relay list on your relays: it can be changed once they answer."
        else None

    let relays (model: Model) = RelayList.relays model.Tags

    // The list is taken as published at once, so the next change is dated after it. The relay
    // last removed is forgotten once in the list again, however.
    let private change (tags: Tag list) (model: Model) =
        if not (isEditable model) || tags = model.Tags then model, NoOp
        else
            let publishedAt = AccountList.publicationTime DateTime.UtcNow model.PublishedAt
            let removed = model.Removed |> Option.filter (fun (url, _) -> not (RelayList.contains url tags))
            { model with Tags = tags; PublishedAt = Some publishedAt; Refusal = None; Delivery = None; Removed = removed },
            ListChanged (tags, model.Content, publishedAt)

    // The tags with a relay added: as it was listed when it was just removed, or else to read and write
    let private addedTags (url: string) (model: Model) =
        match model.Removed with
        | Some (removed, tags) when RelayList.contains url [ RelayList.tagOf removed ReadWrite ] && not (RelayList.contains url model.Tags) ->
            model.Tags @ tags
        | _ when RelayList.contains url model.Tags -> model.Tags
        | _ -> RelayList.withRelay url ReadWrite model.Tags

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
            | Some url when RelayList.contains url model.Tags ->
                { model with Refusal = Some "That relay is in your list already." }, NoOp
            | Some url ->
                let changed, external = change (addedTags url model) model
                (if external = NoOp then changed else { changed with NewRelay = "" }), external

        | Add url ->
            change (addedTags url model) model

        | SetUsage (url, usage) ->
            if RelayList.contains url model.Tags then change (RelayList.withRelay url usage model.Tags) model
            else model, NoOp

        | Remove url ->
            let removed = model.Tags |> List.filter (fun tag -> RelayList.contains url [ tag ])
            let changed, external = change (RelayList.without url model.Tags) model
            (if external = NoOp then changed else { changed with Removed = Some (url, removed) }), external

        | AddAgain ->
            match model.Removed with
            | Some (url, _) when RelayList.contains url model.Tags -> { model with Removed = None }, NoOp
            | Some (url, _) -> change (addedTags url model) model
            | None -> model, NoOp

        | ShowRelay url -> model, OpenRelay url

        | ShowInfo ->
            if model.PublishedAt.IsSome then model, InspectList else model, NoOp

        | Broadcast ->
            if model.PublishedAt.IsSome then model, BroadcastList else model, NoOp

        | ListReceived event ->
            // Not an older version, from a relay that did not have the latest
            if AccountList.isNewer event model.PublishedAt then
                { model with Tags = event.Tags; Content = event.Content; PublishedAt = Some event.CreatedAt }, NoOp
            else
                model, NoOp

        | SearchEnded -> { model with Status = AccountList.Searched }, NoOp

        | DeliveryChanged text -> { model with Delivery = Some text }, NoOp

    // ---- View ----

    let private reads = function ReadWrite | ReadOnly -> true | WriteOnly -> false
    let private writes = function ReadWrite | WriteOnly -> true | ReadOnly -> false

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
        let editable = canPublish && isEditable model
        let relays = relays model
        StackPanel.create [
            StackPanel.orientation Orientation.Vertical
            StackPanel.spacing 10.0
            StackPanel.children [
                EventLists.settingsHeader (if model.PublishedAt.IsSome then $"Your relays ({relays.Length})" else "Your relays") [
                    EventLists.infoButton "relays" model.PublishedAt.IsSome (fun () -> dispatch ShowInfo)
                    Button.create [
                        Button.content "Broadcast"
                        Button.isEnabled model.PublishedAt.IsSome
                        Builder.AttrBuilder<Button>.CreateProperty<bool>(ToolTip.ShowOnDisabledProperty, true, ValueNone)
                        ToolTip.tip (
                            if model.PublishedAt.IsSome then
                                "Send your relay list again, as it was published, to the shared relays and to the relays it names: those that lost it or never had it get it."
                            else
                                "There is no relay list of yours to send.")
                        Button.onClick (fun _ -> dispatch Broadcast)
                    ]
                ]
                note Colors.muted (Some (
                    "Your relay list (NIP-65), published on your relays. Other clients go by it: they look for what you post "
                    + "on your Write relays, and send what mentions you to your Read relays. The app keeps them connected "
                    + "for this account, besides the shared relays."))

                // Right under the description: the texts after it, shown or not, cannot move it
                DockPanel.create [
                    DockPanel.children [
                        Button.create [
                            Button.dock Dock.Right
                            Button.content "Add"
                            Button.margin (Thickness(10.0, 0.0, 0.0, 0.0))
                            Button.isEnabled (editable && model.NewRelay.Trim() <> "")
                            Button.onClick (fun _ -> dispatch AddTyped)
                        ]
                        TextBox.create [
                            TextBox.placeHolderText "Add a relay: wss://relay.example.com"
                            TextBox.text model.NewRelay
                            TextBox.isEnabled editable
                            TextBox.onTextChanged (UpdateNewRelay >> dispatch)
                            TextBox.onKeyDown (fun e ->
                                if e.Key = Avalonia.Input.Key.Enter then
                                    dispatch AddTyped)
                        ]
                    ]
                ]
                note Colors.error model.Refusal

                note Colors.warning (
                    if canPublish then None
                    else Some "This account has no secret key here: its list can be seen and broadcast, not changed.")

                note Colors.muted (
                    match model.Status, model.PublishedAt with
                    | AccountList.Searching, None -> Some "Looking for your relay list on your relays…"
                    | AccountList.Searching, Some _ -> Some "Looking for a newer version of your list on your relays: it can be changed once they answer."
                    | AccountList.Searched, None -> Some "Your relays have no relay list of yours. The relays you add start one."
                    | AccountList.Searched, Some published when relays.IsEmpty -> Some $"Your list, published {Common.fullDate published}, names no relay."
                    | AccountList.Searched, Some published -> Some $"Published {Common.fullDate published}.")

                note Colors.warning (advice relays)

                // The relay last removed, until it is added again or the page changes
                DockPanel.create [
                    DockPanel.isVisible (editable && model.Removed |> Option.exists (fun (url, _) -> not (RelayList.contains url model.Tags)))
                    DockPanel.children [
                        Button.create [
                            Button.dock Dock.Right
                            Button.content "Add again"
                            Button.padding (Thickness(10.0, 4.0))
                            Button.onClick (fun _ -> dispatch AddAgain)
                        ]
                        TextBlock.create (Attrs.caption @ Attrs.ellipsisText @ [
                            TextBlock.verticalAlignment VerticalAlignment.Center
                            TextBlock.text (
                                match model.Removed with
                                | Some (url, _) -> $"You removed {Common.relayHost url}."
                                | None -> "")
                        ])
                    ]
                ]

                note Colors.muted model.Delivery

                // The rows of a list's own page (ListPage.fs), with their buttons where the list can change
                EventLists.rows [
                    for relay in relays ->
                        let url = relay.Url
                        EventLists.relayRow relay (documentOf url) (Some (statusOf url)) (fun () -> dispatch (ShowRelay url))
                            (if editable then Some (fun usage -> dispatch (SetUsage (url, usage))) else None)
                            (if editable then Some (fun () -> dispatch (Remove url)) else None)
                ]
            ]
        ]
