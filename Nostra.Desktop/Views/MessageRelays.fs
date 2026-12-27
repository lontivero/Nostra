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

/// The relays the account receives private messages on, in Settings > Relays: its list of them
/// (NIP-17, kind 10050), published on its relays. Others send it messages there and nowhere else,
/// and its own copies of what it sends go there: without the list, it can neither receive nor
/// send any. App fetches it with the account's profile, and publishes it again after each change.
module MessageRelays =

    type Model = {
        /// The list's tags, as published: a change adds or removes "relay" tags and keeps the rest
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
        /// What became of the list last published from here
        Delivery: string option
    }

    type Msg =
        | UpdateNewRelay of string
        | AddTyped
        | Remove of string
        | ShowRelay of string
        /// Info: the list as the event it is, in Event Info
        | ShowInfo
        /// From the app: a version of the account's list, from Ndk's store, a relay or here
        | ListReceived of Event
        /// From the app: the relays answered for the account's lists, or took too long
        | SearchEnded
        /// From the app: what the relays did with the list sent from here
        | DeliveryChanged of string

    type ExternalMsg =
        | NoOp
        /// The list changed: App publishes it, dated at that time
        | ListChanged of tags: Tag list * content: string * publishedAt: DateTime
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
        Delivery = None
    }

    /// Whether the list can be changed: not while the account's own may still arrive, as the list
    /// published would replace it
    let isEditable (model: Model) = model.Status = AccountList.Searched

    let relays (model: Model) = PrivateMessage.Relays.relays model.Tags

    /// What the app knows of the account's list: None while it looks for it and has none
    let known (model: Model) =
        match model.Status, model.PublishedAt with
        | AccountList.Searching, None -> None
        | _ -> Some (relays model)

    // The list is taken as published at once, so the next change is dated after it
    let private change (tags: Tag list) (model: Model) =
        if not (isEditable model) || tags = model.Tags then model, NoOp
        else
            let publishedAt = AccountList.publicationTime DateTime.UtcNow model.PublishedAt
            { model with Tags = tags; PublishedAt = Some publishedAt; Refusal = None; Delivery = None },
            ListChanged (tags, model.Content, publishedAt)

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
            | Some url when PrivateMessage.Relays.contains url model.Tags ->
                { model with Refusal = Some "That relay is in your list already." }, NoOp
            | Some url ->
                let changed, external = change (PrivateMessage.Relays.withRelay url model.Tags) model
                (if external = NoOp then changed else { changed with NewRelay = "" }), external

        | Remove url -> change (PrivateMessage.Relays.without url model.Tags) model

        | ShowRelay url -> model, OpenRelay url

        | ShowInfo ->
            if model.PublishedAt.IsSome then model, InspectList else model, NoOp

        | ListReceived event ->
            // Not an older version, from a relay that did not have the latest
            if AccountList.isNewer event model.PublishedAt then
                { model with Tags = event.Tags; Content = event.Content; PublishedAt = Some event.CreatedAt }, NoOp
            else
                model, NoOp

        | SearchEnded -> { model with Status = AccountList.Searched }, NoOp

        | DeliveryChanged text -> { model with Delivery = Some text }, NoOp

    // ---- View ----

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

    /// The list and the box to add a relay, laid out as "Your relays" is. `canPublish`: the account
    /// has its secret key here. `documentOf` gives a relay's information document (NIP-11), and
    /// `statusOf` how Ndk gets on with it.
    let view (model: Model) (canPublish: bool) (documentOf: string -> RelayDocument option) (statusOf: string -> RelayStatus) dispatch : IView =
        let editable = canPublish && isEditable model
        let relays = relays model
        StackPanel.create [
            StackPanel.orientation Orientation.Vertical
            StackPanel.spacing 10.0
            StackPanel.children [
                EventLists.settingsHeader (if model.PublishedAt.IsSome then $"Message relays ({relays.Length})" else "Message relays") [
                    EventLists.infoButton "message-relays" model.PublishedAt.IsSome (fun () -> dispatch ShowInfo)
                ]
                note Colors.muted (Some (
                    "Where you receive private messages (NIP-17), published on your relays. Others send you "
                    + "messages there and nowhere else, and the copies of what you send go there too, so that your "
                    + "other clients have them. Keep it small, 1 to 3 relays, preferably ones that serve messages "
                    + "only to whom they are for, after a login."))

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
                            TextBox.placeHolderText "Add a relay: wss://inbox.example.com"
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
                    else Some "This account has no secret key here: its list can be seen, not changed.")

                note Colors.muted (
                    match model.Status, model.PublishedAt with
                    | AccountList.Searching, None -> Some "Looking for your list on your relays…"
                    | AccountList.Searching, Some _ -> Some "Looking for a newer version of your list on your relays: it can be changed once they answer."
                    | AccountList.Searched, None -> Some "Your relays have no list of yours: no one can send you private messages. The relays you add start one."
                    | AccountList.Searched, Some published when relays.IsEmpty -> Some $"Your list, published {Common.fullDate published}, names no relay: no one can send you private messages."
                    | AccountList.Searched, Some published -> Some $"Published {Common.fullDate published}.")

                note Colors.warning (
                    if relays.Length > 3 then Some "NIP-17 advises 1 to 3 relays: each message to you is sent to every one of them."
                    else None)

                note Colors.muted model.Delivery

                EventLists.rows [
                    for url in relays ->
                        EventLists.messageRelayRow url (documentOf url) (Some (statusOf url)) (fun () -> dispatch (ShowRelay url))
                            (if editable then Some (fun () -> dispatch (Remove url)) else None)
                ]
            ]
        ]
