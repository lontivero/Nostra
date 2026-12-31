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

/// A list of relays the account publishes as "relay" tags (NIP-51), in Settings > Relays: the
/// relays it receives private messages on (NIP-17, kind 10050) and those it searches on (NIP-50,
/// kind 10007). App fetches each with the account's profile, and publishes it again after each
/// change. The lists work alike; `Texts` says what each one is for.
module RelayTagList =

    type Model = {
        /// The list as published: a change adds or removes "relay" tags and keeps the rest
        List: PublishedList.Model
        /// The relay being typed
        NewRelay: string
        /// Why the relay typed was not added
        Refusal: string option
    }

    type Msg =
        | UpdateNewRelay of string
        | AddTyped
        | Remove of string
        | ShowRelay of string * Opening
        /// Info: the list as the event it is, in Event Info
        | ShowInfo of Opening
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
        | OpenRelay of string * Opening
        /// The event of the list is to be shown in Event Info: the newest Ndk holds
        | InspectList of Opening

    let init () = {
        List = PublishedList.init ()
        NewRelay = ""
        Refusal = None
    }

    let relays (model: Model) = RelayTags.relays model.List.Tags

    /// What the app knows of the account's list: None while it looks for it and has none
    let known (model: Model) =
        match model.List.Status, model.List.PublishedAt with
        | AccountList.Searching, None -> None
        | _ -> Some (relays model)

    let private change (tags: Tag list) (model: Model) =
        match PublishedList.change tags model.List.Content model.List with
        | None -> model, NoOp
        | Some (list, publishedAt) -> { model with List = list; Refusal = None }, ListChanged (tags, list.Content, publishedAt)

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
            | Some url when RelayTags.contains url model.List.Tags ->
                { model with Refusal = Some "That relay is in your list already." }, NoOp
            | Some url ->
                let changed, external = change (RelayTags.withRelay url model.List.Tags) model
                (if external = NoOp then changed else { changed with NewRelay = "" }), external

        | Remove url -> change (RelayTags.without url model.List.Tags) model

        | ShowRelay (url, opening) -> model, OpenRelay (url, opening)

        | ShowInfo opening ->
            if PublishedList.isPublished model.List then model, InspectList opening else model, NoOp

        | ListReceived event -> { model with List = PublishedList.receive event model.List }, NoOp

        | SearchEnded -> { model with List = PublishedList.searchEnded model.List }, NoOp

        | DeliveryChanged text -> { model with List = PublishedList.delivered text model.List }, NoOp

    // ---- What each list says ----

    /// What a list's section says of it, besides its head
    type Texts = {
        List: PublishedList.Texts
        /// The relay the box suggests typing
        Example: string
        /// Advice for a list of that many relays
        Advice: int -> string option
        /// A NIP its relays must support, as their information documents (NIP-11) say
        Needs: int option
        /// The app keeps its relays connected, and each row shows how it gets on with it
        KeptConnected: bool
    }

    /// The relays the account receives private messages on (NIP-17, kind 10050)
    let messageRelays = {
        List = {
            Title = "Message relays"
            Name = "list of message relays"
            InfoKey = "message-relays"
            Description =
                "Where you receive private messages (NIP-17), published on your relays. Others send you "
                + "messages there and nowhere else, and the copies of what you send go there too, so that your "
                + "other clients have them. Keep it small, 1 to 3 relays, preferably ones that serve messages "
                + "only to whom they are for, after a login."
            NoList = "Your relays have no list of yours: no one can send you private messages. The relays you add start one."
            Empty = "names no relay: no one can send you private messages."
            Broadcast = None }
        Example = "wss://inbox.example.com"
        Advice = fun count ->
            if count > 3 then Some "NIP-17 advises 1 to 3 relays: each message to you is sent to every one of them." else None
        Needs = None
        KeptConnected = true }

    /// The relays the account searches on (NIP-51 kind 10007, NIP-50 search)
    let searchRelays = {
        List = {
            Title = "Search relays"
            Name = "list of search relays"
            InfoKey = "search-relays"
            Description =
                "Where Search looks for notes and people by what they say (NIP-50), published on your relays so "
                + "that your other clients search there too. Only relays that support search can answer."
            NoList = "Your relays have no list of yours. The relays you add start one."
            Empty = "names no relay."
            Broadcast = None }
        Example = "wss://search.example.com"
        Advice = fun count ->
            if count > 10 then Some "Each search goes to every relay of the list: a few relays are enough." else None
        Needs = Some 50
        // Connected for a search only
        KeptConnected = false }

    // ---- View ----

    /// The relays of the list whose information document does not list the NIP it needs. A relay
    /// whose document has not come, or failed, is not named.
    let private lacking (texts: Texts) (documentOf: string -> RelayDocument option) (relays: string list) =
        match texts.Needs with
        | None -> []
        | Some nip ->
            relays
            |> List.filter (fun url ->
                match documentOf url with
                | Some (DocumentLoaded (document, _)) -> not (document.SupportedNips |> List.contains nip)
                | _ -> false)

    /// The list and the box to add a relay, laid out as "Your relays" is. `canPublish`: the account
    /// has its secret key here. `documentOf` gives a relay's information document (NIP-11), and
    /// `statusOf` how Ndk gets on with it.
    let view (texts: Texts) (model: Model) (canPublish: bool) (documentOf: string -> RelayDocument option) (statusOf: string -> RelayStatus) dispatch : IView =
        let blocked = PublishedList.whyNotEditable canPublish texts.List.Name model.List
        let relays = relays model
        StackPanel.create [
            StackPanel.orientation Orientation.Vertical
            StackPanel.spacing 10.0
            StackPanel.children [
                PublishedList.header texts.List relays.Length (PublishedList.isPublished model.List) (ShowInfo >> dispatch) ignore
                Common.note Colors.muted (Some texts.List.Description)
                // Right under the description: the lines after it, shown or not, cannot move it
                PublishedList.addBox texts.List "Add" $"Add a relay: {texts.Example}" model.NewRelay blocked
                    (UpdateNewRelay >> dispatch) (fun () -> dispatch AddTyped)
                Common.note Colors.error model.Refusal
                PublishedList.blockedNote blocked canPublish model.List.Status
                PublishedList.statusNote texts.List relays.IsEmpty model.List
                Common.note Colors.warning (texts.Advice relays.Length)
                Common.note Colors.warning (
                    match lacking texts documentOf relays, texts.Needs with
                    | [], _ | _, None -> None
                    | lacking, Some nip ->
                        let names = String.Join(", ", lacking |> List.map Common.relayHost)
                        Some $"{names}: its information document does not list NIP-{nip}, which this list needs. It may not answer.")
                Common.note Colors.muted model.List.Delivery

                EventLists.rows [
                    for url in relays ->
                        EventLists.listedRelayRow url (documentOf url) (if texts.KeptConnected then Some (statusOf url) else None) (fun opening -> dispatch (ShowRelay (url, opening)))
                            (if blocked.IsNone then Some (fun () -> dispatch (Remove url)) else None)
                ]
            ]
        ]
