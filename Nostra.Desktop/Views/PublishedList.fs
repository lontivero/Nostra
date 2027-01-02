namespace Nostra.Desktop

open System
open Avalonia
open Avalonia.Controls
open Avalonia.FuncUI.DSL
open Avalonia.FuncUI.Types
open Avalonia.Layout
open Nostra
open Styles

/// One of the account's lists that Settings shows and changes, a replaceable event (NIP-01) of
/// its own: its follow list, relay list, lists of message relays, search relays and media
/// servers, and its profile. Other clients go by the same event, so a change publishes all of it
/// again: the tags of its items change, and its other tags and its content stay as published.
/// App fetches each with the account's profile. The lists that hold items privately, the mute
/// list and bookmarks, are `PrivateList`s; they share this module's view.
module PublishedList =

    type Model = {
        /// Its tags, as published
        Tags: Tag list
        /// Its content, as published
        Content: string
        /// When the version shown was published; None while none is known
        PublishedAt: DateTime option
        /// The id of the version shown; None while it is a change made here, not signed yet
        PublishedId: EventId option
        Status: AccountList.Status
        /// What became of the version last published or broadcast from here
        Delivery: string option
    }

    let init () : Model = {
        Tags = []
        Content = ""
        PublishedAt = None
        PublishedId = None
        Status = AccountList.Searching
        Delivery = None
    }

    /// Whether a version of the list is known: Info shows it, Broadcast sends it again
    let isPublished (model: Model) = model.PublishedAt.IsSome

    /// Whether the list can change: not while the account's own may still arrive, as the list
    /// published would replace it, losing what another client changed there
    let isEditable (model: Model) = model.Status = AccountList.Searched

    /// Why one of the account's lists cannot change now, if it cannot: the account cannot sign
    /// here (no secret key, or locked), or its relays have not answered for the list yet. `name`
    /// says what the list is ("follow list").
    let whyBlocked (signing: Signing) (name: string) (status: AccountList.Status) =
        if not (Signing.isReady signing) then Common.needsSecretKey signing $"change its {name}"
        elif status = AccountList.Searching then Some $"Looking for your {name} on your relays: it can be changed once they answer."
        else None

    let whyNotEditable (signing: Signing) (name: string) (model: Model) =
        whyBlocked signing name model.Status

    /// The list with these tags and content, and the date it is published at: taken as published
    /// at once, so the next change is dated after it. None when it cannot change, or nothing changes.
    let change (tags: Tag list) (content: string) (model: Model) : (Model * DateTime) option =
        if not (isEditable model) || (tags = model.Tags && content = model.Content) then None
        else
            let publishedAt = Event.replacementTime DateTime.UtcNow model.PublishedAt
            Some ({ model with Tags = tags; Content = content; PublishedAt = Some publishedAt; PublishedId = None; Delivery = None }, publishedAt)

    /// A version of the list, from Ndk's store, a relay or here. Only a newer one replaces the one
    /// shown: relays send outdated ones.
    let receive (event: Event) (model: Model) =
        if AccountList.isNewer event model.PublishedAt model.PublishedId then
            { model with Tags = event.Tags; Content = event.Content; PublishedAt = Some event.CreatedAt; PublishedId = Some event.Id }
        else
            model

    /// The version made here, as it was signed: the list learns its id, which a deletion names.
    /// Its tags are not compared: signing adds the client's and proof of work's.
    let signed (event: Event) (model: Model) =
        if model.PublishedAt = Some event.CreatedAt && model.PublishedId.IsNone then { model with PublishedId = Some event.Id }
        else model

    /// The relays answered for the account's lists, or took too long
    let searchEnded (model: Model) = { model with Status = AccountList.Searched }

    /// What the relays did with the version sent from here
    let delivered (text: string) (model: Model) = { model with Delivery = Some text }

    // ---- View: the head of a list in Settings, the same for each ----

    /// What a list's head says of it
    type Texts = {
        /// Its title, followed by the count of its items once a version is known
        Title: string
        /// What it is, in a sentence: "follow list"
        Name: string
        /// What its Info shows: FuncUI keeps the handler a button was created with
        InfoKey: string
        /// What it is and what it is for, under the title
        Description: string
        /// What it says when the account's relays have none
        NoList: string
        /// What it says when it holds nothing, after "Your list, published (date), ": "follows no one."
        Empty: string
        /// Broadcast's tip: where it sends the list again. None: the list has no Broadcast.
        Broadcast: string option
    }

    /// Its title, with the count of its items once a version is known (`published`), then Info and,
    /// where the list has one, Broadcast
    let header (texts: Texts) (count: int) (published: bool) (onInfo: Opening -> unit) (onBroadcast: unit -> unit) : IView =
        EventLists.settingsHeader (if published then $"{texts.Title} ({count})" else texts.Title) [
            EventLists.infoButton texts.InfoKey published onInfo
            match texts.Broadcast with
            | Some tip ->
                Button.create [
                    Button.content "Broadcast"
                    yield! Common.blockedBy (if published then None else Some $"There is no {texts.Name} of yours to send.") tip
                    Button.onClick (fun _ -> onBroadcast ())
                ]
            | None -> ()
        ]

    /// The box to add an item, and its button (`action`: "Add", "Follow"), which Enter presses
    /// too. Disabled while the list cannot change (`blocked`), the button with the reason.
    let addBox (texts: Texts) (action: string) (placeholder: string) (text: string) (blocked: string option) (onText: string -> unit) (onAdd: unit -> unit) : IView =
        DockPanel.create [
            DockPanel.children [
                Button.create [
                    Button.dock Dock.Right
                    Button.content action
                    Button.margin (Thickness(10.0, 0.0, 0.0, 0.0))
                    yield! Common.blockedUntil blocked (text.Trim() <> "") $"Publish your {texts.Name} again, with it."
                    Button.onClick (fun _ -> onAdd ())
                ]
                TextBox.create [
                    TextBox.placeHolderText placeholder
                    TextBox.text text
                    TextBox.isEnabled blocked.IsNone
                    TextBox.onTextChanged onText
                    TextBox.onKeyDown (fun e ->
                        if e.Key = Avalonia.Input.Key.Enter then
                            onAdd ())
                ]
            ]
        ]

    /// Why the list cannot change (`blocked`), in a line, unless the status line says it already:
    /// that the relays have not answered yet
    let blockedNote (blocked: string option) (signing: Signing) (status: AccountList.Status) : IView =
        Common.note Colors.warning (if Signing.isReady signing && status = AccountList.Searching then None else blocked)

    /// What the app knows of the list: whether its relays answered, and when it was published or
    /// that they have none
    let statusText (texts: Texts) (isEmpty: bool) (status: AccountList.Status) (publishedAt: DateTime option) =
        match status, publishedAt with
        | AccountList.Searching, None -> $"Looking for your {texts.Name} on your relays…"
        | AccountList.Searching, Some _ -> "Looking for a newer version of your list on your relays: it can be changed once they answer."
        | AccountList.Searched, None -> texts.NoList
        | AccountList.Searched, Some published when isEmpty -> $"Your list, published {Common.fullDate published}, {texts.Empty}"
        | AccountList.Searched, Some published -> $"Published {Common.fullDate published}."

    let statusNote (texts: Texts) (isEmpty: bool) (model: Model) : IView =
        Common.note Colors.muted (Some (statusText texts isEmpty model.Status model.PublishedAt))

    /// The item last taken out (`text` says which), until it is back or the page changes, with
    /// the button (`action`) that puts it back
    let undoLine (text: string option) (action: string) (onClick: unit -> unit) : IView =
        DockPanel.create [
            DockPanel.isVisible text.IsSome
            DockPanel.children [
                Button.create [
                    Button.dock Dock.Right
                    Button.content action
                    Button.padding (Thickness(10.0, 4.0))
                    Button.onClick (fun _ -> onClick ())
                ]
                TextBlock.create (Attrs.caption @ Attrs.ellipsisText @ [
                    TextBlock.verticalAlignment VerticalAlignment.Center
                    TextBlock.text (text |> Option.defaultValue "")
                ])
            ]
        ]
