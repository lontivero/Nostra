namespace Nostra.Desktop

open System
open Nostra

/// One of the account's lists that hold items privately (NIP-51): its mute list (kind 10000) and
/// its bookmarks (kind 10003). Its public items are its tags, which anyone can read; its private
/// ones are tags in its content, encrypted for the account alone (`PrivateItems`). App reads them
/// with the account's secret key as the list arrives, and encrypts them again as it publishes a
/// change. What the app adds is private; items other clients made public stay public.
module PrivateList =

    /// The list's private items, as the app could read them
    type Private =
        /// Read with the account's key. An empty content holds none.
        | Read of Tag list
        /// The content holds some, and the account has no secret key here to read them
        | Sealed
        /// The account's key does not read them: the content is not what NIP-51 says
        | Unreadable of reason: string

    type Model = {
        /// The list's tags, as published: its public items, and the tags of other kinds, kept
        Public: Tag list
        Private: Private
        /// When the list shown was published; None while none is known
        PublishedAt: DateTime option
        /// The id of the list shown; None while it is a change made here, not signed yet
        PublishedId: EventId option
        Status: AccountList.Status
        /// What became of the list last published from here
        Delivery: string option
    }

    /// A change of the list, to publish: App encrypts its private tags for the account
    type Change = {
        Public: Tag list
        Private: Tag list
        PublishedAt: DateTime
    }

    let init () : Model = {
        Public = []
        Private = Read []
        PublishedAt = None
        PublishedId = None
        Status = AccountList.Searching
        Delivery = None
    }

    /// The private items read, none when they cannot be
    let privateTags (model: Model) =
        match model.Private with
        | Read tags -> tags
        | Sealed | Unreadable _ -> []

    /// Every tag of the list that can be read: the public ones, then the private ones
    let tags (model: Model) = model.Public @ privateTags model

    /// Whether the list holds an item publicly, where anyone can read it
    let isPublic (names: Tag -> bool) (model: Model) = model.Public |> List.exists names

    /// Whether the list can change: not while the account's own may still arrive, as the list
    /// published would replace it, nor while its private items cannot be read, as it would lose them
    let isEditable (model: Model) =
        model.Status = AccountList.Searched
        && match model.Private with
           | Read _ -> true
           | Sealed | Unreadable _ -> false

    /// Why the list cannot change now, if it cannot. `what` names it ("mute list", "bookmarks").
    /// `canPublish`: the account has its secret key here.
    let whyNotEditable (canPublish: bool) (what: string) (model: Model) =
        match PublishedList.whyBlocked canPublish what model.Status, model.Private with
        | Some reason, _ -> Some reason
        | None, Read _ -> None
        | None, Sealed -> Some $"Your {what} holds private items this account cannot read here."
        | None, Unreadable reason ->
            Some $"The private items of your {what} cannot be read ({reason}). It is not changed here, so as not to lose them."

    // The list is taken as published at once, so the next change is dated after it
    let private change (publicTags: Tag list) (privateTags': Tag list) (model: Model) =
        if not (isEditable model) || (publicTags = model.Public && privateTags' = privateTags model) then model, None
        else
            let publishedAt = Event.replacementTime DateTime.UtcNow model.PublishedAt
            { model with Public = publicTags; Private = Read privateTags'; PublishedAt = Some publishedAt; PublishedId = None; Delivery = None },
            Some { Public = publicTags; Private = privateTags'; PublishedAt = publishedAt }

    /// Adds an item, privately, at the end as NIP-51 says, unless the list holds it already
    /// (`names` tells its tags), publicly or not
    let add (tag: Tag) (names: Tag -> bool) (model: Model) =
        if tags model |> List.exists names then model, None
        else change model.Public (privateTags model @ [ tag ]) model

    /// Takes an item out, wherever the list holds it
    let remove (names: Tag -> bool) (model: Model) =
        change (model.Public |> List.filter (names >> not)) (privateTags model |> List.filter (names >> not)) model

    /// A version of the list, from Ndk's store, a relay or here, with its private items as App
    /// read them. Only a newer one replaces the list shown, as relays send outdated ones, or the
    /// same one read with a key given since.
    let receive (event: Event) (items: Private) (model: Model) =
        if AccountList.isNewer event model.PublishedAt model.PublishedId then
            { model with Public = event.Tags; Private = items; PublishedAt = Some event.CreatedAt; PublishedId = Some event.Id }
        elif model.PublishedId |> Option.exists (fun shown -> EventId.toHex shown = EventId.toHex event.Id) then
            match model.Private, items with
            | (Sealed | Unreadable _), Read _ -> { model with Private = items }
            | _ -> model
        else
            model

    /// The relays answered for the account's lists, or took too long
    let searchEnded (model: Model) = { model with Status = AccountList.Searched }
