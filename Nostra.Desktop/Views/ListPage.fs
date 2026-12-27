namespace Nostra.Desktop

open System
open System.Runtime.CompilerServices
open Avalonia
open Avalonia.Controls
open Avalonia.Controls.Primitives
open Avalonia.FuncUI
open Avalonia.FuncUI.DSL
open Avalonia.FuncUI.Types
open Avalonia.Layout
open Nostra
open Nostra.Desktop.Store
open Styles

/// A list an author published, shown as it reads, on a page of its own over the author's page:
/// the accounts a follow list follows (NIP-02), the relays of a relay list (NIP-65) or the servers
/// of a list of media servers (BUD-03), with the rows Settings draws the account's with
/// (`EventLists`), without their buttons. Info in the Events of an author's page opens it, and its
/// own Info shows the event as it was signed (Event Info).
module ListPage =

    // Reading a key checks it is a point of the curve, which is slow: a list is read once
    let private followLists = ConditionalWeakTable<string, FollowList.Follow list>()

    /// The accounts a follow list (kind 3) follows, as the list writes them; none for another kind
    let followsOf (event: FeedEvent) =
        if event.Kind <> Kind.Contacts then []
        else
            followLists.GetValue(event.RawJson, fun _ ->
                EventInfo.signedEvent event |> Option.map (_.Tags >> FollowList.follows) |> Option.defaultValue [])

    /// The relays a relay list (kind 10002) names; none for another kind
    let relaysOf (event: FeedEvent) =
        if event.Kind <> Kind.RelayList then []
        else EventInfo.signedEvent event |> Option.map (_.Tags >> RelayList.relays) |> Option.defaultValue []

    /// The servers a list of media servers (kind 10063) names, the default one first; none for
    /// another kind
    let serversOf (event: FeedEvent) =
        if event.Kind <> Kind.BlossomServerList then []
        else EventInfo.signedEvent event |> Option.map Blossom.serversOf |> Option.defaultValue []

    /// How many follows have their profiles asked for, for their names and pictures: the newest,
    /// which come first. A follow list can name thousands; the others show their npub.
    let profilesWanted = 200

    /// The follows whose profiles are asked for when the page opens
    let followsWanted (event: FeedEvent) =
        followsOf event |> List.rev |> List.truncate profilesWanted |> List.map _.Author

    type Model = {
        /// The list, as Ndk holds it: a newer version that arrives later does not replace it
        Event: FeedEvent
        /// What a follow list is filtered by
        Filter: string
    }

    type Msg =
        | Back
        | FilterFollows of string

    type ExternalMsg =
        | NoOp
        | Close

    let init (event: FeedEvent) = { Event = event; Filter = "" }

    let isShowing (eventId: EventId) (model: Model) =
        EventId.toBytes model.Event.Id = EventId.toBytes eventId

    let update (msg: Msg) (model: Model) : Model * ExternalMsg =
        match msg with
        | Back -> model, Close
        | FilterFollows text -> { model with Filter = text }, NoOp

    // ---- View ----

    // A line under the title, docked at the top
    let private note (text: string) : IView =
        TextBlock.create (Attrs.caption @ Attrs.wrappedText @ [
            TextBlock.dock Dock.Top
            TextBlock.margin (Spacing.bottom 10.0)
            TextBlock.text text
        ])

    let private accounts n = if n = 1 then "1 account" else $"{n} accounts"

    // Back, the kind of list, and Info, which shows the event as it was signed
    let private header (event: FeedEvent) feedDispatch dispatch : IView =
        DockPanel.create [
            DockPanel.dock Dock.Top
            DockPanel.margin (Spacing.bottom 10.0)
            DockPanel.children [
                Common.backButton (fun () -> dispatch Back)
                Border.create [
                    Border.dock Dock.Right
                    Border.child (EventLists.infoButton (EventId.toHex event.Id) true (fun () -> feedDispatch (Feed.ViewEventInfo event)))
                ]
                TextBlock.create (Attrs.subheading @ Attrs.ellipsisText @ [
                    TextBlock.verticalAlignment VerticalAlignment.Center
                    TextBlock.text (Feed.kindName event.Kind)
                ])
            ]
        ]

    // Whose list it is, which opens their page, and when they published it
    let private authorLine (store: DomainStore) (feed: Feed.Model) (event: FeedEvent) feedDispatch : IView =
        let profile = Feed.profileOf store feed event.Author
        let openAuthor () = feedDispatch (Feed.ViewAuthor event.Author)
        DockPanel.create [
            DockPanel.dock Dock.Top
            DockPanel.margin (Spacing.bottom 10.0)
            DockPanel.children [
                Border.create (Common.opensOnClick (AuthorId.toHex event.Author) openAuthor @ [
                    Border.dock Dock.Left
                    Border.margin (Thickness(0.0, 0.0, 10.0, 0.0))
                    Border.child (EventLists.avatar (Feed.follows feed event.Author) 40.0 event.Author profile)
                ])
                TextBlock.create (Attrs.tinyText @ [
                    TextBlock.dock Dock.Right
                    TextBlock.verticalAlignment VerticalAlignment.Center
                    Common.ageText event.CreatedAt
                    ToolTip.tip $"Published {Common.fullDate event.CreatedAt}"
                ])
                StackPanel.create [
                    StackPanel.verticalAlignment VerticalAlignment.Center
                    StackPanel.children [
                        TextBlock.create (Attrs.ellipsisText @ [
                            TextBlock.fontWeight Avalonia.Media.FontWeight.SemiBold
                            TextBlock.text (EventLists.displayName event.Author profile)
                        ])
                        TextBlock.create (Attrs.caption @ Attrs.ellipsisText @ [
                            TextBlock.text (EventLists.addressOf profile |> Option.defaultWith (fun () -> Shareable.encodeNpub event.Author))
                        ])
                    ]
                ]
            ]
        ]

    // The rows, filling the rest of the page, as far as the rows leave room for its scroll bar
    let private scrolling (content: IView) : IView =
        ScrollViewer.create [
            ScrollViewer.margin (Thickness(0.0, 0.0, -EventLists.rowRoom, 0.0))
            ScrollViewer.verticalScrollBarVisibility ScrollBarVisibility.Auto
            ScrollViewer.content content
        ]

    // What a follow list follows, newest first, with its filter. The accounts the current account
    // follows too are marked.
    let private follows (store: DomainStore) (feed: Feed.Model) (followed: Set<byte[]>) (isYours: bool) (model: Model) feedDispatch dispatch : IView list =
        let list = followsOf model.Event
        let followedByYou author = not isYours && followed.Contains (NostrService.authorIdToBytes author)
        let common = list |> List.filter (_.Author >> followedByYou) |> List.length
        let rows = EventLists.followRows list (Feed.profileOf store feed) model.Filter false followedByYou (Feed.follows feed)
        [ note (
              match list with
              | [] when isYours -> "You follow no one."
              | [] -> "They follow no one."
              | _ when isYours -> $"You follow {accounts list.Length}, newest first. Settings > Follows changes the list."
              | _ when followed.IsEmpty -> $"They follow {accounts list.Length}, newest first. A click on one shows their page."
              | _ when common = 0 -> $"They follow {accounts list.Length}, newest first, none of which you follow. A click on one shows their page."
              | _ -> $"They follow {accounts list.Length}, newest first. You follow {common} of them too. A click on one shows their page.")
          Border.create [
              Border.dock Dock.Top
              Border.margin (Spacing.bottom 10.0)
              Border.isVisible (not list.IsEmpty)
              Border.child (EventLists.followFilter model.Filter (not list.IsEmpty) (FilterFollows >> dispatch))
          ]
          // Always there, so that the rows after it keep their controls (FuncUI matches by position)
          TextBlock.create (Attrs.caption @ Attrs.wrappedText @ [
              TextBlock.dock Dock.Top
              TextBlock.margin (Spacing.bottom 10.0)
              TextBlock.isVisible (not list.IsEmpty && rows.IsEmpty)
              TextBlock.text $"No one in the list matches “{model.Filter.Trim()}”."
          ])
          scrolling (EventLists.followRowsView (Feed.ViewAuthor >> feedDispatch) ignore rows) ]

    let private relays (store: DomainStore) (isYours: bool) (event: FeedEvent) feedDispatch : IView list =
        let list = relaysOf event
        [ note (
              match list with
              | [] -> "The list names no relay."
              | _ when isYours ->
                  "Your relays (NIP-65): others look for what you post on your Write relays, and send what mentions you to your Read relays. "
                  + "Settings > Relays changes the list. A click on one shows its page."
              | _ ->
                  "Their relays (NIP-65): others look for what they post on their Write relays, and send what mentions them to their Read relays. "
                  + "A click on one shows its page.")
          scrolling (
              Border.create [
                  Border.margin (Thickness(0.0, 0.0, EventLists.rowRoom, 0.0))
                  Border.child (
                      EventLists.rows [
                          for relay in list ->
                              EventLists.relayRow relay (DomainStore.relayDocument relay.Url store) None (fun () -> feedDispatch (Feed.ViewRelay relay.Url)) None None ])
              ]) ]

    let private servers (isYours: bool) (event: FeedEvent) : IView list =
        let list = serversOf event
        [ note (
              match list with
              | [] -> "The list names no server."
              | _ when isYours -> "The Blossom servers your pictures and videos go to (BUD-03), the default one first. Settings > Media changes the list."
              | _ -> "The Blossom servers they keep their pictures and videos on (BUD-03), the default one first: uploads go to it first.")
          scrolling (
              Border.create [
                  Border.margin (Thickness(0.0, 0.0, EventLists.rowRoom, 0.0))
                  Border.child (EventLists.rows [ for index, server in List.indexed list -> EventLists.serverRow server (index = 0) None None ])
              ]) ]

    /// The page. `followed` holds the accounts the account shown (`account`) follows, by public
    /// key bytes: a follow list marks them, unless it is that account's own.
    let view (store: DomainStore) (feed: Feed.Model) (followed: Set<byte[]>) (account: AuthorId option) (model: Model) feedDispatch dispatch : IView =
        let event = model.Event
        let isYours = account |> Option.exists (AuthorId.equals event.Author)
        DockPanel.create [
            // As the other pages leave room for their scroll bar
            DockPanel.margin (Thickness(0.0, 0.0, EventLists.rowRoom, 0.0))
            // "Open with" opens the list (its naddr) with Settings > Content's applications, from
            // anywhere on the page that has no menu of its own
            DockPanel.background Avalonia.Media.Brushes.Transparent
            DockPanel.contextMenu (Feed.openWithMenu feed.Applications (NostrService.codeOf event))
            DockPanel.children [
                header event feedDispatch dispatch
                authorLine store feed event feedDispatch
                yield!
                    match event.Kind with
                    | Kind.Contacts -> follows store feed followed isYours model feedDispatch dispatch
                    | Kind.RelayList -> relays store isYours event feedDispatch
                    | _ -> servers isYours event
            ]
        ]
        // A new page for each list, which starts at the top
        |> View.withKey (EventId.toHex event.Id)
        :> IView
