namespace Nostra.Desktop

open Avalonia.Controls
open Avalonia.Controls.Primitives
open Avalonia.Controls.Primitives.PopupPositioning
open Avalonia.Controls.Shapes
open Avalonia.FuncUI.Builder
open Avalonia.FuncUI.DSL
open Avalonia.FuncUI.Types
open Avalonia.Input
open Avalonia.Layout
open Avalonia.Media
open Nostra
open Nostra.Desktop.Infrastructure
open Nostra.Desktop.Store
open Styles

/// Home drawn: its columns side by side (`VirtualList.strip`), each with its head, the compose
/// box, and what covers them
module HomeView =
    open Home
    open ComposeBox

    /// A feed's head: a column's (`frame`). Another author's feed than the column's account's
    /// is named after them, and a tag feed by its title.
    let private feedHeaderView (store: DomainStore) (model: Model) (feed: FeedOf) (column: Column) (frame: Common.ColumnFrame) : IView =
        let list = Feed.feedList feed model.Feed
        let count = list |> Option.map _.Events.Length |> Option.defaultValue 0
        let title =
            match feed with
            | Tagged _ -> $"""{list |> Option.bind _.Title |> Option.defaultValue "Tag feed"} ({count})"""
            | Follows feedOf when isAccount feedOf column -> $"Feed ({count})"
            | Follows feedOf ->
                let name =
                    Feed.profileOf store model.Feed feedOf
                    |> Option.bind Pictures.profileName
                    |> Option.defaultValue ((NostrService.formatAuthorId feedOf)[..15] + "...")
                $"Feed of {name} ({count})"
        Common.columnHeader title [] frame

    /// What an author's or a relay's page shows of an account's lists, and whether they can change
    type AccountLists = {
        /// Why the follow list cannot change now, if it cannot: an author's page disables Follow
        FollowBlocked: string option
        /// The account's relay list
        Relays: RelayList.Relay list
        /// Why the relay list cannot change now, if it cannot: a relay's page disables its button
        RelaysBlocked: string option
        /// Why the mute list cannot change now, if it cannot: an author's page disables Mute
        MuteBlocked: string option
    }

    /// The columns share Home's width, each no narrower than this share of it: more than fit so
    /// scroll sideways
    let private columnMinShare = 0.3

    // The room between two columns, with a line down its middle: wide enough that a column's ✕
    // reads as its own, not as the next column's, whose title starts right after the line
    let private columnGap = 28.0

    let private stripLayout : VirtualList.StripLayout = {
        Gap = columnGap
        Line = Colors.borderColor
        MinShare = columnMinShare
        // A column is dragged by its header
        Handle = Common.columnHandle
        Background = Colors.contentBackground
    }

    /// Scrolls the columns to show this one, once it is laid out
    let private bringIntoView (column: Control) =
        let bring () =
            Avalonia.Threading.Dispatcher.UIThread.Post((fun () -> column.BringIntoView() |> ignore), Avalonia.Threading.DispatcherPriority.Background)
        if column.IsLoaded then bring ()
        else
            let loaded : System.IDisposable option ref = ref None
            loaded.Value <- Some (column.Loaded.Subscribe(fun _ ->
                loaded.Value |> Option.iter _.Dispose()
                bring ()))

    /// A column scrolls into view when this number grows past what it was, and when it is made
    /// with a number above 0: the last column opened, or found open already (`Revealed`)
    let private revealed (request: int) : IAttr<Border> =
        AttrBuilder<Border>.CreateProperty<int>(
            "Home.revealed",
            request,
            ValueNone,
            ValueSome (fun (column: Border, request: int) -> if request > 0 then bringIntoView column),
            ValueNone,
            fun () -> 0)

    /// A column of the strip: its controls are kept by its key, whatever opens, closes or moves
    /// beside it, and wherever it is dragged
    type private ColumnRow = { Key: string; View: IView<Border> }

    /// A column's frame: whether it scrolls into view now. The strip gives it its width and the
    /// line that parts it from the next.
    let private columnFrame (key: string) (reveal: int) (content: IView) : ColumnRow =
        { Key = key
          View =
            Border.create [
                // Under the column only while it is dragged over the others
                Border.background Colors.contentBackground
                revealed reveal
                Border.child content
            ] }

    /// The account a column acts as, as its head shows it, while there are several accounts
    let private columnAccount (store: DomainStore) (model: Model) (column: Column) : Common.ColumnAccount option =
        match accountOf column with
        | Some account when model.Feed.Accounts.Length > 1 ->
            let view = Feed.accountView account model.Feed
            let profile = Feed.profileOf store model.Feed account
            Some {
                Name = view |> Option.map _.Name |> Option.defaultValue ((NostrService.formatAuthorId account)[..15] + "...")
                Color = Feed.colorIn model.Feed.Accounts account
                Picture = Pictures.profilePicture 22.0 (Some account) profile [] }
        | _ -> None

    /// What a column's head has besides its title (`Common.ColumnFrame`): its ✕, the button
    /// that shows it alone, while there are others, and the account it acts as
    let private frameOf (store: DomainStore) (model: Model) dispatch (column: Column) : Common.ColumnFrame =
        { OnClose = fun () -> dispatch (CloseColumn column.Id)
          CanMaximize = model.Columns.Length > 1
          Maximized = maximized model = Some column.Id
          OnMaximize = fun () -> dispatch (ToggleMaximized column.Id)
          CanGoBack = not column.Back.IsEmpty
          OnBack = fun () -> dispatch (GoBack column.Id)
          Account = columnAccount store model column }

    let private noLists : AccountLists = { FollowBlocked = None; Relays = []; RelaysBlocked = None; MuteBlocked = None }

    let private pageView (store: DomainStore) (model: Model) (appRelays: RelayConfig list) (listsOf: AuthorId -> AccountLists) (welcome: IView option) (menuPage: Feed.Model -> AuthorId -> AppPage -> Common.ColumnFrame -> IView) (appSettings: Common.ColumnFrame -> IView) dispatch (column: Column) : IView =
        let feedDispatch feedMsg = dispatch (ColumnFeedMsg (column.Id, feedMsg))
        let frame = frameOf store model dispatch column
        // Its cards act as its account, or as the one each is set to
        let feed = Feed.actingAs column.Acting model.Feed
        let account = accountOf column
        let lists = account |> Option.map listsOf |> Option.defaultValue noLists
        let followed = Feed.acting feed |> Option.map _.Followed |> Option.defaultValue Set.empty
        match column.Page with
        | FeedPage shown ->
            DockPanel.create [
                DockPanel.children [
                    feedHeaderView store model shown column frame
                    FeedView.view store feed shown feedDispatch
                ]
            ]
        | WelcomePage ->
            DockPanel.create [
                DockPanel.children [
                    Common.columnHeader "Welcome" [] frame
                    match welcome with
                    | Some welcome -> welcome
                    | None -> ()
                ]
            ]
        | ThreadPage thread -> Thread.view store feed thread frame feedDispatch (fun msg -> dispatch (ThreadMsg (column.Id, msg)))
        | AuthorPage page -> Author.view store feed followed lists.FollowBlocked lists.MuteBlocked page frame feedDispatch (fun msg -> dispatch (AuthorMsg (column.Id, msg)))
        | RelayPage page -> RelayPage.view store feed appRelays lists.Relays lists.RelaysBlocked page frame feedDispatch (fun msg -> dispatch (RelayMsg (column.Id, msg)))
        | NotesPage page -> NoteList.view store feed page frame feedDispatch (fun msg -> dispatch (NotesMsg (column.Id, msg)))
        | ListPage page -> ListPage.view store feed followed account page frame feedDispatch (fun msg -> dispatch (ListMsg (column.Id, msg)))
        | InfoPage ->
            EventInfo.view store feed frame feedDispatch
            |> Option.defaultWith (fun () -> TextBlock.create [] :> IView)
        | MenuPage (account, page) -> menuPage feed account page frame
        | AppSettingsPage -> appSettings frame

    /// The columns, side by side, the feed's among them when it is open (the welcome screen takes
    /// its place while there is no account). They share the width, and each moves when dragged
    /// by its header. The column shown alone (`Maximized`) takes all of it, the others hidden.
    /// Without any, a line says how to open one.
    let private columnsView (store: DomainStore) (model: Model) (appRelays: RelayConfig list) (listsOf: AuthorId -> AccountLists) (welcome: IView option) menuPage appSettings dispatch : IView =
        let revealOf (column: int) = if snd model.Revealed = column then fst model.Revealed else 0
        // A column's page on the pages of its Back, which keep their controls, hidden, so that
        // Back shows them as they were, scrolled where they were. Each page has controls of its
        // own: another page shown in place of one gets new ones.
        let layersOf (column: Column) =
            let pages = List.rev (pagesIn column)
            let keys =
                pages
                |> List.mapFold (fun (seen: Map<string, int>) page ->
                    let key = pageKey page
                    let count = seen.TryFind key |> Option.defaultValue 0
                    $"{key}#{count}", seen.Add(key, count + 1)) Map.empty
                |> fst
            List.zip pages keys
            |> List.mapi (fun index (page, key) ->
                let shown = index = pages.Length - 1
                let draw () =
                    let drawn = if shown then column else { column with Page = page }
                    pageView store model appRelays listsOf welcome menuPage appSettings dispatch drawn
                ({ Key = key; Shown = shown; View = draw }: VirtualList.Layer))
        let rows =
            [ for column in model.Columns ->
                  columnFrame (string column.Id) (revealOf column.Id) (VirtualList.stack (layersOf column) :> IView) ]
        let moved (key: string) (index: int) = dispatch (MoveColumn (int key, index))
        Panel.create [
            Panel.children [
                ScrollViewer.create [
                    ScrollViewer.horizontalScrollBarVisibility ScrollBarVisibility.Auto
                    // Each column scrolls its own
                    ScrollViewer.verticalScrollBarVisibility ScrollBarVisibility.Disabled
                    // Every render draws each column again: what it shows comes from the whole model
                    ScrollViewer.content (VirtualList.strip stripLayout (maximized model |> Option.map string) moved _.Key (fun _ _ -> false) _.View rows)
                ]
                TextBlock.create (Attrs.caption @ Attrs.wrappedText @ [
                    TextBlock.isVisible model.Columns.IsEmpty
                    TextBlock.horizontalAlignment HorizontalAlignment.Center
                    TextBlock.verticalAlignment VerticalAlignment.Center
                    TextBlock.textAlignment TextAlignment.Center
                    TextBlock.text "No column is open. Choose a page in the sidebar: Home opens the feed."
                ])
            ]
        ]

    /// Home. `appRelays` are the shared relays, from the app's settings, which a relay's page
    /// tells about. `writeRelaysOf` gives the relays an author writes to, which a mention of them
    /// names. `proofOfWorkOf` gives an account's proof of work (its Settings), which a note
    /// written as it gets unless the compose box changes it, and `mining` the events whose proof
    /// of work is being computed. `listsOf` is what the author and relay pages of a column show
    /// of its account's follow list and relay list. `welcome` is shown in the welcome column
    /// (`WelcomePage`) while there is no account. `menuPage` draws an account's page of the
    /// sidebar in its column, with what its head has besides its title, and `appSettings` the
    /// app's settings.
    let view (store: DomainStore) (model: Model) (proofOfWorkOf: AuthorId -> int) (mining: Mining list) (appRelays: RelayConfig list) (writeRelaysOf: AuthorId -> string list) (listsOf: AuthorId -> AccountLists) (welcome: IView option) (menuPage: Feed.Model -> AuthorId -> AppPage -> Common.ColumnFrame -> IView) (appSettings: Common.ColumnFrame -> IView) dispatch : IView =
        // The account the compose box writes as, or the one it would open with
        let writer = if model.Compose.Open then model.Compose.Account else Compose.openingAccount model.Feed model.Compose
        // Without one, whether an account is locked: the compose button says so
        let signing =
            match writer with
            | Some account -> Feed.signingAs account model.Feed
            | None when model.Feed.Accounts |> List.exists (fun account -> account.Signing = Signing.Locked) -> Signing.Locked
            | None -> Signing.NoKey
        let defaultProofOfWork = writer |> Option.map proofOfWorkOf |> Option.defaultValue 0
        Panel.create [
            Panel.children [
                Grid.create [
                    Grid.margin Spacing.small
                    // The compose box, when it is open, the events being given their proof of
                    // work, then the columns
                    Grid.rowDefinitions "Auto,Auto,*"
                    Grid.children [
                        // The columns come first among the children, so opening the compose box
                        // does not recreate them and lose their scroll positions. Hidden, not
                        // left out, under a picture or a video.
                        Border.create [
                            Grid.row 2
                            Border.isVisible model.Viewer.IsNone
                            Border.child (columnsView store model appRelays listsOf welcome menuPage appSettings dispatch)
                        ]
                        // A picture or a video, over the columns. Always there, so the compose box
                        // after it keeps its place among the children.
                        Border.create [
                            Grid.row 2
                            Border.isVisible model.Viewer.IsSome
                            Border.child (
                                match model.Viewer with
                                | Some (PictureViewer page) -> Some (ImageViewer.view page (ImageMsg >> dispatch))
                                | Some (VideoViewer page) -> Some (VideoPlayer.view page (VideoMsg >> dispatch))
                                | None -> None)
                        ]
                        if model.Compose.Open then
                            composeAreaView store model.Feed (FeedMsg >> dispatch) model.Compose signing defaultProofOfWork writer writeRelaysOf (ComposeMsg >> dispatch)
                        if not mining.IsEmpty then
                            miningView mining (ComposeMsg >> dispatch)
                    ]
                ]

                // A zap being paid, over the columns and the compose box. Always there, so the
                // compose button after it keeps its place among the children.
                Border.create [
                    Border.isVisible model.Zap.IsSome
                    Border.child (
                        match model.Zap with
                        | Some zap ->
                            // Who zaps, when it could be another account
                            let sender =
                                if model.Feed.Accounts.Length < 2 then None
                                else model.Feed.Accounts |> List.tryFind (fun account -> AuthorId.equals account.Key zap.Account) |> Option.map _.Name
                            Some (ZapDialog.view zap (Feed.profileOf store model.Feed (ZapTarget.payee zap.Target)) sender (ZapMsg >> dispatch))
                        | None -> None)
                ]

                // Over the feed, unless the compose box is open, a picture or a video covers it,
                // a zap is being paid, or there is no account to write as
                if not model.Compose.Open && model.Viewer.IsNone && model.Zap.IsNone && welcome.IsNone then
                    composeButton writer signing (ComposeMsg >> dispatch)
            ]
        ]
