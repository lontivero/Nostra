namespace Nostra.Desktop

open System
open System.Collections.Generic
open System.Collections.ObjectModel
open Avalonia
open Avalonia.Controls
open Avalonia.Controls.Presenters
open Avalonia.Controls.Templates
open Avalonia.FuncUI
open Avalonia.FuncUI.Builder
open Avalonia.FuncUI.DSL
open Avalonia.FuncUI.Types
open Avalonia.Input
open Avalonia.Interactivity
open Avalonia.Media
open Avalonia.Threading
open Avalonia.VisualTree

/// A vertical list that creates controls only for the items on screen, and a strip of items side
/// by side that keeps the controls of each (`strip`).
///
/// Items are matched by key from one render to the next: a new item is inserted, a removed one
/// is removed, and an item whose row changed is drawn again in place. Only items on screen are
/// redrawn, so the cost of a render does not grow with the length of the list.
///
/// The item view is taken from the first render and kept (FuncUI compares item templates by
/// type, not by the values they capture), so it must not capture anything that changes:
/// everything an item shows belongs in its row.
module VirtualList =

    /// An item of the list: the key of its row, and the row, which changes in place. Replacing an
    /// item in the collection would make the panel throw its controls away and build new ones:
    /// its pictures would blink as they load again. A changed row is set on its item instead, and
    /// the item's component draws it again over the controls it has.
    type Item<'row> = {
        Key: string
        Row: IWritable<'row>
    }

    /// Changes `items` in place so that they hold `rows`, in order. A row whose key is already in
    /// `items` is set on its item only when `same` says the two differ.
    let sync (keyOf: 'row -> string) (same: 'row -> 'row -> bool) (items: ObservableCollection<Item<'row>>) (rows: 'row list) =
        let rows = rows |> List.distinctBy keyOf
        let wanted = HashSet<string>(rows |> Seq.map keyOf)
        let update (item: Item<'row>) row =
            if not (same item.Row.Current row) then
                item.Row.Set row

        // Removing from the end keeps the indexes still to visit valid
        for index in items.Count - 1 .. -1 .. 0 do
            if not (wanted.Contains items[index].Key) then
                items.RemoveAt index

        let present = HashSet<string>(items |> Seq.map _.Key)
        rows
        |> List.iteri (fun index row ->
            let key = keyOf row
            if index < items.Count && items[index].Key = key then
                update items[index] row
            elif present.Add key then
                items.Insert(index, { Key = key; Row = new State<'row>(row) })
            else
                // Items before index are settled, so the row is further down
                let mutable from = index + 1
                while items[from].Key <> key do
                    from <- from + 1
                items.Move(from, index)
                update items[index] row)

        // Only reached if something other than sync put a key in twice
        while items.Count > rows.Length do
            items.RemoveAt(items.Count - 1)

    // The panel guesses the height of the items it has not laid out from the average of those it
    // has. Laying out one screen of items above and below the visible ones (CacheLength) gives an
    // average over more items, so the scrollbar changes less as items of very different heights
    // come into view. It also prepares items before they scroll into view.
    let private panel = FuncTemplate<Panel>(fun () -> VirtualizingStackPanel(CacheLength = 1.0) :> Panel)

    let private rowsAttr (keyOf: 'row -> string) (same: 'row -> 'row -> bool) (rows: 'row list) : IAttr<ItemsControl> =
        let setter (control: ItemsControl, rows: 'row list) =
            let items =
                match control.ItemsSource with
                | :? ObservableCollection<Item<'row>> as items -> items
                | _ ->
                    let items = ObservableCollection<Item<'row>>()
                    control.ItemsSource <- items
                    items
            sync keyOf same items rows
        AttrBuilder<ItemsControl>.CreateProperty<'row list>(
            "VirtualList.rows",
            rows,
            ValueNone,
            ValueSome setter,
            // A new list each render; sync finds what changed
            ValueSome (fun (last: obj, next: obj) -> obj.ReferenceEquals(last, next)),
            fun () -> [])

    /// How a strip lays out its items, side by side (`strip`)
    type StripLayout = {
        /// The room between two items, with a line down its middle
        Gap: float
        /// The line's color
        Line: IBrush
        /// The items share the strip's width, but none takes less than this share of it: more
        /// items than fit so scroll sideways
        MinShare: float
        /// The class of the controls an item is dragged by, to put it elsewhere in the strip
        Handle: string
        /// Behind the item dragged, which passes over the others
        Background: IBrush
    }

    /// What a strip's panel lays out (`StripPanel`), kept in its ItemsControl's `Tag`
    type StripState() =
        member val Layout =
            { Gap = 0.0; Line = Brushes.Transparent; MinShare = 0.0; Handle = ""; Background = Brushes.Transparent }
            with get, set
        /// The items in the order they show. The collection keeps the order they came in:
        /// moving an item there makes the panel build its controls anew.
        member val Order: obj list = [] with get, set
        member val KeyOf: obj -> string = (fun _ -> "") with get, set
        /// An item was dragged to another place: its key, and its index there
        member val Moved: string -> int -> unit = (fun _ _ -> ()) with get, set
        /// The key of the item shown alone, in the whole width, the others hidden (their
        /// controls kept): None shows them all
        member val Maximized: string option = None with get, set

    /// An item being dragged: its container, its index when the drag began, how far right of
    /// its left edge it was taken, and where the pointer is, in the panel
    type private Drag = { Item: Control; From: int; Grab: float; mutable X: float }

    let private moveCursor = lazy (new Cursor(StandardCursorType.SizeAll))
    let private dragShadow = BoxShadows(BoxShadow.Parse "0 4 16 0 #A0000000")

    /// The lines between a strip's items, under them: a panel cannot draw itself (its Render is
    /// sealed)
    type private StripLines() =
        inherit Control()
        /// Where each line is, from the left
        member val Lines: float list = [] with get, set
        member val Pen: IPen option = None with get, set
        override this.Render(context) =
            for pen in Option.toList this.Pen do
                for x in this.Lines do
                    context.DrawLine(pen, Point(x, 0.0), Point(x, this.Bounds.Height))

    /// The panel of a strip: its items side by side, in their rows' order, each as wide as its
    /// share of the room the strip shows (the ScrollViewer's width), and no narrower than
    /// `MinShare` of it. An item is dragged by its handle (`StripLayout.Handle`) to another place.
    type StripPanel() as panel =
        inherit Panel()

        let mutable viewer : ScrollViewer option = None
        let mutable viewerSized : IDisposable option = None
        // Pressed on an item's handle, and not dragged yet: the item and where
        let mutable pressed : (Control * Point) option = None
        let mutable drag : Drag option = None
        // The pointer while dragging, in the ScrollViewer: near its edges, the strip scrolls
        let mutable pointerInViewer = Point()
        // Each item's width, as last measured
        let mutable itemWidth = 0.0
        let scroller = DispatcherTimer(Interval = TimeSpan.FromMilliseconds 16.0)
        // Not one of its children: the items are. Under them, and never under the pointer.
        let lines = StripLines(IsHitTestVisible = false, ZIndex = -1)
        let mutable linePen : (IBrush * IPen) option = None

        // How far the pointer goes before a press on a handle becomes a drag
        let dragThreshold = 6.0
        // How near the ScrollViewer's edges the pointer scrolls it, while dragging
        let scrollZone = 60.0
        // The width before the ScrollViewer has one
        let firstWidth = 540.0

        do
            panel.AddHandler(InputElement.PointerPressedEvent, EventHandler<PointerPressedEventArgs>(fun _ e -> panel.OnHandlePressed e), RoutingStrategies.Bubble)
            panel.AddHandler(InputElement.PointerMovedEvent, EventHandler<PointerEventArgs>(fun _ e -> panel.OnDragMoved e), RoutingStrategies.Bubble)
            panel.AddHandler(InputElement.PointerReleasedEvent, EventHandler<PointerReleasedEventArgs>(fun _ e -> panel.OnDropped e), RoutingStrategies.Bubble)
            panel.AddHandler(InputElement.PointerCaptureLostEvent, EventHandler<PointerCaptureLostEventArgs>(fun _ _ -> panel.EndDrag()), RoutingStrategies.Direct ||| RoutingStrategies.Bubble)
            scroller.Tick.Add(fun _ -> panel.ScrollWhileDragging())

        member private this.Owner = this.FindAncestorOfType<ItemsControl>()

        member private this.State =
            match this.Owner with
            | null -> StripState()
            | owner ->
                match owner.Tag with
                | :? StripState as state -> state
                | _ -> StripState()

        member private this.ItemOf(child: Control) =
            match this.Owner with
            | null -> None
            | owner -> owner.ItemFromContainer child |> Option.ofObj

        /// The children in the order their items show; any not in it yet go last
        member private this.Ordered() =
            let children = List.ofSeq this.Children
            let items = children |> List.map (fun child -> this.ItemOf child, child)
            let inOrder =
                this.State.Order
                |> List.choose (fun item -> items |> List.tryFind (fun (shown, _) -> shown |> Option.exists (fun shown -> obj.ReferenceEquals(shown, item))) |> Option.map snd)
            inOrder @ (children |> List.filter (fun child -> not (inOrder |> List.exists (fun shown -> obj.ReferenceEquals(shown, child)))))

        /// The child shown alone, if one is (`StripState.Maximized`) and it is there
        member private this.MaximizedChild() =
            let state = this.State
            state.Maximized
            |> Option.bind (fun key -> this.Children |> Seq.tryFind (fun child -> this.ItemOf child |> Option.exists (fun item -> state.KeyOf item = key)))

        /// The children shown, in their order: the one shown alone, or all
        member private this.Shown() =
            match this.MaximizedChild() with
            | Some child -> [ child ]
            | None -> this.Ordered()

        /// Each item's width, for `count` items in the room the strip shows
        member private this.WidthFor(count: int, available: float) =
            let layout = this.State.Layout
            let room =
                match viewer with
                | Some viewer when viewer.Bounds.Width > 0.0 -> viewer.Bounds.Width
                | _ when not (Double.IsInfinity available) -> available
                | _ -> firstWidth
            if count = 0 then room
            else
                // Whole pixels, so that the items never add up to more than the room, which
                // would show a scroll bar
                max (floor ((room - layout.Gap * float (count - 1)) / float count)) (floor (layout.MinShare * room))

        /// Where the item dragged goes if dropped now: the place its left edge is nearest
        member private this.Target(drag: Drag, count: int) =
            let slot = itemWidth + this.State.Layout.Gap
            let left = Math.Clamp(drag.X - drag.Grab, 0.0, slot * float (max 0 (count - 1)))
            left, (if slot <= 0.0 then drag.From else int (Math.Round(left / slot)) |> min (count - 1) |> max 0)

        override this.OnAttachedToVisualTree(e) =
            base.OnAttachedToVisualTree e
            viewer <- this.FindAncestorOfType<ScrollViewer>() |> Option.ofObj
            // Its width is the room the items share: when it changes, they are measured again
            viewerSized <- viewer |> Option.map (fun viewer -> viewer.SizeChanged.Subscribe(fun _ -> this.InvalidateMeasure()))

        override this.OnDetachedFromVisualTree(e) =
            base.OnDetachedFromVisualTree e
            viewerSized |> Option.iter _.Dispose()
            viewerSized <- None
            viewer <- None

        override this.MeasureOverride(available: Size) =
            // The panel takes its own children out of its visual children when they are all
            // replaced: the lines go back
            if isNull (lines.GetVisualParent()) then
                this.VisualChildren.Add lines
            let shown = this.Shown()
            let count = shown.Length
            // The others keep their controls, hidden
            for child in this.Children do
                let visible = shown |> List.exists (fun shownChild -> obj.ReferenceEquals(shownChild, child))
                if child.IsVisible <> visible then
                    child.IsVisible <- visible
            itemWidth <- this.WidthFor(count, available.Width)
            let mutable tallest = 0.0
            for child in shown do
                child.Measure(Size(itemWidth, available.Height))
                tallest <- max tallest child.DesiredSize.Height
            let width = if count = 0 then 0.0 else itemWidth * float count + this.State.Layout.Gap * float (count - 1)
            Size(width, (if Double.IsInfinity available.Height then tallest else available.Height))

        override this.ArrangeOverride(final: Size) =
            let ordered = this.Shown()
            let slot = itemWidth + this.State.Layout.Gap
            let place (child: Control) (left: float) = child.Arrange(Rect(left, 0.0, itemWidth, final.Height))
            match drag with
            | Some drag when ordered |> List.exists (fun child -> obj.ReferenceEquals(child, drag.Item)) ->
                // The others make room for it where it would go
                let left, target = this.Target(drag, ordered.Length)
                ordered
                |> List.filter (fun child -> not (obj.ReferenceEquals(child, drag.Item)))
                |> List.iteri (fun index child -> place child (float (if index >= target then index + 1 else index) * slot))
                place drag.Item left
            | _ -> ordered |> List.iteri (fun index child -> place child (float index * slot))
            this.ArrangeLines(ordered.Length, final)
            final

        member private this.ArrangeLines(count: int, size: Size) =
            let layout = this.State.Layout
            match linePen with
            | Some (brush, _) when obj.ReferenceEquals(brush, layout.Line) -> ()
            | _ -> linePen <- Some (layout.Line, Pen(layout.Line, 1.0) :> IPen)
            lines.Pen <- linePen |> Option.map snd
            // In the middle of the gaps, on whole pixels
            lines.Lines <- [ for index in 1 .. count - 1 -> Math.Round(float index * (itemWidth + layout.Gap) - layout.Gap / 2.0) + 0.5 ]
            lines.Measure size
            lines.Arrange(Rect size)
            lines.InvalidateVisual()

        /// The child a press was on, if it was on its handle
        member private this.HandledItem(source: obj | null) =
            let handle = this.State.Layout.Handle
            let rec up (visual: Visual | null) (onHandle: bool) =
                match visual with
                | null -> None
                | visual ->
                    let onHandle = onHandle || visual.Classes.Contains handle
                    let parent = visual.GetVisualParent()
                    if obj.ReferenceEquals(parent, this) then
                        match visual with
                        | :? Control as child when onHandle -> Some child
                        | _ -> None
                    else up parent onHandle
            match source with
            | :? Visual as visual when handle <> "" -> up visual false
            | _ -> None

        // Buttons on a handle mark their presses handled: they never start a drag. An item
        // shown alone has nowhere to go.
        member private this.OnHandlePressed(e: PointerPressedEventArgs) =
            if drag.IsNone && (this.MaximizedChild()).IsNone && e.GetCurrentPoint(this).Properties.IsLeftButtonPressed then
                pressed <- this.HandledItem e.Source |> Option.map (fun item -> item, e.GetPosition this)

        member private this.OnDragMoved(e: PointerEventArgs) =
            match drag, pressed with
            | Some current, _ ->
                current.X <- (e.GetPosition this).X
                viewer |> Option.iter (fun viewer -> pointerInViewer <- e.GetPosition viewer)
                this.InvalidateArrange()
                e.Handled <- true
            | None, Some (item, start) ->
                let point = e.GetPosition this
                if abs (point.X - start.X) > dragThreshold || abs (point.Y - start.Y) > dragThreshold then
                    pressed <- None
                    match this.Ordered() |> List.tryFindIndex (fun child -> obj.ReferenceEquals(child, item)) with
                    | Some from ->
                        drag <- Some { Item = item; From = from; Grab = start.X - item.Bounds.X; X = point.X }
                        viewer |> Option.iter (fun viewer -> pointerInViewer <- e.GetPosition viewer)
                        // Over the others, which it passes
                        item.ZIndex <- 1
                        match item with
                        | :? ContentPresenter as presenter ->
                            presenter.Background <- this.State.Layout.Background
                            presenter.BoxShadow <- dragShadow
                        | _ -> ()
                        this.Cursor <- moveCursor.Value
                        e.Pointer.Capture this
                        scroller.Start()
                        this.InvalidateArrange()
                        e.Handled <- true
                    | None -> ()
            | None, None -> ()

        member private this.OnDropped(e: PointerReleasedEventArgs) =
            pressed <- None
            match drag with
            | Some current ->
                let _, target = this.Target(current, this.Children.Count)
                this.EndDrag()
                e.Pointer.Capture null
                e.Handled <- true
                match this.ItemOf current.Item with
                | Some item when target <> current.From ->
                    // It shows there at once: the order the rows bring next is the same
                    let state = this.State
                    let others = state.Order |> List.filter (fun shown -> not (obj.ReferenceEquals(shown, item)))
                    state.Order <- List.insertAt (min target others.Length) item others
                    this.InvalidateArrange()
                    state.Moved (state.KeyOf item) target
                | _ -> ()
            | None -> ()

        /// Ends a drag: dropped, or the pointer lost (it then goes back where it was)
        member private this.EndDrag() =
            match drag with
            | Some current ->
                drag <- None
                scroller.Stop()
                current.Item.ZIndex <- 0
                match current.Item with
                | :? ContentPresenter as presenter ->
                    presenter.ClearValue ContentPresenter.BackgroundProperty
                    presenter.ClearValue ContentPresenter.BoxShadowProperty
                | _ -> ()
                this.ClearValue InputElement.CursorProperty
                this.InvalidateArrange()
            | None -> ()

        /// Near the ScrollViewer's edges, the strip scrolls the faster the nearer, while an item
        /// is dragged: the place it goes may be out of view
        member private this.ScrollWhileDragging() =
            match drag, viewer with
            | Some current, Some viewer ->
                let x, width = pointerInViewer.X, viewer.Bounds.Width
                let speed =
                    if x < scrollZone then -(scrollZone - x) / 3.0
                    elif x > width - scrollZone then (x - (width - scrollZone)) / 3.0
                    else 0.0
                    |> fun speed -> Math.Clamp(speed, -25.0, 25.0)
                if speed <> 0.0 then
                    let before = viewer.Offset.X
                    let last = max 0.0 (viewer.Extent.Width - viewer.Viewport.Width)
                    viewer.Offset <- Vector(Math.Clamp(before + speed, 0.0, last), viewer.Offset.Y)
                    // The pointer is over another part of the strip now
                    current.X <- current.X + (viewer.Offset.X - before)
                    this.InvalidateArrange()
            | _ -> ()

    /// Changes `items` so that they hold `rows`, moving none (see `StripState.Order`): a new
    /// row's item goes last. A row whose key is already in `items` is set on its item only when
    /// `same` says the two differ. Gives the items in the rows' order.
    let private syncStrip (keyOf: 'row -> string) (same: 'row -> 'row -> bool) (items: ObservableCollection<Item<'row>>) (rows: 'row list) =
        let rows = rows |> List.distinctBy keyOf
        let wanted = HashSet<string>(rows |> Seq.map keyOf)
        for index in items.Count - 1 .. -1 .. 0 do
            if not (wanted.Contains items[index].Key) then
                items.RemoveAt index
        let byKey = Dictionary<string, Item<'row>>()
        for item in items do
            byKey[item.Key] <- item
        [ for row in rows ->
              let key = keyOf row
              match byKey.TryGetValue key with
              | true, item ->
                  if not (same item.Row.Current row) then
                      item.Row.Set row
                  item
              | false, _ ->
                  let item = { Key = key; Row = new State<'row>(row) }
                  items.Add item
                  byKey[key] <- item
                  item ]

    let private stripAttr (layout: StripLayout) (maximized: string option) (moved: string -> int -> unit) (keyOf: 'row -> string) (same: 'row -> 'row -> bool) (rows: 'row list) : IAttr<ItemsControl> =
        let setter (control: ItemsControl, rows: 'row list) =
            let items =
                match control.ItemsSource with
                | :? ObservableCollection<Item<'row>> as items -> items
                | _ ->
                    let items = ObservableCollection<Item<'row>>()
                    control.ItemsSource <- items
                    items
            let state =
                match control.Tag with
                | :? StripState as state -> state
                | _ ->
                    let state = StripState(KeyOf = (fun item -> (item :?> Item<'row>).Key))
                    control.Tag <- state
                    state
            let order = syncStrip keyOf same items rows |> List.map (fun item -> item :> obj)
            state.Moved <- moved
            if state.Layout <> layout || state.Maximized <> maximized || List.length state.Order <> order.Length || List.exists2 (fun a b -> not (obj.ReferenceEquals(a, b))) state.Order order then
                state.Layout <- layout
                state.Maximized <- maximized
                state.Order <- order
                control.ItemsPanelRoot |> Option.ofObj |> Option.iter _.InvalidateMeasure()
        AttrBuilder<ItemsControl>.CreateProperty<'row list>(
            "VirtualList.strip",
            rows,
            ValueNone,
            ValueSome setter,
            // A new list each render; sync finds what changed
            ValueSome (fun (last: obj, next: obj) -> obj.ReferenceEquals(last, next)),
            fun () -> [])

    // Every item has its controls, whether on screen or not: Home's columns keep their scroll
    // positions while scrolled out of view
    let private stripPanel = FuncTemplate<Panel>(fun () -> StripPanel() :> Panel)

    let private itemsIn (itemsPanel: ITemplate<Panel>) (itemView: 'row -> IView<'view>) (rowsAttr: IAttr<ItemsControl>) =
        ItemsControl.create [
            ItemsControl.itemsPanel itemsPanel
            // Each item is a component that draws its row whenever the row is set. A component keeps
            // the item it was made for, so it is keyed by that item: a container reused for another
            // item, or for a new item of the same row, makes a new one.
            ItemsControl.itemTemplate (
                DataTemplateView<Item<'row>>.create (fun item ->
                    let instance = (item.Row :> IAnyReadable).InstanceId
                    Component.create ($"{item.Key}-{instance}", fun ctx ->
                        let row = ctx.usePassedRead item.Row
                        itemView row.Current :> IView)))
            rowsAttr
        ]

    /// A list of `rows`, each drawn by `itemView`. Wrap it in a ScrollViewer.
    let create (keyOf: 'row -> string) (same: 'row -> 'row -> bool) (itemView: 'row -> IView<'view>) (rows: 'row list) =
        itemsIn panel itemView (rowsAttr keyOf same rows)

    /// `rows` side by side, each drawn by `itemView`, as `layout` says (see `StripPanel`), matched by
    /// key as `create`'s are: a row put between two others, taken out or moved leaves the controls
    /// of the others, and its own, as they were (FuncUI matches children by position, and would
    /// build anew those after it). All have controls, on screen or not. An item dragged to another
    /// place calls `moved` with its key and its new index. The item whose key is `maximized` is shown
    /// alone, as wide as the strip, the others hidden with their controls. Wrap it in a ScrollViewer that scrolls
    /// sideways.
    let strip (layout: StripLayout) (maximized: string option) (moved: string -> int -> unit) (keyOf: 'row -> string) (same: 'row -> 'row -> bool) (itemView: 'row -> IView<'view>) (rows: 'row list) =
        itemsIn stripPanel itemView (stripAttr layout maximized moved keyOf same rows)

    /// A layer of a `stack`: its key, whether it is the one shown, and its view, drawn only when it
    /// is shown or has just been hidden
    type Layer = {
        Key: string
        Shown: bool
        View: unit -> IView
    }

    // The layers lie on each other, every one with its controls
    let private stackPanel = FuncTemplate<Panel>(fun () -> Panel())

    let private layerView (layer: Layer) =
        Border.create [
            Border.isVisible layer.Shown
            Border.child (layer.View ())
        ]

    /// `layers` on each other, the shown one alone visible: the hidden ones keep their controls,
    /// and their scroll positions, to be shown again as they were. They are matched by key, as
    /// `create`'s rows are, so a layer taken off the bottom or the top leaves the others' controls
    /// as they were. A hidden layer is not drawn again while it stays hidden: its view is asked
    /// for when it is shown.
    let stack (layers: Layer list) =
        let bothHidden (last: Layer) (next: Layer) = not last.Shown && not next.Shown
        itemsIn stackPanel layerView (rowsAttr _.Key bothHidden layers)
