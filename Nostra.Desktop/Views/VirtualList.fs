namespace Nostra.Desktop

open System.Collections.Generic
open System.Collections.ObjectModel
open Avalonia.Controls
open Avalonia.Controls.Templates
open Avalonia.FuncUI
open Avalonia.FuncUI.Builder
open Avalonia.FuncUI.DSL
open Avalonia.FuncUI.Types

/// A vertical list that creates controls only for the items on screen.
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

    /// A list of `rows`, each drawn by `itemView`. Wrap it in a ScrollViewer.
    let create (keyOf: 'row -> string) (same: 'row -> 'row -> bool) (itemView: 'row -> IView<'view>) (rows: 'row list) =
        ItemsControl.create [
            ItemsControl.itemsPanel panel
            // Each item is a component that draws its row whenever the row is set. A component keeps
            // the item it was made for, so it is keyed by that item: a container reused for another
            // item, or for a new item of the same row, makes a new one.
            ItemsControl.itemTemplate (
                DataTemplateView<Item<'row>>.create (fun item ->
                    let instance = (item.Row :> IAnyReadable).InstanceId
                    Component.create ($"{item.Key}-{instance}", fun ctx ->
                        let row = ctx.usePassedRead item.Row
                        itemView row.Current :> IView)))
            rowsAttr keyOf same rows
        ]
