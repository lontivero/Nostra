namespace Nostra.Desktop

open System
open System.Globalization
open System.Text
open Avalonia
open Avalonia.Controls
open Avalonia.Controls.Presenters
open Avalonia.Controls.Primitives
open Avalonia.Controls.Primitives.PopupPositioning
open Avalonia.FuncUI
open Avalonia.FuncUI.DSL
open Avalonia.FuncUI.Types
open Avalonia.Input
open Avalonia.Interactivity
open Avalonia.Layout
open Avalonia.LogicalTree
open Avalonia.Media
open Avalonia.Threading
open Avalonia.VisualTree
open Nostra
open Styles

/// Mentions in the compose box. An "@" followed by the start of a name lists the authors the app
/// knows by that name, and the one chosen takes the place of the "@name" as their
/// nostr:nprofile reference (NIP-27). Publishing gives the note a "p" tag for each mention
/// (`Markdown.referenceTags`), which tells the author.
module Mentions =

    /// The word being typed after an "@", at the caret: what the list looks for
    type Typed = {
        /// Where its "@" is in the text
        Start: int
        /// What follows the "@", up to the caret
        Query: string
    }

    /// What the compose box shows of the mention being typed
    type State = {
        Typed: Typed
        /// The author picked with the arrow keys: their place in the list shown
        Selected: int
        /// Escape closed the list: it stays closed for this "@"
        Dismissed: bool
    }

    /// What the compose box's keys act on, kept in the box's Tag: the reference of each author
    /// listed, in order, and the one picked. No choices: no list is shown.
    type Menu = {
        Choices: string list
        Selected: int
    }

    let noMenu = { Choices = []; Selected = 0 }

    /// The most authors listed
    let maxSuggestions = 8

    // Longer than a name: an "@" further back is not a mention being typed
    let private maxQuery = 40

    /// The "@word" the caret is in, or at the end of. Its "@" starts the text or follows a space
    /// or an opening parenthesis (the "@" of an e-mail address does not), and no space is
    /// between it and the caret.
    let typedAt (text: string) (caret: int) : Typed option =
        if caret < 1 || caret > text.Length then None
        else
            let mutable index = caret - 1
            while index >= 0 && caret - index <= maxQuery && text[index] <> '@' && not (Char.IsWhiteSpace text[index]) do
                index <- index - 1
            if index >= 0 && text[index] = '@' && (index = 0 || Char.IsWhiteSpace text[index - 1] || text[index - 1] = '(') then
                Some { Start = index; Query = text.Substring(index + 1, caret - index - 1) }
            else None

    /// Where the word the caret is in ends: a mention chosen replaces all of it
    let wordEnd (text: string) (caret: int) =
        let mutable index = caret
        while index < text.Length && not (Char.IsWhiteSpace text[index]) do
            index <- index + 1
        index

    // Lowercase and without accents, so "jose" finds José
    let private folded (text: string) =
        let lower = text.ToLowerInvariant()
        if lower |> Seq.forall (fun c -> c < '\u0080') then lower
        else
            lower.Normalize NormalizationForm.FormD
            |> Seq.filter (fun c -> CharUnicodeInfo.GetUnicodeCategory c <> UnicodeCategory.NonSpacingMark)
            |> Seq.toArray
            |> String

    /// The name an author is shown by: their display name, or else their name
    let nameOf (profile: UserProfile) =
        [ profile.DisplayName; profile.Name ]
        |> List.choose id
        |> List.tryFind (String.IsNullOrWhiteSpace >> not)

    /// Their NIP-05 address as shown: the domain alone for "_@domain"
    let private shownNip05 (address: string) =
        if address.StartsWith "_@" then address.Substring 2 else address

    // The names an author is found by: display name, name, and their NIP-05 address, whole and
    // its name alone (the domain for "_@domain")
    let private searchNames (profile: UserProfile) =
        let nip05Name = profile.Nip05 |> Option.map (fun address -> (shownNip05 address).Split('@')[0])
        [ profile.DisplayName; profile.Name; nip05Name; profile.Nip05 |> Option.map shownNip05 ]
        |> List.choose id
        |> List.filter (String.IsNullOrWhiteSpace >> not)
        |> List.map folded

    let private wordSeparators = [| ' '; '_'; '-'; '.'; '|'; '/'; '('; '@' |]

    /// How well an author's names match what was typed: 0 a name starts with it, 1 a word of a
    /// name does, 2 a name has it anywhere. None: none has it.
    let private matchOf (query: string) (names: string list) =
        names
        |> List.choose (fun name ->
            if name.StartsWith query then Some 0
            elif name.Split wordSeparators |> Array.exists (fun word -> word.StartsWith query) then Some 1
            elif name.Contains query then Some 2
            else None)
        |> function
            | [] -> None
            | ranks -> Some (List.min ranks)

    /// The authors whose names match what was typed, the best first: a name that starts with it,
    /// then a word of a name that does, then a name that has it. Among those, the authors
    /// followed (`isFollowed`), then the shortest names, the closest to what was typed. An author
    /// without a name cannot be found.
    let suggestions (isFollowed: AuthorId -> bool) (query: string) (profiles: UserProfile seq) : UserProfile list =
        let query = folded query
        profiles
        |> Seq.choose (fun profile ->
            nameOf profile
            |> Option.bind (fun name ->
                matchOf query (searchNames profile)
                |> Option.map (fun rank ->
                    let followed = if isFollowed profile.AuthorId then 0 else 1
                    // With nothing typed yet, the order of their names
                    let length = if query = "" then 0 else name.Length
                    (rank, followed, length, folded name), profile)))
        |> Seq.sortBy fst
        |> Seq.truncate maxSuggestions
        |> Seq.map snd
        |> List.ofSeq

    /// What a mention puts in the text: the author's nprofile, with up to two of the relays they
    /// write to (`relays`), where clients find their profile
    let reference (relays: string list) (author: AuthorId) =
        "nostr:" + Shareable.encodeNprofile (author, List.truncate 2 relays)

    /// Puts the reference in place of the "@word" at the caret, followed by a space, as if it
    /// were typed: the caret goes after it, and undo takes it back
    let insert (textBox: TextBox) (reference: string) =
        let text = string textBox.Text
        let caret = textBox.CaretIndex
        match typedAt text caret with
        | Some typed ->
            let finish = wordEnd text caret
            let space = if finish < text.Length && Char.IsWhiteSpace text[finish] then "" else " "
            textBox.SelectionStart <- typed.Start
            textBox.SelectionEnd <- finish
            textBox.RaiseEvent(TextInputEventArgs(RoutedEvent = InputElement.TextInputEvent, Text = reference + space))
        | None -> ()
        textBox.Focus() |> ignore

    /// The compose box's keys while a list is shown (the box's Tag holds its `Menu`): the arrows
    /// move in it, Tab or Enter put the author picked in the text, Escape closes it. They are
    /// handled before the box sees them, which would move the caret or start a new line.
    let private handleKey (textBox: TextBox) (move: int -> unit) (dismiss: unit -> unit) (e: KeyEventArgs) =
        match textBox.Tag with
        | :? Menu as menu when not menu.Choices.IsEmpty && e.KeyModifiers = KeyModifiers.None ->
            match e.Key with
            | Key.Down ->
                e.Handled <- true
                move 1
            | Key.Up ->
                e.Handled <- true
                move -1
            | Key.Tab
            | Key.Enter ->
                e.Handled <- true
                insert textBox (List.item menu.Selected menu.Choices)
            | Key.Escape ->
                e.Handled <- true
                dismiss ()
            | _ -> ()
        | _ -> ()

    // The panel that holds the compose box and the list's popup: the popup is placed in it
    let private popupBeside (textBox: TextBox) =
        match textBox.Parent with
        | :? Panel as panel ->
            panel.Children
            |> Seq.tryPick (function :? Popup as popup -> Some popup | _ -> None)
            |> Option.map (fun popup -> panel, popup)
        | _ -> None

    // What a list of `maxSuggestions` authors needs
    let private fullListHeight = 370.0

    // Kept between the list and the window's edge
    let private windowEdge = 8.0

    /// Puts the list by the "@" at `index`, where it is drawn: under it when the whole list fits
    /// in the window there, or there is more room there than above it; else above it. The list
    /// is no taller than that room, and scrolls. The popup is drawn in the window, whose bounds
    /// are known: its own positioner neither shortens a list drawn there, nor flips one it would
    /// have to shorten.
    let private placeAt (textBox: TextBox) (index: int) =
        let presenter = textBox.GetVisualDescendants() |> Seq.tryPick (function :? TextPresenter as presenter -> Some presenter | _ -> None)
        match popupBeside textBox, presenter, TopLevel.GetTopLevel textBox with
        | Some (panel, popup), Some presenter, NonNull window ->
            let character = presenter.TextLayout.HitTestTextPosition index
            let corner = presenter.TranslatePoint(character.TopLeft, panel)
            let inWindow = presenter.TranslatePoint(character.TopLeft, window)
            if corner.HasValue && inWindow.HasValue then
                popup.PlacementRect <- Rect(corner.Value, Size(1.0, character.Height))
                let below = window.Bounds.Height - inWindow.Value.Y - character.Height - windowEdge
                let above = inWindow.Value.Y - windowEdge
                let under = below >= fullListHeight || below >= above
                popup.PlacementAnchor <- if under then PopupAnchor.BottomLeft else PopupAnchor.TopLeft
                popup.PlacementGravity <- if under then PopupGravity.BottomRight else PopupGravity.TopRight
                match popup.Child with
                | NonNull list -> list.MaxHeight <- max 0.0 (if under then below else above)
                | Null -> ()
        | _ -> ()

    /// Watches the compose box for an "@word" at the caret, as text is typed, the caret moves or
    /// the box gets or loses the focus, and tells `typed` when it changes. Handles the list's
    /// keys (`move`, `dismiss`).
    let watch (textBox: TextBox) (typed: Typed option -> unit) (move: int -> unit) (dismiss: unit -> unit) =
        let mutable told : Typed option = None
        let check () =
            let current = if textBox.IsFocused then typedAt (string textBox.Text) textBox.CaretIndex else None
            current |> Option.iter (fun current -> placeAt textBox current.Start)
            if current <> told then
                told <- current
                typed current
        // Once the text is laid out again: the list is placed under the "@" as drawn
        let later () = Dispatcher.UIThread.Post((fun () -> check ()), DispatcherPriority.Loaded)
        textBox.GetObservable(TextBox.TextProperty) |> Observable.subscribe (fun _ -> later ()) |> ignore
        textBox.GetObservable(TextBox.CaretIndexProperty) |> Observable.subscribe (fun _ -> later ()) |> ignore
        textBox.GotFocus.Add (fun _ -> later ())
        textBox.LostFocus.Add (fun _ -> later ())
        textBox.AddHandler(InputElement.KeyDownEvent, EventHandler<KeyEventArgs>(fun _ e -> handleKey textBox move dismiss e), RoutingStrategies.Tunnel)

    // The compose box an item of the list belongs to: the popup's panel holds it
    let private textBoxOf (item: Control) =
        item.GetLogicalAncestors()
        |> Seq.tryPick (function :? Popup as popup -> Some popup | _ -> None)
        |> Option.bind (fun popup -> match popup.Parent with :? Panel as panel -> Some panel | _ -> None)
        |> Option.bind (fun panel -> panel.Children |> Seq.tryPick (function :? TextBox as box -> Some box | _ -> None))

    // A round picture, or the initial of the name on the author's color, with the badge when the
    // account follows them
    let private avatar (followed: bool) (size: float) (profile: UserProfile) : IView =
        Border.create [
            Border.width size
            Border.height size
            Border.cornerRadius (CornerRadius (size / 2.0))
            Border.clipToBounds true
            Border.background (Colors.avatarFromBytes (AuthorId.toBytes profile.AuthorId))
            Border.child (
                if profile.PictureData.IsSome || profile.Picture.IsSome then
                    Feed.profileImage (Some profile) size size Stretch.UniformToFill :> IView
                else
                    TextBlock.create (Attrs.avatarText @ [
                        TextBlock.fontSize (size * 0.42)
                        TextBlock.text (nameOf profile |> Option.map (fun name -> name[0..0].ToUpper()) |> Option.defaultValue "?")
                    ]))
        ]
        |> Common.withFollowBadge followed size

    // An author of the list: picture, name, and their @name or NIP-05 address
    let private itemView (isSelected: bool) (followed: bool) (profile: UserProfile) (reference: string) : IView =
        let name = nameOf profile |> Option.defaultValue ""
        let detail =
            profile.Name
            |> Option.filter (fun handle -> not (String.IsNullOrWhiteSpace handle) && handle <> name)
            |> Option.map (fun handle -> "@" + handle)
            |> Option.orElse (profile.Nip05 |> Option.map shownNip05)
        Button.create [
            // The box keeps the focus, and its caret
            Button.focusable false
            Button.clickMode ClickMode.Press
            Button.horizontalAlignment HorizontalAlignment.Stretch
            Button.horizontalContentAlignment HorizontalAlignment.Stretch
            Button.padding (Thickness(8.0, 5.0))
            Button.cornerRadius Radius.small
            Button.background (if isSelected then Colors.selectedBackground else Brushes.Transparent)
            // The author picked is scrolled into view, when the list is too short for all of them.
            // The control is kept as the arrows move the choice: its Tag says it is the one.
            Button.tag (if isSelected then "picked" else "")
            Button.init (fun button ->
                button.GetObservable(Control.TagProperty)
                |> Observable.subscribe (fun tag -> if obj.Equals(tag, "picked") then button.BringIntoView() |> ignore)
                |> ignore)
            Button.onClick (fun e ->
                match e.Source with
                | :? Control as item -> textBoxOf item |> Option.iter (fun box -> insert box reference)
                | _ -> ())
            Button.content (
                DockPanel.create [
                    DockPanel.children [
                        Border.create [
                            Border.dock Dock.Left
                            Border.margin (Thickness(0.0, 0.0, 10.0, 0.0))
                            Border.verticalAlignment VerticalAlignment.Center
                            Border.child (avatar followed 28.0 profile)
                        ]
                        StackPanel.create [
                            StackPanel.verticalAlignment VerticalAlignment.Center
                            StackPanel.children [
                                TextBlock.create (Attrs.ellipsisText @ [
                                    TextBlock.fontWeight FontWeight.SemiBold
                                    TextBlock.text name
                                ])
                                TextBlock.create (Attrs.caption @ Attrs.ellipsisText @ [
                                    TextBlock.text (detail |> Option.defaultValue "")
                                    TextBlock.isVisible detail.IsSome
                                ])
                            ]
                        ]
                    ]
                ])
        ]
        // A new control for another author: its picture is loaded when the image is made, and
        // its click puts its own reference in
        |> View.withKey $"mention:{reference}:{profile.PictureData.IsSome}:{profile.Picture}:{followed}"
        :> IView

    /// The list: each author shown with the reference choosing them puts in the text, the one
    /// picked (`selected`) colored. It scrolls when the window has no room for all of them,
    /// neither under nor above the "@". `followed`: whether the account follows an author, whose
    /// picture then has the badge (`Feed.follows`).
    let listView (followed: AuthorId -> bool) (shown: (UserProfile * string) list) (selected: int) : IView =
        Border.create [
            Border.background Colors.popupBackground
            Border.borderBrush Colors.borderColor
            Border.borderThickness 1.0
            Border.cornerRadius Radius.medium
            Border.padding 4.0
            Border.width 300.0
            Border.child (
                ScrollViewer.create [
                    ScrollViewer.verticalScrollBarVisibility ScrollBarVisibility.Auto
                    ScrollViewer.horizontalScrollBarVisibility ScrollBarVisibility.Disabled
                    ScrollViewer.content (
                        StackPanel.create [
                            StackPanel.spacing 2.0
                            StackPanel.children [
                                for index, (profile, reference) in List.indexed shown ->
                                    itemView (index = selected) (followed profile.AuthorId) profile reference
                            ]
                        ])
                ])
        ]
