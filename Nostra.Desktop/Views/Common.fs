namespace Nostra.Desktop

open System
open System.IO
open Avalonia
open Avalonia.Controls
open Avalonia.Controls.Shapes
open Avalonia.FuncUI
open Avalonia.FuncUI.DSL
open Avalonia.FuncUI.Types
open Avalonia.Input.Platform
open Avalonia.Layout
open Avalonia.Media
open Avalonia.Media.Imaging
open Avalonia.Threading
open QRCoder
open Nostra.Desktop.Styles

module Common =
    /// Why an account without its secret key here cannot do something that needs it (sign an
    /// event, seal a message, open what is sealed for it), in the same words wherever it shows:
    /// `action` ends "it cannot ...".
    let noSecretKey (action: string) = $"This account has no secret key here: it cannot {action}."

    /// The same, for an account whose secret key is saved with a password not typed yet
    let lockedKey (action: string) = $"This account is locked: unlock it with its password to {action}."

    /// The reason, for an account that cannot sign here (`Account.signing`); none when it can
    let needsSecretKey (signing: Signing) (action: string) =
        match signing with
        | Signing.Ready -> None
        | Signing.Locked -> Some (lockedKey action)
        | Signing.NoKey -> Some (noSecretKey action)

    /// What every action that cannot be done now (`blocked`, with the reason) looks like: shown,
    /// disabled, with the reason on hover. Otherwise it is enabled once `ready` (a text typed,
    /// an upload done...), with `tip` on hover. The control must not be given `isEnabled` or a
    /// tip besides: a later render would keep the first of the two.
    let blockedUntil<'t when 't :> Control> (blocked: string option) (ready: bool) (tip: string) : IAttr<'t> list =
        match blocked with
        | Some reason ->
            [ Avalonia.Input.InputElement.isEnabled false
              Builder.AttrBuilder<'t>.CreateProperty<bool>(ToolTip.ShowOnDisabledProperty, true, ValueNone)
              ToolTip.tip reason ]
        | None ->
            [ Avalonia.Input.InputElement.isEnabled ready
              ToolTip.tip tip ]

    /// The same, for an action that is enabled whenever it is not blocked
    let blockedBy<'t when 't :> Control> (blocked: string option) (tip: string) : IAttr<'t> list =
        blockedUntil blocked true tip

    /// A position of a switch: its label, what it means (on hover), whether it is chosen, and
    /// what choosing it does
    type SwitchPosition = { Label: string; Tip: string; Chosen: bool; Choose: unit -> unit }

    /// A switch with a position for each choice: buttons side by side, the one chosen colored.
    /// `blocked` disables it, with the reason: faded, the choice still shown.
    let switch (positions: SwitchPosition list) (blocked: string option) : IView =
        let last = positions.Length - 1
        StackPanel.create [
            StackPanel.orientation Orientation.Horizontal
            StackPanel.opacity (if blocked.IsSome then 0.5 else 1.0)
            StackPanel.children [
                for index, position in List.indexed positions do
                    let background = if position.Chosen then Colors.primaryButton else Colors.cardBackground
                    let foreground = if position.Chosen then Colors.buttonText else Colors.normalText
                    Button.create [
                        Button.content position.Label
                        Button.padding (Thickness(12.0, 6.0))
                        // Rounded at the ends of the switch only
                        Button.cornerRadius (
                            if index = 0 then CornerRadius(6.0, 0.0, 0.0, 6.0)
                            elif index = last then CornerRadius(0.0, 6.0, 6.0, 0.0)
                            else CornerRadius 0.0)
                        Button.background background
                        Button.foreground foreground
                        // Fluent draws every disabled button alike, which hid the choice
                        Button.init (fun button ->
                            button.Resources["ButtonBackgroundDisabled"] <- background
                            button.Resources["ButtonForegroundDisabled"] <- foreground)
                        Button.onClick (fun _ -> position.Choose ())
                        yield! blockedBy blocked position.Tip
                    ]
            ]
        ]
        // Made again when the choice changes, as `init` gives each button its colors once
        |> View.withKey (positions |> List.map (fun position -> if position.Chosen then "1" else "0") |> String.concat "")
        :> IView

    /// An icon button (no background, an icon for its content), faded while blocked: Fluent
    /// gives a disabled button a box, which on these looked pressed rather than disabled. With
    /// `blockedBy` for its state and tip.
    let iconButton (blocked: string option) : IAttr<Button> list = [
        Button.background Brushes.Transparent
        Button.init (fun button ->
            button.Resources["ButtonBackgroundDisabled"] <- Brushes.Transparent
            button.Resources["ButtonBorderBrushDisabled"] <- Brushes.Transparent)
        Button.opacity (if blocked.IsSome then 0.4 else 1.0)
    ]

    /// A line of small text in a color, hidden when there is none. The line is there all the
    /// same: FuncUI matches children by position, and a line coming and going would shift the
    /// controls after it, making a text box after it a new one, which loses the focus.
    let note (color: IBrush) (text: string option) : IView =
        // Not Attrs.caption, which has a foreground: of two, a patch keeps the first
        TextBlock.create (Attrs.wrappedText @ [
            TextBlock.fontSize FontSizes.small
            TextBlock.foreground color
            TextBlock.text (text |> Option.defaultValue "")
            TextBlock.isVisible text.IsSome
        ])

    /// A box for a password: what is typed shows as dots, and Enter calls `onEnter`. Hidden
    /// rather than left out while it is not wanted, as FuncUI matches controls by position.
    let passwordBox (visible: bool) (placeholder: string) (text: string) (onChange: string -> unit) (onEnter: unit -> unit) : IView =
        TextBox.create [
            TextBox.isVisible visible
            TextBox.passwordChar '•'
            TextBox.placeHolderText placeholder
            TextBox.text text
            TextBox.onTextChanged onChange
            TextBox.onKeyDown (fun args ->
                if args.Key = Avalonia.Input.Key.Enter then
                    args.Handled <- true
                    onEnter ())
        ]

    /// The password boxes under a box that takes a secret key, by what is typed in it
    /// (`KeyPasswords.wanted`): beside an nsec, a password to save it encrypted with (NIP-49),
    /// typed twice, or none to save it as it is; beside an ncryptsec, the password that opens it
    let keyPasswordBoxes (wanted: KeyPasswords.Wanted) (password: string) (again: string) (onPassword: string -> unit) (onAgain: string -> unit) (onEnter: unit -> unit) : IView list =
        let placeholder =
            match wanted with
            | KeyPasswords.ItsPassword -> "Its password"
            | KeyPasswords.NewPassword | KeyPasswords.NoPassword -> "Password to save it encrypted (optional)"
        [ passwordBox (wanted <> KeyPasswords.NoPassword) placeholder password onPassword onEnter
          passwordBox (wanted = KeyPasswords.NewPassword && (password <> "" || again <> "")) "The password again" again onAgain onEnter ]

    // "← Back", without what it does
    let private backButtonOf (attrs: IAttr<Button> list) =
        Button.create ([
            Button.dock Dock.Left
            Button.verticalAlignment VerticalAlignment.Center
            Button.content "← Back"
            Button.margin (Thickness(0.0, 0.0, 12.0, 0.0))
        ] @ attrs)

    let private backButtonWith (attrs: IAttr<Button> list) (onBack: unit -> unit) =
        backButtonOf (attrs @ [ Button.onClick (fun _ -> onBack ()) ])

    /// The Back button at the left of a page's title (`pageHeader`, `columnHeaderWithBack`)
    let backButton (onBack: unit -> unit) = backButtonWith [] onBack

    // "← Back" at the left of a page's title, and the page's actions at its right
    let private headerWith (bottom: float) (title: IView) (actions: IView list) (onBack: unit -> unit) : IView =
        DockPanel.create [
            DockPanel.dock Dock.Top
            DockPanel.margin (Spacing.bottom bottom)
            DockPanel.children [
                backButton onBack
                StackPanel.create [
                    StackPanel.dock Dock.Right
                    StackPanel.orientation Orientation.Horizontal
                    StackPanel.verticalAlignment VerticalAlignment.Center
                    StackPanel.spacing 6.0
                    StackPanel.children actions
                ]
                title
            ]
        ]

    /// The head of a page over Home's columns (a picture, a video): "← Back", its title, as
    /// large as a column's, and its actions at its right
    let pageHeader (title: string) (actions: IView list) (onBack: unit -> unit) : IView =
        let title =
            TextBlock.create (Attrs.subheading @ Attrs.ellipsisText @ [
                TextBlock.verticalAlignment VerticalAlignment.Center
                TextBlock.text title
            ])
        headerWith 6.0 title actions onBack

    /// What a column of Home's head has besides its title and actions: the ✕ that closes it,
    /// the button that gives it Home's whole width (`Home.Maximized`) and gives the others
    /// theirs back, and "← Back" while it showed other pages before (a page opened in place
    /// of what it showed: `Opening.Here`). Every column closes, the feed's too. The maximize
    /// and Back buttons are always there, hidden when they do not apply: FuncUI keeps the
    /// handler a button is made with, so its must keep its meaning.
    type ColumnFrame = {
        OnClose: unit -> unit
        /// Whether it can take the whole width: not while it is the only column
        CanMaximize: bool
        /// Whether it takes the whole width now, the others hidden
        Maximized: bool
        /// Gives it the whole width, or the others theirs back
        OnMaximize: unit -> unit
        /// Whether it showed another page before the one it shows
        CanGoBack: bool
        /// Shows the page it showed before again
        OnBack: unit -> unit
        /// The account it acts as, shown in its head while there are several: its picture
        /// before the title, and a line in its color under the head
        Account: ColumnAccount option
    }

    /// The account a column acts as, as its head shows it (`ColumnFrame.Account`)
    and ColumnAccount = {
        Name: string
        /// Its color, `Colors.accountColor`
        Color: IBrush
        /// Its profile picture, small
        Picture: IView
    }

    /// The ✕ at the right of a column's title, which closes the column (`columnHeader`)
    let closeButton (onClose: unit -> unit) =
        Button.create [
            Button.dock Dock.Right
            Button.verticalAlignment VerticalAlignment.Center
            Button.margin (Thickness(6.0, 0.0, 0.0, 0.0))
            Button.padding (Thickness(8.0, 2.0))
            Button.content "✕"
            ToolTip.tip "Close this column"
            Button.onClick (fun _ -> onClose ())
        ]

    // A window's maximize and restore: one square, or two, the front one hiding a corner of
    // the one behind
    let private maximizeIcon = lazy (Geometry.Parse "M 1.5,1.5 L 10.5,1.5 L 10.5,10.5 L 1.5,10.5 Z")
    let private restoreIcon = lazy (Geometry.Parse "M 3.5,3.5 L 3.5,1.5 L 10.5,1.5 L 10.5,8.5 L 8.5,8.5 M 1.5,3.5 L 8.5,3.5 L 8.5,10.5 L 1.5,10.5 Z")

    /// The button left of a column's ✕ that gives the column Home's whole width, or gives the
    /// others theirs back (`ColumnFrame`)
    let maximizeButton (frame: ColumnFrame) =
        Button.create [
            Button.dock Dock.Right
            Button.verticalAlignment VerticalAlignment.Center
            Button.verticalContentAlignment VerticalAlignment.Center
            Button.margin (Thickness(6.0, 0.0, 0.0, 0.0))
            Button.padding (Thickness(8.0, 2.0))
            Button.isVisible frame.CanMaximize
            ToolTip.tip (if frame.Maximized then "Show the other columns again" else "Show this column alone, in the whole width")
            Button.onClick (fun _ -> frame.OnMaximize ())
            Button.content (
                // As tall as the ✕'s line, so both buttons are as tall
                Border.create [
                    Border.height 19.0
                    Border.child (
                        Path.create [
                            Path.verticalAlignment VerticalAlignment.Center
                            Path.data (if frame.Maximized then restoreIcon.Value else maximizeIcon.Value)
                            Path.stroke Colors.normalText
                            Path.strokeThickness 1.4
                        ])
                ])
        ]

    /// The class of the head of a column of Home's, which the column is dragged by to another
    /// place (`VirtualList.StripPanel`)
    let columnHandle = "column-handle"

    /// A column's head: `pageBack` is the page's own Back (Messages', from a chat to the list),
    /// which goes first, while it can go back; then the column's (`ColumnFrame`)
    let private columnHeaderWith (pageBack: (bool * (unit -> unit)) option) (title: string) (actions: IView list) (frame: ColumnFrame) : IView =
        let canGoBack, onBack, whose =
            match pageBack with
            | Some (true, onBack) -> true, onBack, "page"
            | _ -> frame.CanGoBack, frame.OnBack, "column"
        // Always there, hidden without somewhere to go back to, as tall as the ✕, so the
        // column's head is as tall as the others'. FuncUI keeps the handler a button is made
        // with: it is replaced when it goes back from the page to the column.
        let back =
            backButtonOf [
                Button.isVisible canGoBack
                Button.padding (Thickness(8.0, 2.0))
                Button.onClick ((fun _ -> onBack ()), SubPatchOptions.OnChangeOf whose)
            ]
        DockPanel.create [
            DockPanel.dock Dock.Top
            DockPanel.margin (Spacing.bottom 6.0)
            DockPanel.classes [ columnHandle ]
            // A press anywhere on it, between its buttons too, starts a drag
            DockPanel.background Brushes.Transparent
            DockPanel.children [
                // Under the head, the color of the account the column acts as. Always there, so
                // the controls after it keep theirs.
                Border.create [
                    Border.dock Dock.Bottom
                    Border.height 2.0
                    Border.margin (Spacing.top 4.0)
                    Border.cornerRadius (CornerRadius 1.0)
                    Border.isVisible frame.Account.IsSome
                    Border.background (frame.Account |> Option.map _.Color |> Option.defaultValue Brushes.Transparent)
                ]
                closeButton frame.OnClose
                maximizeButton frame
                StackPanel.create [
                    StackPanel.dock Dock.Right
                    StackPanel.orientation Orientation.Horizontal
                    StackPanel.verticalAlignment VerticalAlignment.Center
                    StackPanel.spacing 6.0
                    // Its buttons as tall as the ✕, so every column's head is as tall
                    StackPanel.init (fun panel ->
                        let style = Avalonia.Styling.Style(fun selector -> Avalonia.Styling.Selectors.OfType<Button> selector)
                        style.Setters.Add(Avalonia.Styling.Setter(Button.PaddingProperty, Thickness(8.0, 2.0)))
                        panel.Styles.Add style)
                    StackPanel.children actions
                ]
                back
                // The picture of the account the column acts as, before the title
                Border.create [
                    Border.dock Dock.Left
                    Border.verticalAlignment VerticalAlignment.Center
                    Border.margin (Thickness(0.0, 0.0, 8.0, 0.0))
                    Border.isVisible frame.Account.IsSome
                    // The tip names it: the column's cards act as it, unless set to another
                    ToolTip.tip (frame.Account |> Option.map (fun account -> $"As {account.Name}: what is done in this column is done as this account") |> Option.defaultValue "")
                    Border.child (frame.Account |> Option.map _.Picture)
                ]
                TextBlock.create (Attrs.subheading @ Attrs.ellipsisText @ [
                    TextBlock.verticalAlignment VerticalAlignment.Center
                    TextBlock.text title
                ])
            ]
        ]

    /// The head of one of Home's columns (the feed, a thread, Settings...): "← Back" while it
    /// showed another page before, its title, its actions, and at its right the button that gives
    /// it the whole width and the ✕ that closes it (`ColumnFrame`). The column is dragged by it
    /// to another place.
    let columnHeader (title: string) (actions: IView list) (frame: ColumnFrame) : IView =
        columnHeaderWith None title actions frame

    /// A column's head (`columnHeader`) whose page goes back itself while `canGoBack`, with
    /// `onBack`: Messages', from a chat to the list. Then Back is the column's.
    let columnHeaderWithBack (canGoBack: bool) (onBack: unit -> unit) (title: string) (actions: IView list) (frame: ColumnFrame) : IView =
        columnHeaderWith (Some (canGoBack, onBack)) title actions frame

    /// A count in a red badge, of what is new or unread ("99+" past 99), hidden at 0. `tip` says
    /// what it counts.
    let countBadge (count: int) (tip: string) : IView =
        Border.create [
            Border.minWidth 20.0
            Border.height 18.0
            Border.padding (Thickness(6.0, 0.0))
            Border.cornerRadius (CornerRadius 9.0)
            Border.verticalAlignment VerticalAlignment.Center
            Border.background Colors.notificationBadge
            Border.isVisible (count > 0)
            ToolTip.tip tip
            Border.child (
                TextBlock.create [
                    TextBlock.text (if count > 99 then "99+" else string count)
                    TextBlock.fontSize FontSizes.tiny
                    TextBlock.fontWeight FontWeight.Bold
                    TextBlock.foreground Brushes.White
                    TextBlock.horizontalAlignment HorizontalAlignment.Center
                    TextBlock.verticalAlignment VerticalAlignment.Center
                ])
        ]

    /// A tab of a bar (`tabBar`): its label, and a count of what is new in it (`countBadge`, with
    /// `countTip`) when there is some. A rectangle on the cards' color; the tab shown is in the
    /// accent color, which it keeps under the pointer. `onClick` must choose the same tab at every
    /// render: FuncUI keeps the handler a button was created with.
    let tab (selected: bool) (label: string) (count: int) (countTip: string) (onClick: unit -> unit) : IView =
        Button.create [
            Button.padding (Thickness(15.0, 8.0))
            Button.margin (Thickness(0.0, 0.0, 5.0, 5.0))
            Button.background (if selected then Colors.primaryButton else Colors.cardBackground)
            Button.foreground (if selected then Colors.buttonText else Colors.normalText)
            Button.onClick (fun _ -> onClick ())
            // The theme gives a hovered or pressed button its own colors. Set once, as the
            // button is made: a tab is made anew when it is chosen or left (its key).
            Button.init (fun button ->
                if selected then
                    button.Resources["ButtonBackgroundPointerOver"] <- Colors.primaryButton
                    button.Resources["ButtonBackgroundPressed"] <- Colors.primaryButton
                    button.Resources["ButtonForegroundPointerOver"] <- Colors.buttonText
                    button.Resources["ButtonForegroundPressed"] <- Colors.buttonText)
            Button.content (
                StackPanel.create [
                    StackPanel.orientation Orientation.Horizontal
                    StackPanel.spacing 6.0
                    StackPanel.children [
                        TextBlock.create [
                            TextBlock.verticalAlignment VerticalAlignment.Center
                            TextBlock.text label
                        ]
                        countBadge count countTip
                    ]
                ])
        ]
        |> View.withKey (if selected then "selected-tab" else "tab")
        :> IView

    /// Tabs (`tab`), one after the other, on more lines when they do not fit
    let tabBar (attrs: IAttr<WrapPanel> list) (tabs: IView list) : IView =
        WrapPanel.create ([ WrapPanel.orientation Orientation.Horizontal; WrapPanel.children tabs ] @ attrs)

    let monospace = FontFamily("Cascadia Mono, Consolas, DejaVu Sans Mono, monospace")

    /// For emoji alone, as reactions: the color emoji fonts first. The default font draws some
    /// (❤️, 😂) without color, as DejaVu Sans does, which holds the smileys.
    let emojiFont = FontFamily("Noto Color Emoji, Segoe UI Emoji, Apple Color Emoji, Twemoji Mozilla, sans-serif")

    /// An emoji as `emojiFont` draws it in color: a character followed by U+FE0F, the emoji
    /// presentation selector (❤️), without the selector. With it, Avalonia drew the white heart
    /// of a text font.
    let emojiShown (emoji: string) =
        if emoji.Length = 2 && emoji[1] = '️' then emoji.Substring(0, 1) else emoji

    /// A custom emoji (NIP-30): its picture, `height` high. It is its :shortcode: as text when
    /// note pictures are not displayed (`choice`, which also says whether it is cached), or when
    /// its picture cannot be read (an SVG, a dead link). The picture is drawn `lift` higher than it
    /// is placed, its text where it is.
    let customEmoji (choice: PictureChoice) (height: float) (lift: float) (shortcode: string) (url: string) : IView =
        let text = $":{shortcode}:"
        if choice = DoNotDisplay then
            TextBlock.create [ TextBlock.verticalAlignment VerticalAlignment.Center; TextBlock.text text ]
        else
            let source = PictureSource.ofChoice choice PictureCache.emoji url
            // FuncUI runs init once, when it creates the control: another emoji makes another one
            Border.create [
                Border.verticalAlignment VerticalAlignment.Center
                Border.init (fun border ->
                    let image = Image(Height = height, MaxWidth = 4.0 * height, Stretch = Stretch.Uniform, RenderTransform = TranslateTransform(0.0, -lift))
                    // The loader sets the picture before it says it is done
                    image.PropertyChanged.Add(fun e ->
                        if e.Property = AsyncImageLoader.ImageLoader.IsLoadingProperty
                           && not (AsyncImageLoader.ImageLoader.GetIsLoading image)
                           && isNull image.Source then
                            border.Child <- TextBlock(Text = text, VerticalAlignment = VerticalAlignment.Center))
                    border.Child <- image
                    AsyncImageLoader.ImageLoader.SetSource(image, source))
            ]
            |> View.withKey source
            :> IView

    /// A reaction's emoji as it shows (`NoteInteractions.emoji`), in `emojiFont` at `size`; or
    /// the picture of its custom emoji (NIP-30), drawn as note pictures are (`choice`), a little
    /// taller than an emoji of that size
    let reactionGlyph (choice: PictureChoice) (size: float) (emoji: string) (picture: string option) : IView =
        match picture with
        | Some url -> customEmoji choice (round (size * 1.4)) 0.0 (emoji.Trim ':') url
        | None ->
            TextBlock.create [
                TextBlock.fontFamily emojiFont
                TextBlock.fontSize size
                TextBlock.horizontalAlignment HorizontalAlignment.Center
                TextBlock.verticalAlignment VerticalAlignment.Center
                TextBlock.text (emojiShown emoji)
            ]

    /// How long before `now` something was posted at `createdAt`, in its largest unit:
    /// now, 1m, 17h, 2d, 3w, 9mo, 1y. Both are UTC.
    let age (now: DateTime) (createdAt: DateTime) =
        let span = now - createdAt
        let days = span.TotalDays
        if span.TotalMinutes < 1.0 then "now"
        elif span.TotalHours < 1.0 then $"{int span.TotalMinutes}m"
        elif days < 1.0 then $"{int span.TotalHours}h"
        elif days < 7.0 then $"{int days}d"
        elif days < 30.0 then $"{int (days / 7.0)}w"
        elif days < 365.0 then $"{max 1 (int (days / 30.44))}mo"
        else $"{max 1 (int (days / 365.25))}y"

    /// The date and time of `createdAt` (UTC), in local time, in full
    let fullDate (createdAt: DateTime) =
        DateTime.SpecifyKind(createdAt, DateTimeKind.Utc).ToLocalTime().ToString("ddd, MMM d, yyyy, HH:mm:ss")

    // The ages on screen, with when what each one tells about was posted. A timer brings them up
    // to date: a note is drawn again only when it changes.
    let private agesShown = System.Runtime.CompilerServices.ConditionalWeakTable<TextBlock, DateTime ref>()
    let private ageTimer =
        lazy (
            let timer = DispatcherTimer(Interval = TimeSpan.FromSeconds 20.0)
            timer.Tick.Add (fun _ ->
                let now = DateTime.UtcNow
                for KeyValue (block, createdAt) in agesShown do
                    block.Text <- age now createdAt.Value)
            timer.Start())

    /// The text of a TextBlock: how long ago `createdAt` (UTC) was (see `age`), kept up to date.
    /// Use it in place of `TextBlock.text`.
    let ageText (createdAt: DateTime) : IAttr<TextBlock> =
        Builder.AttrBuilder<TextBlock>.CreateProperty<DateTime>(
            "Common.ageText",
            createdAt,
            ValueNone,
            ValueSome (fun (block: TextBlock, createdAt) ->
                if createdAt = DateTime.MinValue then
                    // The attribute was taken away
                    agesShown.Remove block |> ignore
                    block.Text <- ""
                else
                    agesShown.AddOrUpdate(block, ref createdAt)
                    block.Text <- age DateTime.UtcNow createdAt
                    ageTimer.Force()),
            ValueNone,
            fun () -> DateTime.MinValue)

    // Two sheets, the front one hiding a corner of the one behind
    let private copyIcon = lazy (Geometry.Parse "M 10,3 L 10,1 L 1,1 L 1,11 L 3,11 M 5,5 L 14,5 L 14,15 L 5,15 Z")
    let private checkIcon = lazy (Geometry.Parse "M 2,8.5 L 6,12.5 L 14,3.5")

    /// How long the copy button shows that it copied
    let private copiedFor = TimeSpan.FromSeconds 1.5

    /// A button that copies `text` to the clipboard. Once it copied, its icon is a check mark for a moment.
    let copyButton (text: string) : IView =
        // The component keeps the text it was created with: another text needs another component
        Component.create ($"copy:{text}", fun context ->
            let copied = context.useState false
            Button.create [
                Button.padding (Thickness 8.0)
                Button.verticalAlignment VerticalAlignment.Stretch
                Button.verticalContentAlignment VerticalAlignment.Center
                ToolTip.tip (if copied.Current then "Copied" else "Copy to clipboard")
                Button.onClick (fun args ->
                    let clipboard =
                        match args.Source with
                        | :? Visual as visual -> TopLevel.GetTopLevel visual |> Option.ofObj |> Option.bind (_.Clipboard >> Option.ofObj)
                        | _ -> None
                    match clipboard with
                    | Some clipboard ->
                        clipboard.SetTextAsync text |> ignore
                        copied.Set true
                        DispatcherTimer.RunOnce((fun () -> copied.Set false), copiedFor) |> ignore
                    | None -> ())
                Button.content (
                    Path.create [
                        Path.data (if copied.Current then checkIcon.Value else copyIcon.Value)
                        Path.stroke (if copied.Current then Colors.connected else Colors.normalText)
                        Path.strokeThickness 1.6
                        Path.strokeLineCap PenLineCap.Round
                        Path.strokeJoin PenLineJoin.Round
                    ]
                )
            ])

    /// How tall a box of one line is: the copy button beside a box is as tall
    let private boxHeight = 32.0

    /// A value to read and copy: a read-only box with a copy button beside it. A `masked` value is
    /// shown as dots, and copied as it is.
    let copyableBox (value: string) (masked: bool) : IView =
        DockPanel.create [
            DockPanel.children [
                Border.create [
                    Border.dock Dock.Right
                    Border.margin (Thickness(6.0, 0.0, 0.0, 0.0))
                    // Beside the first line of a box of several
                    Border.verticalAlignment VerticalAlignment.Top
                    Border.height boxHeight
                    Border.child (copyButton value)
                ]
                TextBox.create [
                    TextBox.text value
                    TextBox.isReadOnly true
                    TextBox.minHeight boxHeight
                    TextBox.fontFamily monospace
                    TextBox.fontSize FontSizes.small
                    TextBox.textWrapping TextWrapping.Wrap
                    TextBox.verticalContentAlignment VerticalAlignment.Center
                    TextBox.passwordChar (if masked then '•' else '\000')
                ]
            ]
        ]

    /// A value to read and copy, under its label. A `masked` value is shown as dots, and copied as it is.
    let copyableField (label: string) (value: string) (masked: bool) : IView =
        StackPanel.create [
            StackPanel.orientation Orientation.Vertical
            StackPanel.spacing 4.0
            StackPanel.children [
                TextBlock.create (Attrs.caption @ [ TextBlock.text label ])
                copyableBox value masked
            ]
        ]

    /// The QR code of `text`, `size` pixels wide, dark on white
    let qrCode (text: string) (size: float) : IView =
        Image.create [
            Image.width size
            Image.height size
            Image.stretch Stretch.Uniform
            // Made when the image is created: the key gives another text another image
            Image.init (fun image ->
                use generator = new QRCodeGenerator()
                use data = generator.CreateQrCode(text, QRCodeGenerator.ECCLevel.M)
                // Drawn larger than shown, so it stays sharp on screens that scale
                let pixelsPerModule = max 1 (int (ceil (2.0 * size / float data.ModuleMatrix.Count)))
                use renderer = new PngByteQRCode(data)
                let png = renderer.GetGraphic pixelsPerModule
                use stream = new MemoryStream(png)
                image.Source <- new Bitmap(stream)
                RenderOptions.SetBitmapInterpolationMode(image, BitmapInterpolationMode.HighQuality))
        ]
        |> View.withKey $"qr:{text}"
        :> IView

    // The badge of an author the account follows, in a box of 16 by 16: a shield, its top a little
    // pointed, and a check mark on it
    let private shieldShape = lazy (Geometry.Parse "M 8,0.8 L 14.4,2.9 V 7.6 C 14.4,11.3 11.8,14 8,15.4 C 4.2,14 1.6,11.3 1.6,7.6 V 2.9 Z")
    let private shieldCheck = lazy (Geometry.Parse "M 5,8.1 L 7.1,10.2 L 11,6")

    /// The badge on the picture of an author the account follows, for a picture `pictureSize`
    /// across: a shield in the accent color (the selected tab's, the new-note button's) with a
    /// white check, just past the picture's top right edge. 13 across on a picture of 40, and
    /// never under 8, so it reads on the smallest pictures too.
    let followBadge (pictureSize: float) : IView =
        let size = max 8.0 (pictureSize * 13.0 / 40.0)
        let past = pictureSize * 3.0 / 40.0
        Viewbox.create [
            Viewbox.width size
            Viewbox.height size
            Viewbox.horizontalAlignment HorizontalAlignment.Right
            Viewbox.verticalAlignment VerticalAlignment.Top
            Viewbox.margin (Thickness(0.0, -past, -past, 0.0))
            ToolTip.tip "You follow them"
            Viewbox.child (
                Canvas.create [
                    Canvas.width 16.0
                    Canvas.height 16.0
                    Canvas.children [
                        Path.create [
                            Path.data shieldShape.Value
                            Path.fill Colors.primaryButton
                        ]
                        Path.create [
                            Path.data shieldCheck.Value
                            Path.stroke Colors.buttonText
                            Path.strokeThickness 1.7
                            Path.strokeLineCap PenLineCap.Round
                            Path.strokeJoin PenLineJoin.Round
                        ]
                    ]
                ])
        ]

    /// A profile picture `size` across, with the badge when the account follows its author
    /// (`followBadge`). Always in a panel of the picture's size, the badge last, so that the
    /// picture keeps its control when the badge comes or goes.
    let withFollowBadge (followed: bool) (size: float) (picture: IView) : IView =
        Panel.create [
            Panel.width size
            Panel.height size
            Panel.children [
                picture
                if followed then followBadge size
            ]
        ]

    /// Makes a control do something on a left click that opens no page, such as a picture of a
    /// note the image viewer (a page opens with `opensPage`). The press is marked handled, so a
    /// note card around it does not open its thread too, as with the links in a card. FuncUI
    /// keeps the handler a control was created with: it is replaced when `key`, which names what
    /// it does, changes.
    let opensOnClick (key: string) (action: unit -> unit) : IAttr<Border> list = [
        Border.cursor (new Avalonia.Input.Cursor(Avalonia.Input.StandardCursorType.Hand))
        Border.onPointerPressed (
            (fun e ->
                match e.Source with
                | :? Visual as source when e.GetCurrentPoint(source).Properties.IsLeftButtonPressed ->
                    e.Handled <- true
                    action ()
                | _ -> ()),
            SubPatchOptions.OnChangeOf key)
    ]

    /// "Open here" and "Open right", the items of a menu that open a page (`Opening`). FuncUI
    /// keeps the handler an item was created with: it is replaced when `key`, which names what
    /// they open, changes.
    let openingItems (key: string) (opens: Opening -> unit) : IView list = [
        MenuItem.create [
            MenuItem.header "Open here"
            MenuItem.onClick ((fun _ -> opens Here), SubPatchOptions.OnChangeOf key)
        ]
        MenuItem.create [
            MenuItem.header "Open right"
            MenuItem.onClick ((fun _ -> opens Right), SubPatchOptions.OnChangeOf key)
        ]
    ]

    /// A menu item checked or not, as a radio button: the account a card acts as, the feed an
    /// account's Home shows
    let menuChecked (isChecked: bool) : IAttr<MenuItem> list = [
        Builder.AttrBuilder<MenuItem>.CreateProperty<MenuItemToggleType>(MenuItem.ToggleTypeProperty, MenuItemToggleType.Radio, ValueNone)
        Builder.AttrBuilder<MenuItem>.CreateProperty<bool>(MenuItem.IsCheckedProperty, isChecked, ValueNone)
    ]

    /// The menu of what opens a page: "Open here" and "Open right" (`openingItems`)
    let openingMenu (key: string) (opens: Opening -> unit) : IView<ContextMenu> =
        ContextMenu.create [ ContextMenu.viewItems (openingItems key opens) ]

    /// Where a press of a pointer's button opens a page: the left button's in place of what its
    /// column shows, the middle button's in a new column right of it. Other buttons open none.
    let openingOf (e: Avalonia.Input.PointerPressedEventArgs) =
        match e.Source with
        | :? Visual as source ->
            match e.GetCurrentPoint(source).Properties.PointerUpdateKind with
            | Avalonia.Input.PointerUpdateKind.LeftButtonPressed -> Some Here
            | Avalonia.Input.PointerUpdateKind.MiddleButtonPressed -> Some Right
            | _ -> None
        | _ -> None

    /// Makes a control open a page (`Opening`), such as a profile picture its author's: a left
    /// click in place of what its column shows, a middle click in a new column right of it, and
    /// its menu (a right click) has both. The press is marked handled, so a note card around it
    /// does not open its thread too, as with the links in a card. FuncUI keeps the handlers a
    /// control was created with: they are replaced when `key`, which names what it opens, changes.
    let opensPage<'t when 't :> Control> (key: string) (opens: Opening -> unit) : IAttr<'t> list = [
        Avalonia.Input.InputElement.cursor<'t> (new Avalonia.Input.Cursor(Avalonia.Input.StandardCursorType.Hand))
        Avalonia.Input.InputElement.onPointerPressed<'t> (
            (fun e ->
                match openingOf e with
                | Some opening ->
                    e.Handled <- true
                    opens opening
                | None -> ()),
            SubPatchOptions.OnChangeOf key)
        Control.contextMenu<'t> (openingMenu key opens)
    ]

    /// Makes a button open a page, as `opensPage` does a control: a click in place of what its
    /// column shows, a middle click in a new column right of it, and its menu has both
    let buttonOpens (key: string) (opens: Opening -> unit) : IAttr<Button> list = [
        Button.onClick ((fun _ -> opens Here), SubPatchOptions.OnChangeOf key)
        // A button takes the left button's presses only
        Button.onPointerPressed (
            (fun e ->
                match openingOf e with
                | Some Right ->
                    e.Handled <- true
                    opens Right
                | _ -> ()),
            SubPatchOptions.OnChangeOf key)
        Button.contextMenu (openingMenu key opens)
    ]

    /// A relay's address without its scheme: nos.lol for wss://nos.lol/
    let relayHost (relay: string) =
        match Uri.TryCreate(relay.Trim(), UriKind.Absolute) with
        | true, uri ->
            let port = if uri.IsDefaultPort then "" else $":{uri.Port}"
            uri.Host + port + uri.AbsolutePath.TrimEnd '/'
        | _ -> relay

    /// A relay's name: the one its information document (NIP-11) gives, or its address
    let relayName (relay: string) (document: RelayDocument option) =
        document
        |> Option.bind RelayDocument.document
        |> Option.bind _.Name
        |> Option.defaultWith (fun () -> relayHost relay)

    /// A site's icon, `size` pixels wide, with rounded corners. While it loads, and when there is
    /// none or it cannot be read, the first letter of `name` stands in for it, on a color of the
    /// site's own (from its `host`).
    let siteIcon (host: string) (name: string) (icon: string option) (size: float) : IView =
        let corners = CornerRadius (size / 4.0)
        // The component keeps what it was created with: another icon needs another component
        let letter = name |> Seq.tryHead |> Option.map (string >> _.ToUpperInvariant()) |> Option.defaultValue "?"
        Component.create ($"site-icon:{size}:{host}:{icon}:{letter}", fun context ->
            let loaded = context.useState false
            Panel.create [
                Panel.width size
                Panel.height size
                Panel.children [
                    Border.create [
                        Border.cornerRadius corners
                        Border.isVisible (not loaded.Current)
                        Border.background (Colors.avatarFromBytes (Security.Cryptography.SHA256.HashData(Text.Encoding.UTF8.GetBytes host)))
                        Border.child (
                            TextBlock.create (Attrs.avatarText @ [
                                TextBlock.fontSize (size / 2.0)
                                TextBlock.text letter
                            ]))
                    ]
                    match icon with
                    | Some url ->
                        Border.create [
                            Border.cornerRadius corners
                            Border.clipToBounds true
                            Border.child (
                                Image.create [
                                    Image.stretch Stretch.UniformToFill
                                    Image.init (fun image ->
                                        image.GetObservable Image.SourceProperty
                                        |> Observable.subscribe (fun source -> loaded.Set (not (isNull source)))
                                        |> ignore
                                        AsyncImageLoader.ImageLoader.SetSource(image, url))
                                ])
                        ]
                    | None -> ()
                ]
            ])

    /// A relay's icon (NIP-11), `size` pixels wide, with rounded corners. While it loads, and when
    /// the relay has none or it cannot be read, the first letter of its name stands in
    /// for it, on a color of the relay's own.
    let relayIcon (relay: string) (document: RelayDocument option) (size: float) : IView =
        let icon = document |> Option.bind RelayDocument.document |> Option.bind _.Icon
        siteIcon (relayHost relay) (relayName relay document) icon size

    /// A relay in a list: its icon, its name and its address. A click on them opens the relay's
    /// page (`openPage`, see `opensPage`). `extra` is drawn at the row's right end.
    let relayRow (relay: string) (document: RelayDocument option) (openPage: Opening -> unit) (extra: IView list) : IView =
        DockPanel.create [
            DockPanel.children [
                StackPanel.create [
                    StackPanel.dock Dock.Right
                    StackPanel.orientation Orientation.Horizontal
                    StackPanel.verticalAlignment VerticalAlignment.Center
                    StackPanel.spacing 6.0
                    StackPanel.margin (Thickness(10.0, 0.0, 0.0, 0.0))
                    StackPanel.children extra
                ]
                Border.create (opensPage $"relay:{relay}" openPage @ [
                    // So the whole row can be clicked, between the letters too
                    Border.background Brushes.Transparent
                    ToolTip.tip "Show the relay's page"
                    Border.child (
                        DockPanel.create [
                            DockPanel.children [
                                Border.create [
                                    Border.dock Dock.Left
                                    Border.verticalAlignment VerticalAlignment.Center
                                    Border.margin (Thickness(0.0, 0.0, 10.0, 0.0))
                                    Border.child (relayIcon relay document 28.0)
                                ]
                                StackPanel.create [
                                    StackPanel.verticalAlignment VerticalAlignment.Center
                                    StackPanel.children [
                                        TextBlock.create (Attrs.ellipsisText @ [
                                            TextBlock.fontWeight FontWeight.SemiBold
                                            TextBlock.text (relayName relay document)
                                        ])
                                        TextBlock.create (Attrs.caption @ Attrs.ellipsisText @ [ TextBlock.text relay ])
                                    ]
                                ]
                            ]
                        ])
                ])
            ]
        ]

    /// A card of a page of details: its title and actions, a line on what it shows, then its body
    let infoCard (title: string) (actions: IView list) (description: string) (body: IView list) : IView =
        Border.create (Attrs.card @ [
            Border.child (
                StackPanel.create [
                    StackPanel.orientation Orientation.Vertical
                    StackPanel.spacing 10.0
                    StackPanel.children [
                        DockPanel.create [
                            DockPanel.children [
                                StackPanel.create [
                                    StackPanel.dock Dock.Right
                                    StackPanel.orientation Orientation.Horizontal
                                    StackPanel.spacing 6.0
                                    StackPanel.children actions
                                ]
                                TextBlock.create (Attrs.subheading @ [
                                    TextBlock.verticalAlignment VerticalAlignment.Center
                                    TextBlock.text title
                                ])
                            ]
                        ]
                        TextBlock.create (Attrs.caption @ Attrs.wrappedText @ [ TextBlock.text description ])
                        yield! body
                    ]
                ]
            )
        ])

    /// The bits of proof of work (NIP-13) to give events, from 0 to `ProofOfWork.maxBits`, typed
    /// or stepped. `onChange` is the one of the first render, as the control keeps its handler.
    /// It also hears the values the view sets, which are the model's already.
    let proofOfWorkInput (bits: int) (enabled: bool) (onChange: int -> unit) : IView =
        NumericUpDown.create [
            NumericUpDown.minimum 0M
            NumericUpDown.maximum (decimal ProofOfWork.maxBits)
            NumericUpDown.increment 1M
            NumericUpDown.formatString "0"
            NumericUpDown.value (Nullable (decimal bits))
            NumericUpDown.isEnabled enabled
            NumericUpDown.width 120.0
            NumericUpDown.init (fun input ->
                input.ValueChanged.Add (fun e ->
                    // Empty while the text is erased
                    if e.NewValue.HasValue then onChange (ProofOfWork.clamp (int e.NewValue.Value))))
        ]

    /// Two views side by side, each half as wide
    let sideBySide (left: IView) (right: IView) : IView =
        Grid.create [
            Grid.columnDefinitions "*,12,*"
            Grid.children [
                Border.create [ Grid.column 0; Border.child left ]
                Border.create [ Grid.column 2; Border.child right ]
            ]
        ]

    /// How wide the QR code beside fields is
    let qrCodeSize = 150.0

    /// A picture beside fields, as a QR code beside the fields that show its value
    let besideFields (picture: IView) (fields: IView list) : IView =
        Grid.create [
            Grid.columnDefinitions "Auto,*"
            Grid.children [
                Border.create [
                    Grid.column 0
                    Border.verticalAlignment VerticalAlignment.Top
                    Border.child picture
                ]
                StackPanel.create [
                    Grid.column 1
                    StackPanel.margin (Thickness(15.0, 0.0, 0.0, 0.0))
                    StackPanel.orientation Orientation.Vertical
                    StackPanel.spacing 10.0
                    StackPanel.children fields
                ]
            ]
        ]

    /// The QR code of a value beside the fields that show it, as a key is shown
    let withQrCode (value: string) (fields: IView list) : IView =
        besideFields (qrCode value qrCodeSize) fields
