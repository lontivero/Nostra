namespace Nostra.Desktop

open Avalonia
open Avalonia.Controls
open Avalonia.FuncUI.DSL
open Avalonia.FuncUI.Types
open Avalonia.Layout
open Avalonia.Media

module Styles =
    // Colors
    module Colors =
        let connected = Brushes.Green :> IBrush
        let connecting = Brushes.Orange :> IBrush
        let disconnected = Brushes.Gray :> IBrush
        let error = Brushes.Red :> IBrush
        let muted = Brushes.Gray :> IBrush
        let accent = Brushes.Purple :> IBrush
        let link = Brushes.CornflowerBlue :> IBrush
        let buttonText = Brushes.White :> IBrush
        let primaryButton = SolidColorBrush(Color.FromRgb(88uy, 101uy, 242uy)) :> IBrush // Discord-like blue
        let secondaryButton = Brushes.Gray :> IBrush
        let dangerButton = SolidColorBrush(Color.FromRgb(237uy, 66uy, 69uy)) :> IBrush

        // The round button that opens the compose box: the accent of the primary buttons
        let composeButton = primaryButton
        let composeButtonHover = SolidColorBrush(Color.FromRgb(114uy, 125uy, 245uy)) :> IBrush
        let composeButtonPressed = SolidColorBrush(Color.FromRgb(71uy, 82uy, 196uy)) :> IBrush

        // Sidebar colors (Gossip-like dark theme)
        let sidebarBackground = SolidColorBrush(Color.FromRgb(32uy, 34uy, 37uy)) :> IBrush
        let statusPanelBackground = SolidColorBrush(Color.FromRgb(24uy, 25uy, 28uy)) :> IBrush
        let selectedBackground = SolidColorBrush(Color.FromArgb(60uy, 88uy, 101uy, 242uy)) :> IBrush
        let selectedText = Brushes.White :> IBrush
        let normalText = SolidColorBrush(Color.FromRgb(185uy, 187uy, 190uy)) :> IBrush
        let statsText = SolidColorBrush(Color.FromRgb(114uy, 118uy, 125uy)) :> IBrush

        // Content area
        let contentBackground = SolidColorBrush(Color.FromRgb(54uy, 57uy, 63uy)) :> IBrush
        let cardBackground = SolidColorBrush(Color.FromArgb(30uy, 100uy, 100uy, 100uy)) :> IBrush
        let cardBackgroundAlt = SolidColorBrush(Color.FromArgb(20uy, 100uy, 100uy, 100uy)) :> IBrush
        let statusBarBackground = SolidColorBrush(Color.FromArgb(30uy, 0uy, 0uy, 0uy)) :> IBrush
        let feedEventBackground = SolidColorBrush(Color.FromArgb(20uy, 80uy, 80uy, 100uy)) :> IBrush
        let quotedEventBackground = SolidColorBrush(Color.FromArgb(30uy, 100uy, 100uy, 255uy)) :> IBrush
        let inputBackground = SolidColorBrush(Color.FromRgb(64uy, 68uy, 75uy)) :> IBrush

        // Markdown in notes: code, and the bar along a quote
        let codeBackground = SolidColorBrush(Color.FromArgb(90uy, 0uy, 0uy, 0uy)) :> IBrush
        let inlineCodeBackground = SolidColorBrush(Color.FromArgb(28uy, 255uy, 255uy, 255uy)) :> IBrush
        let quoteBar = SolidColorBrush(Color.FromRgb(90uy, 94uy, 102uy)) :> IBrush
        // Headings, apart from the text, as njump.me draws them: its pink (#e32a6d), lighter on
        // the app's grey to read as well as there (3.6 to 1 against the content background)
        let heading = SolidColorBrush(Color.FromRgb(240uy, 88uy, 143uy)) :> IBrush

        // Gold: zaps in the notifications
        let proofOfWork = SolidColorBrush(Color.FromRgb(214uy, 168uy, 74uy)) :> IBrush
        // Over the compose box while files are dragged over it: what it covers shows through a little
        let dropHintBackground = SolidColorBrush(Color.FromArgb(225uy, 32uy, 34uy, 37uy)) :> IBrush
        // What went wrong without being an error, such as a note a relay refused
        let warning = SolidColorBrush(Color.FromRgb(230uy, 145uy, 56uy)) :> IBrush
        // Readable on the dark cards, as Brushes.Green is not
        let success = SolidColorBrush(Color.FromRgb(67uy, 181uy, 129uy)) :> IBrush
        // The sidebar's bell while there are new notifications, and the count beside it
        let notification = SolidColorBrush(Color.FromRgb(250uy, 176uy, 5uy)) :> IBrush
        let notificationBadge = SolidColorBrush(Color.FromRgb(237uy, 66uy, 69uy)) :> IBrush
        // Under a notification that is new since the page was last looked at
        let newNotificationBackground = SolidColorBrush(Color.FromArgb(22uy, 250uy, 176uy, 5uy)) :> IBrush

        // Account and popup colors
        let mutedText = SolidColorBrush(Color.FromRgb(114uy, 118uy, 125uy)) :> IBrush
        let popupBackground = SolidColorBrush(Color.FromRgb(47uy, 49uy, 54uy)) :> IBrush
        let borderColor = SolidColorBrush(Color.FromRgb(60uy, 63uy, 68uy)) :> IBrush

        let avatarFromBytes (bytes: byte array) =
            if bytes.Length >= 3 then
                SolidColorBrush(Color.FromRgb(bytes.[0], bytes.[1], bytes.[2])) :> IBrush
            else
                SolidColorBrush(Color.FromRgb(100uy, 100uy, 200uy)) :> IBrush

        /// A color of an account's, from its public key: a hue of its own, as bright as the
        /// others, so that it reads on the dark background. An avatar's color (`avatarFromBytes`)
        /// can be nearly black. Two keys can get hues close together: `accountColorAt` tells the
        /// first accounts apart.
        let accountColor =
            let cache = System.Collections.Concurrent.ConcurrentDictionary<string, IBrush>()
            fun (key: byte array) ->
                cache.GetOrAdd(System.Convert.ToHexString key, fun _ ->
                    let hue = if key.Length >= 2 then float ((int key.[0] <<< 8) ||| int key.[1]) / 65536.0 * 360.0 else 240.0
                    SolidColorBrush(HslColor(1.0, hue, 0.62, 0.62).ToRgb()) :> IBrush)

        // Hues far apart, in the order the accounts get them: blue, orange, green, pink, yellow,
        // violet, teal, red
        let private accountPalette =
            [| 210.0; 30.0; 140.0; 330.0; 55.0; 270.0; 180.0; 0.0 |]
            |> Array.map (fun hue -> SolidColorBrush(HslColor(1.0, hue, 0.62, 0.62).ToRgb()) :> IBrush)

        /// The color that marks what is done as an account (its columns' heads, the cards set to
        /// act as it, the compose box writing as it, its row in the sidebar), by its place among
        /// the accounts: the first eight have hues far apart, the others one from their key
        let accountColorAt (index: int) (key: byte array) =
            if index >= 0 && index < accountPalette.Length then accountPalette.[index] else accountColor key

    // Font sizes
    module FontSizes =
        let tiny = 11.0
        let small = 12.0
        let normal = 14.0
        let medium = 16.0
        let large = 18.0

    // Dimensions
    module Dimensions =
        let avatarSize = 40.0
        let avatarRadius = 20.0
        let sidebarWidth = 220.0
        // The sidebar with its icons alone, while Home shows more columns than two
        let compactSidebarWidth = 64.0
        let followedPanelWidth = 200.0
        let relayInputWidth = 300.0
        let searchInputWidth = 450.0
        let maxContentWidth = 500.0

    // Spacing and margins
    module Spacing =
        let none = Thickness 0.0
        let tiny = Thickness 5.0
        let small = Thickness 10.0
        let medium = Thickness 15.0

        let horizontal s = Thickness(s, 0.0, 0.0, 0.0)
        let vertical s = Thickness(0.0, s, 0.0, 0.0)
        let bottom s = Thickness(0.0, 0.0, 0.0, s)
        let top s = Thickness(0.0, s, 0.0, 0.0)

    // Corner radius
    module Radius =
        let small = CornerRadius 3.0
        let medium = CornerRadius 5.0
        let large = CornerRadius 8.0
        let circular = CornerRadius 20.0

    // Reusable attribute builders
    module Attrs =
        // Text styles
        let heading: IAttr<TextBlock> list = [
            TextBlock.fontSize FontSizes.large
            TextBlock.fontWeight FontWeight.Bold
        ]

        let subheading: IAttr<TextBlock> list = [
            TextBlock.fontSize FontSizes.medium
            TextBlock.fontWeight FontWeight.Bold
        ]

        let caption: IAttr<TextBlock> list = [
            TextBlock.fontSize FontSizes.small
            TextBlock.foreground Colors.muted
        ]

        let tinyText: IAttr<TextBlock> list = [
            TextBlock.fontSize FontSizes.tiny
            TextBlock.foreground Colors.muted
        ]

        let wrappedText: IAttr<TextBlock> list = [
            TextBlock.textWrapping TextWrapping.Wrap
        ]

        let ellipsisText: IAttr<TextBlock> list = [
            TextBlock.textTrimming TextTrimming.CharacterEllipsis
        ]

        // Container styles
        let card: IAttr<Border> list = [
            Border.padding Spacing.medium
            Border.cornerRadius Radius.large
            Border.background Colors.cardBackground
        ]

        let cardSmall: IAttr<Border> list = [
            Border.padding Spacing.tiny
            Border.cornerRadius Radius.small
            Border.background Colors.cardBackgroundAlt
        ]

        let feedEvent: IAttr<Border> list = [
            Border.padding Spacing.small
            Border.cornerRadius Radius.medium
            Border.background Colors.feedEventBackground
        ]

        // A note quoted by another: the same card as a feed note, on another background
        let quotedEvent: IAttr<Border> list = [
            Border.padding Spacing.small
            Border.cornerRadius Radius.medium
            Border.background Colors.quotedEventBackground
        ]

        let statusBar: IAttr<Border> list = [
            Border.dock Dock.Bottom
            Border.padding Spacing.small
            Border.background Colors.statusBarBackground
        ]

        // Avatar style
        let avatar: IAttr<Border> list = [
            Border.width Dimensions.avatarSize
            Border.height Dimensions.avatarSize
            Border.cornerRadius Radius.circular
            Border.verticalAlignment VerticalAlignment.Top
        ]

        let avatarText: IAttr<TextBlock> list = [
            TextBlock.horizontalAlignment HorizontalAlignment.Center
            TextBlock.verticalAlignment VerticalAlignment.Center
            TextBlock.foreground Colors.buttonText
            TextBlock.fontWeight FontWeight.Bold
            TextBlock.fontSize FontSizes.medium
        ]

        // Button styles
        let primaryButton: IAttr<Button> list = [
            Button.background Colors.primaryButton
            Button.foreground Colors.buttonText
        ]

        let secondaryButton: IAttr<Button> list = [
            Button.background Colors.secondaryButton
            Button.foreground Colors.buttonText
        ]

        let dangerButton: IAttr<Button> list = [
            Button.background Colors.dangerButton
            Button.foreground Colors.buttonText
        ]

        // Stats panel text
        let statsText: IAttr<TextBlock> list = [
            TextBlock.fontSize FontSizes.tiny
            TextBlock.foreground Colors.statsText
            TextBlock.fontFamily (FontFamily("Consolas, monospace"))
        ]

        // Relay status indicator
        let relayStatusDot (status: RelayStatus): IAttr<TextBlock> list = [
            TextBlock.fontSize FontSizes.small
            TextBlock.foreground (
                match status with
                | RelayConnected -> Colors.connected
                | RelayConnecting -> Colors.connecting
                | RelayDisconnected -> Colors.disconnected
                | RelayError _ -> Colors.error
            )
        ]