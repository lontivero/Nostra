namespace Nostra.Desktop

open System
open Avalonia
open Avalonia.Controls
open Avalonia.Controls.Shapes
open Avalonia.FuncUI
open Avalonia.FuncUI.DSL
open Avalonia.FuncUI.Types
open Avalonia.Interactivity
open Avalonia.Layout
open Avalonia.Media
open Avalonia.Threading
open Nostra
open Nostra.Desktop.Styles

/// What a note holds to be paid over Lightning: an invoice (BOLT11) or an offer (BOLT12). Each is
/// a card with what it asks for and until when, and a "Pay" that shows its QR code for a wallet
/// to scan. The app pays nothing itself.
module LightningInvoice =

    /// A bolt, as the zaps' ⚡, drawn so that it takes the color: an invoice's card, a note's zap button
    let boltIcon = lazy (Geometry.Parse "M 9.5,1 L 3,9 H 7.5 L 6.5,15 L 13,7 H 8.5 Z")

    // How large the QR code is: an invoice is a few hundred letters
    let private qrSize = 240.0

    /// The amount in sats, with its thousands; a part of a sat when it is in millisats
    let amountText (millisats: int64) =
        let sats =
            if millisats % 1000L = 0L then (millisats / 1000L).ToString "N0"
            else (decimal millisats / 1000m).ToString "#,0.###"
        $"{sats} sats"

    // ISO 4217 currencies whose smallest unit is not a hundredth, which an offer's amount is in
    let private wholeCurrencies = set [ "BIF"; "CLP"; "DJF"; "GNF"; "ISK"; "JPY"; "KMF"; "KRW"; "PYG"; "RWF"; "UGX"; "UYI"; "VND"; "VUV"; "XAF"; "XOF"; "XPF" ]
    let private thousandthCurrencies = set [ "BHD"; "IQD"; "JOD"; "KWD"; "LYD"; "OMR"; "TND" ]

    /// An amount in a currency, from its smallest unit: 1050 USD cents are "10.50 USD"
    let currencyText (currency: string) (amount: int64) =
        let code = currency.ToUpperInvariant()
        let digits = if wholeCurrencies.Contains code then 0 elif thousandthCurrencies.Contains code then 3 else 2
        let value = decimal amount / pown 10m digits
        let number = value.ToString("N" + string digits)
        $"{number} {code}"

    /// What an offer asks for, in words
    let offerAmountText (amount: Bolt12.Amount) =
        match amount with
        | Bolt12.Millisats millisats -> amountText millisats
        | Bolt12.InCurrency (currency, amount) -> currencyText currency amount

    /// What an invoice asks for, in words, in a sentence: for a line that says what a note holds
    let summary (invoice: Bolt11.Invoice) =
        match invoice.AmountMillisats with
        | Some millisats -> $"lightning invoice: {amountText millisats}"
        | None -> "lightning invoice"

    /// The same for an offer
    let offerSummary (offer: Bolt12.Offer) =
        match offer.Amount with
        | Some amount -> $"lightning offer: {offerAmountText amount}"
        | None -> "lightning offer"

    // The network, after the title, when it is not Bitcoin's own: a test network's invoice pays
    // nothing real. None is a chain the app does not know (an offer for Liquid...).
    let private networkName (network: Bolt11.Network option) =
        match network with
        | Some Bolt11.Bitcoin -> None
        | Some Bolt11.Testnet -> Some "testnet"
        | Some Bolt11.Signet -> Some "signet"
        | Some Bolt11.Regtest -> Some "regtest"
        | None -> Some "another chain"

    // What a card shows, for an invoice or an offer alike
    type private Card = {
        // The component's key: the code itself
        Key: string
        Title: string
        Network: Bolt11.Network option
        // None: the payer says how much
        Amount: string option
        // Under the amount: what it is for, who issues it...
        Lines: string list
        // Under the lines, as a caption: that a wallet converts a currency...
        Notes: string list
        ExpiresAt: DateTime option
        // What the QR code holds, what the copy button copies, and what to do with the code
        QrText: string
        Text: string
        ScanHint: string
        // "This invoice", "This offer": what expired; "invoice", "offer": what the button copies
        Name: string
        CopyName: string
    }

    let private line (attrs: IAttr<TextBlock> list) (text: string) : IView =
        TextBlock.create (Attrs.wrappedText @ attrs @ [ TextBlock.text text ])

    // What a wallet scans, and the code to copy for a wallet on this computer
    let private payment (card: Card) : IView =
        DockPanel.create [
            DockPanel.margin (Thickness(0.0, 10.0, 0.0, 0.0))
            DockPanel.children [
                Border.create [
                    Border.dock Dock.Left
                    Border.cornerRadius (CornerRadius 6.0)
                    Border.clipToBounds true
                    Border.verticalAlignment VerticalAlignment.Top
                    Border.child (Common.qrCode card.QrText qrSize)
                ]
                StackPanel.create [
                    StackPanel.margin (Thickness(14.0, 0.0, 0.0, 0.0))
                    StackPanel.spacing 10.0
                    StackPanel.children [
                        line [ TextBlock.foreground Colors.normalText ] card.ScanHint
                        StackPanel.create [
                            StackPanel.orientation Orientation.Horizontal
                            StackPanel.spacing 8.0
                            StackPanel.children [
                                Border.create [ Border.height 32.0; Border.child (Common.copyButton card.Text) ]
                                TextBlock.create (Attrs.caption @ [
                                    TextBlock.verticalAlignment VerticalAlignment.Center
                                    TextBlock.text $"Or copy the {card.CopyName}, for a wallet on this computer"
                                ])
                            ]
                        ]
                    ]
                ]
            ]
        ]

    /// When an invoice shown must say that it expired, or None when that is too far ahead for a
    /// timer, which counts milliseconds in an int (24 days): it is drawn again before then. The
    /// cards and the zap dialog.
    let untilExpiry (expiresAt: DateTime) =
        let left = expiresAt - DateTime.UtcNow
        if left <= TimeSpan.Zero || left.TotalMilliseconds >= float Int32.MaxValue then None else Some left

    // "Pay" shows the QR code and a copy button, and hides them again. Once expired, the card
    // says so in the error color and its Pay is disabled with the reason: it turns so by itself
    // as it expires on screen. A press on the card is its own: it does not open the note's thread.
    let private view (card: Card) : IView =
        // The component keeps what it was created with: another code needs another component
        Component.create ($"lightning:{card.Key}", fun context ->
            let shown = context.useState false
            let expired = context.useState (card.ExpiresAt |> Option.exists (fun expiry -> DateTime.UtcNow >= expiry))
            context.useEffect (
                (fun () ->
                    match card.ExpiresAt |> Option.bind untilExpiry with
                    | Some left -> DispatcherTimer.RunOnce((fun () -> expired.Set true), left + TimeSpan.FromSeconds 1.0)
                    | None -> { new IDisposable with member _.Dispose() = () }),
                [ EffectTrigger.AfterInit ])
            let expiry = card.ExpiresAt |> Option.map Common.fullDate
            let blocked =
                match expiry with
                | Some date when expired.Current -> Some $"{card.Name} expired on {date}: it can no longer be paid."
                | _ -> None
            let title =
                match networkName card.Network with
                | Some network -> $"{card.Title} ({network})"
                | None -> card.Title
            let amountStyle = [ TextBlock.fontSize 22.0; TextBlock.fontWeight FontWeight.Bold; TextBlock.foreground Brushes.White ]
            let captionStyle (brush: IBrush) = [ TextBlock.fontSize FontSizes.small; TextBlock.foreground brush ]
            // The quoted notes' look, with more room
            Border.create [
                Border.background Colors.quotedEventBackground
                Border.cornerRadius Radius.medium
                Border.margin (Thickness(0.0, 8.0))
                Border.padding (Thickness(14.0, 12.0))
                Border.onPointerPressed (fun e -> if e.Route = RoutingStrategies.Bubble then e.Handled <- true)
                Border.child (
                    StackPanel.create [
                        StackPanel.spacing 4.0
                        StackPanel.children [
                            DockPanel.create [
                                DockPanel.children [
                                    Button.create (Attrs.primaryButton @ [
                                        Button.dock Dock.Right
                                        Button.verticalAlignment VerticalAlignment.Top
                                        Button.padding (Thickness(18.0, 6.0))
                                        Button.content (if shown.Current && not expired.Current then "Hide" else "Pay")
                                        yield! Common.blockedBy blocked
                                            (if shown.Current then "Hide the QR code" else "Show the QR code to scan with your Lightning wallet")
                                        Button.onClick (fun _ -> shown.Set (not shown.Current))
                                    ])
                                    StackPanel.create [
                                        StackPanel.orientation Orientation.Horizontal
                                        StackPanel.spacing 6.0
                                        StackPanel.children [
                                            Path.create [
                                                Path.data boltIcon.Value
                                                Path.fill Colors.notification
                                                Path.width 16.0
                                                Path.height 16.0
                                                Path.stretch Stretch.Uniform
                                                Path.verticalAlignment VerticalAlignment.Center
                                            ]
                                            TextBlock.create [
                                                TextBlock.text title
                                                TextBlock.fontSize FontSizes.small
                                                TextBlock.fontWeight FontWeight.SemiBold
                                                TextBlock.foreground Colors.muted
                                                TextBlock.verticalAlignment VerticalAlignment.Center
                                            ]
                                        ]
                                    ]
                                ]
                            ]
                            line amountStyle (card.Amount |> Option.defaultValue "Any amount")
                            for text in card.Lines do
                                line [ TextBlock.foreground Colors.normalText ] text
                            match expiry with
                            | Some date ->
                                line (captionStyle (if expired.Current then Colors.error else Colors.muted))
                                    (if expired.Current then $"Expired on {date}" else $"Expires {date}")
                            | None -> ()
                            if not expired.Current then
                                for note in card.Notes do
                                    line (captionStyle Colors.muted) note
                                if card.Amount.IsNone then
                                    line (captionStyle Colors.muted) "Your wallet asks how much to pay."
                            if shown.Current && not expired.Current then payment card
                        ]
                    ])
            ])

    /// The card of an invoice: "Lightning Invoice", the amount in sats, what it is for when it
    /// says, and until when it can be paid. Its QR code holds `Bolt11.uri`.
    let card (invoice: Bolt11.Invoice) : IView =
        view {
            Key = invoice.Text
            Title = "Lightning Invoice"
            Network = Some invoice.Network
            Amount = invoice.AmountMillisats |> Option.map amountText
            Lines = Option.toList invoice.Description
            Notes = []
            ExpiresAt = Some invoice.ExpiresAt
            QrText = Bolt11.uri invoice
            Text = invoice.Text
            ScanHint = "Scan it with your Lightning wallet to pay."
            Name = "This invoice"
            CopyName = "invoice"
        }

    /// The card of an offer: "Lightning Offer", what it asks for (each, when one payment can buy
    /// several), what it is for, who issues it, and until when when it expires. An amount in
    /// another currency says that the wallet converts it. Its QR code holds the offer in
    /// uppercase (`Bolt12.qrText`); not every wallet pays offers, which the hint says.
    let offerCard (offer: Bolt12.Offer) : IView =
        view {
            Key = offer.Text
            Title = "Lightning Offer"
            Network = offer.Network
            Amount =
                offer.Amount |> Option.map (fun amount ->
                    let text = offerAmountText amount
                    if offer.QuantityMax.IsSome then $"{text} each" else text)
            Lines = Option.toList offer.Description @ (offer.Issuer |> Option.map (fun issuer -> $"From {issuer}") |> Option.toList)
            Notes =
                match offer.Amount with
                | Some (Bolt12.InCurrency (currency, _)) -> [ $"Your wallet converts it from {currency.ToUpperInvariant()} to sats as you pay." ]
                | _ -> []
            ExpiresAt = offer.ExpiresAt
            QrText = Bolt12.qrText offer
            Text = offer.Text
            ScanHint = "Scan it with a Lightning wallet that pays BOLT12 offers."
            Name = "This offer"
            CopyName = "offer"
        }
