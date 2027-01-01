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

/// A zap of a note or a profile (NIP-57), over Home's columns: App asks the payee's Lightning
/// server for an invoice of the amount chosen (`Lnurl.zapInvoice`), and the dialog shows its QR
/// code for a wallet to scan, until the zap's receipt says it was paid. The app pays nothing itself.
module ZapDialog =

    type Stage =
        /// App asks the author's Lightning server for the invoice
        | Asking
        /// The invoice to pay
        | Invoice of Lnurl.ZapInvoice
        /// Its receipt arrived: it was paid
        | Paid of Lnurl.ZapInvoice
        /// Why there is no invoice
        | Failed of reason: string

    type Model = {
        /// Which request an answer is for: one that comes after the dialog closed, or after another
        /// zap replaced it, is not its
        Id: int
        /// The account that zaps: it signs the zap request, or makes the key of a private one
        Account: AuthorId
        Target: ZapTarget
        /// Whether the payee alone learns who paid
        Privacy: Nostra.Zap.Privacy
        /// Where the payee is paid, as their profile says (`UserProfile.Lightning`)
        Lightning: string
        Sats: int64
        Stage: Stage
    }

    type Msg =
        | InvoiceReceived of id: int * Result<Lnurl.ZapInvoice, string>
        /// A zap receipt arrived, from any subscription: it may be the one of this invoice (App
        /// waits for it, `NostrService.subscribeZapReceipts`)
        | ReceiptReceived of Zap
        /// The invoice is asked for again, after it failed or expired
        | Retry
        | Close

    type ExternalMsg =
        | NoOp
        /// App asks for the invoice (again), and answers `InvoiceReceived` with the dialog's id
        | AskInvoice
        | Closed

    let init (id: int) (account: AuthorId) (target: ZapTarget) (lightning: string) (sats: int64) (privacy: Nostra.Zap.Privacy) =
        { Id = id; Account = account; Target = target; Privacy = privacy; Lightning = lightning; Sats = sats; Stage = Asking }

    let update (msg: Msg) (model: Model) : Model * ExternalMsg =
        match msg, model.Stage with
        | InvoiceReceived (id, answer), Asking when id = model.Id ->
            match answer with
            | Ok invoice -> { model with Stage = Invoice invoice }, NoOp
            | Error reason -> { model with Stage = Failed reason }, NoOp
        // The receipt names the invoice it paid, and the payee's server signed it: anyone can
        // publish a receipt that names an invoice
        | ReceiptReceived zap, Invoice invoice
            when zap.Invoice = Some invoice.Invoice.Text && invoice.Receipter |> Option.exists (AuthorId.equals zap.Receipter) ->
            { model with Stage = Paid invoice }, NoOp
        | Retry, (Failed _ | Invoice _) -> { model with Stage = Asking }, AskInvoice
        | Close, _ -> model, Closed
        | _ -> model, NoOp

    // The server asked, as the error messages name it
    let private hostOf (lightning: string) =
        Lnurl.payUrl lightning |> Option.map _.Authority |> Option.defaultValue lightning

    let private bolt (size: float) (brush: IBrush) =
        Path.create [
            Path.data LightningInvoice.boltIcon.Value
            Path.fill brush
            Path.width size
            Path.height size
            Path.stretch Stretch.Uniform
            Path.verticalAlignment VerticalAlignment.Center
        ]

    let private line (attrs: IAttr<TextBlock> list) (text: string) : IView =
        TextBlock.create (Attrs.wrappedText @ [ TextBlock.textAlignment TextAlignment.Center ] @ attrs @ [ TextBlock.text text ])

    let private captionLine (brush: IBrush) (text: string) =
        line [ TextBlock.fontSize FontSizes.small; TextBlock.foreground brush ] text

    // A muted caption, hidden without a text
    let private shownCaption (text: string option) =
        line [ TextBlock.fontSize FontSizes.small; TextBlock.foreground Colors.muted; TextBlock.isVisible text.IsSome ] (text |> Option.defaultValue "")

    let private button (primary: bool) (label: string) (tip: string) (onClick: unit -> unit) : IView =
        Button.create ((if primary then Attrs.primaryButton else []) @ [
            Button.content label
            Button.padding (Thickness(16.0, 6.0))
            ToolTip.tip tip
            Button.onClick (fun _ -> onClick ())
        ])

    let private buttons (views: IView list) : IView =
        StackPanel.create [
            StackPanel.orientation Orientation.Horizontal
            StackPanel.horizontalAlignment HorizontalAlignment.Center
            StackPanel.spacing 8.0
            StackPanel.children views
        ]

    // What a wallet scans, the invoice to copy, and the wallet of this computer
    let private paymentParts (model: Model) (recipient: string) (zap: Lnurl.ZapInvoice) : IView list = [
        Border.create [
            Border.horizontalAlignment HorizontalAlignment.Center
            Border.cornerRadius (CornerRadius 6.0)
            Border.clipToBounds true
            Border.child (Common.qrCode (Bolt11.uri zap.Invoice) 260.0)
        ]
        line [ TextBlock.foreground Colors.normalText ] "Scan it with your Lightning wallet to pay."
        StackPanel.create [
            StackPanel.orientation Orientation.Horizontal
            StackPanel.horizontalAlignment HorizontalAlignment.Center
            StackPanel.spacing 8.0
            StackPanel.children [
                Border.create [ Border.height 32.0; Border.child (Common.copyButton zap.Invoice.Text) ]
                Button.create [
                    Button.content "Open in wallet"
                    Button.padding (Thickness(12.0, 6.0))
                    ToolTip.tip "Open the invoice with the Lightning wallet of this computer (lightning: link)"
                    Button.onClick (fun _ -> OpenWith.openUrlInBrowser ("lightning:" + zap.Invoice.Text))
                ]
            ]
        ]
        captionLine Colors.muted $"Expires {Common.fullDate zap.Invoice.ExpiresAt}"
        if zap.Receipter.IsSome then
            captionLine Colors.muted "Once it is paid, the zap shows here and under the note."
        else
            captionLine Colors.warning
                $"{hostOf model.Lightning} does not publish zaps: {recipient} gets the sats, but no app will count them as a zap."
    ]

    // The same, until the invoice expires: it then says so, with a button that asks for a new
    // invoice. It turns so by itself as it expires on screen.
    let private payment (model: Model) (recipient: string) (zap: Lnurl.ZapInvoice) dispatch : IView =
        // The component keeps what it was created with: another invoice needs another component
        Component.create ($"zap-invoice:{model.Id}:{zap.Invoice.Text}", fun context ->
            let expired = context.useState (DateTime.UtcNow >= zap.Invoice.ExpiresAt)
            context.useEffect (
                (fun () ->
                    match LightningInvoice.untilExpiry zap.Invoice.ExpiresAt with
                    | Some left -> DispatcherTimer.RunOnce((fun () -> expired.Set true), left + TimeSpan.FromSeconds 1.0)
                    | None -> { new IDisposable with member _.Dispose() = () }),
                [ EffectTrigger.AfterInit ])
            StackPanel.create [
                StackPanel.spacing 12.0
                StackPanel.children (
                    if expired.Current then [
                        line [ TextBlock.foreground Colors.error ] $"The invoice expired on {Common.fullDate zap.Invoice.ExpiresAt}: it can no longer be paid."
                        buttons [
                            button true "New invoice" $"Ask {hostOf model.Lightning} for another invoice" (fun () -> dispatch Retry)
                            button false "Close" "Close" (fun () -> dispatch Close) ] ]
                    else paymentParts model recipient zap)
            ])

    /// The dialog, in the middle of the columns, over a veil. `recipient` is the payee's profile,
    /// `sender` the name of the account that zaps, when there are several.
    let view (model: Model) (recipient: UserProfile option) (sender: string option) dispatch : IView =
        let name = recipient |> Option.bind Pictures.profileName |> Option.defaultValue "the author"
        Border.create [
            Border.background (SolidColorBrush(Color.FromArgb(160uy, 0uy, 0uy, 0uy)))
            // Its presses are its own: the columns under it do not get them
            Border.onPointerPressed (fun e -> if e.Route = RoutingStrategies.Bubble then e.Handled <- true)
            Border.child (
                Border.create [
                    Border.horizontalAlignment HorizontalAlignment.Center
                    Border.verticalAlignment VerticalAlignment.Center
                    Border.width 380.0
                    Border.background Colors.popupBackground
                    Border.borderBrush Colors.borderColor
                    Border.borderThickness 1.0
                    Border.cornerRadius Radius.large
                    Border.padding (Thickness(20.0, 14.0, 20.0, 20.0))
                    Border.child (
                        StackPanel.create [
                            StackPanel.spacing 12.0
                            StackPanel.children [
                                DockPanel.create [
                                    DockPanel.children [
                                        Button.create [
                                            Button.dock Dock.Right
                                            Button.padding (Thickness(8.0, 2.0))
                                            Button.content "✕"
                                            ToolTip.tip "Close"
                                            Button.onClick (fun _ -> dispatch Close)
                                        ]
                                        TextBlock.create (Attrs.subheading @ Attrs.ellipsisText @ [
                                            TextBlock.verticalAlignment VerticalAlignment.Center
                                            TextBlock.text $"Zap {name}"
                                        ])
                                    ]
                                ]
                                StackPanel.create [
                                    StackPanel.orientation Orientation.Horizontal
                                    StackPanel.horizontalAlignment HorizontalAlignment.Center
                                    StackPanel.spacing 8.0
                                    StackPanel.children [
                                        bolt 24.0 Colors.notification
                                        TextBlock.create [
                                            TextBlock.fontSize 26.0
                                            TextBlock.fontWeight FontWeight.Bold
                                            TextBlock.foreground Brushes.White
                                            TextBlock.verticalAlignment VerticalAlignment.Center
                                            TextBlock.text $"""{model.Sats.ToString "N0"} sats"""
                                        ]
                                    ]
                                ]
                                // Always there, hidden when they say nothing: the stage's parts
                                // after them keep their places
                                shownCaption (sender |> Option.map (fun sender -> $"From {sender}"))
                                shownCaption (match model.Target with ZapProfile _ -> Some "For their profile" | ZapNote _ -> None)
                                shownCaption (
                                    match model.Privacy with
                                    | Nostra.Zap.Private -> Some $"Private: only {name} will know it was you."
                                    | Nostra.Zap.Public -> None)
                                match model.Stage with
                                | Asking ->
                                    line [ TextBlock.foreground Colors.normalText ] $"Asking {hostOf model.Lightning} for an invoice…"
                                | Invoice zap ->
                                    payment model name zap dispatch
                                | Paid _ ->
                                    line [ TextBlock.fontSize 20.0; TextBlock.foreground Colors.success ] "✓ Paid"
                                    line [ TextBlock.foreground Colors.normalText ] $"{name} got your zap."
                                    buttons [ button true "Done" "Close" (fun () -> dispatch Close) ]
                                | Failed reason ->
                                    line [ TextBlock.foreground Colors.error ] $"""No invoice: {reason.TrimEnd '.'}."""
                                    buttons [
                                        button true "Try again" $"Ask {hostOf model.Lightning} for the invoice again" (fun () -> dispatch Retry)
                                        button false "Close" "Close" (fun () -> dispatch Close) ]
                            ]
                        ]
                    )
                ]
            )
        ]
