namespace Nostra.Desktop

open System
open System.Globalization
open System.IO
open Avalonia
open Avalonia.Controls
open Avalonia.FuncUI.Builder
open Avalonia.FuncUI.DSL
open Avalonia.FuncUI.Types
open Avalonia.Input
open Avalonia.Layout
open Avalonia.Media
open Avalonia.Media.Imaging
open Avalonia.Rendering
open Styles

/// How the toolbar changes the size a picture is shown at
type Zoom =
    | ZoomIn
    | ZoomOut
    /// As large as fits, and no larger than its own size
    | Fit
    /// One pixel of the picture to one of the screen
    | ActualSize

/// A picture the mouse zooms and moves: the wheel zooms around the pointer, a drag moves it, and
/// a double click fits it or shows it at its own size. It starts as large as fits, and no larger
/// than its own size, and keeps fitting as the control is resized until it is zoomed or moved.
/// The size it is shown at is written in its bottom right corner.
type ZoomableImage() as this =
    inherit Control()

    static let minScale = 0.05
    static let maxScale = 16.0
    // How much one notch of the wheel zooms
    static let step = 1.2
    static let labelBackground = SolidColorBrush(Color.FromArgb(170uy, 0uy, 0uy, 0uy)) :> IBrush

    let mutable picture: Bitmap option = None
    // Pixels of the screen per pixel of the picture
    let mutable scale = 1.0
    // Where the picture's top left corner is drawn
    let mutable origin = Point()
    let mutable fitted = true
    // Where the pointer and the picture were when the drag started
    let mutable drag: (Point * Point) option = None
    // The toolbar's last request: one made before the control was created is not for it
    let mutable lastRequest: int option = None

    do
        this.ClipToBounds <- true
        this.Cursor <- new Cursor(StandardCursorType.Hand)
        RenderOptions.SetBitmapInterpolationMode(this, BitmapInterpolationMode.HighQuality)

    member private _.PictureSize = picture |> Option.map _.Size |> Option.defaultValue (Size())

    member private this.FitScale =
        let size = this.PictureSize
        if size.Width <= 0.0 || size.Height <= 0.0 || this.Bounds.Width <= 0.0 || this.Bounds.Height <= 0.0 then 1.0
        else min 1.0 (min (this.Bounds.Width / size.Width) (this.Bounds.Height / size.Height))

    member private this.Middle = Point(this.Bounds.Width / 2.0, this.Bounds.Height / 2.0)

    // Keeps the picture in view: centred along a side it does not fill, and with no gap at the
    // edges along a side it fills
    member private this.Clamp() =
        let place (position: float) (length: float) (room: float) =
            if length <= room then (room - length) / 2.0
            else position |> min 0.0 |> max (room - length)
        let size = this.PictureSize
        origin <- Point(place origin.X (size.Width * scale) this.Bounds.Width, place origin.Y (size.Height * scale) this.Bounds.Height)

    member private this.ZoomAround (point: Point) (wanted: float) =
        let newScale = wanted |> max minScale |> min maxScale
        // The point of the picture under the pointer stays under it
        origin <- point - (point - origin) * (newScale / scale)
        scale <- newScale
        fitted <- false
        this.Clamp()
        this.InvalidateVisual()

    member private this.FitToView() =
        scale <- this.FitScale
        fitted <- true
        this.Clamp()
        this.InvalidateVisual()

    member private this.EndDrag() =
        drag <- None
        this.Cursor <- new Cursor(StandardCursorType.Hand)

    /// The picture shown, fitted
    member this.Picture
        with get () = picture
        and set (value: Bitmap option) =
            picture <- value
            this.FitToView()

    member this.Apply(zoom: Zoom) =
        match zoom with
        | ZoomIn -> this.ZoomAround this.Middle (scale * step)
        | ZoomOut -> this.ZoomAround this.Middle (scale / step)
        | Fit -> this.FitToView()
        | ActualSize -> this.ZoomAround this.Middle 1.0

    /// What the toolbar asked, numbered: asked again, the number changes
    member this.Request(number: int, zoom: Zoom option) =
        match lastRequest, zoom with
        | Some last, Some zoom when last <> number -> this.Apply zoom
        | _ -> ()
        lastRequest <- Some number

    override this.OnSizeChanged(e) =
        base.OnSizeChanged e
        if fitted then this.FitToView()
        else
            this.Clamp()
            this.InvalidateVisual()

    override this.OnPointerWheelChanged(e) =
        base.OnPointerWheelChanged e
        this.ZoomAround (e.GetPosition this) (scale * Math.Pow(step, e.Delta.Y))
        e.Handled <- true

    override this.OnPointerPressed(e) =
        base.OnPointerPressed e
        let point = e.GetCurrentPoint this
        if point.Properties.IsLeftButtonPressed then
            if e.ClickCount = 2 then
                // Fitted, it goes to its own size, or twice the size when it is that small already
                let fit = this.FitScale
                if abs (scale - fit) < 0.001 then this.ZoomAround point.Position (if fit < 1.0 then 1.0 else fit * 2.0)
                else this.FitToView()
            else
                drag <- Some (point.Position, origin)
                e.Pointer.Capture this
                this.Cursor <- new Cursor(StandardCursorType.SizeAll)
            e.Handled <- true

    override this.OnPointerMoved(e) =
        base.OnPointerMoved e
        match drag with
        | Some (start, startOrigin) ->
            let before = origin
            origin <- startOrigin + (e.GetPosition this - start)
            this.Clamp()
            if origin <> before then
                fitted <- false
                this.InvalidateVisual()
        | None -> ()

    override this.OnPointerReleased(e) =
        base.OnPointerReleased e
        if drag.IsSome then
            this.EndDrag()
            e.Pointer.Capture null

    override this.OnPointerCaptureLost(e) =
        base.OnPointerCaptureLost e
        this.EndDrag()

    override this.Render(context) =
        base.Render context
        match picture with
        | Some bitmap ->
            let size = bitmap.Size
            context.DrawImage(bitmap, Rect(size), Rect(origin, Size(size.Width * scale, size.Height * scale)))
            let label =
                FormattedText($"{scale * 100.0:F0}%%", CultureInfo.CurrentCulture, FlowDirection.LeftToRight, Typeface.Default, 12.0, Brushes.White)
            let box = Rect(this.Bounds.Width - label.Width - 22.0, this.Bounds.Height - label.Height - 16.0, label.Width + 12.0, label.Height + 6.0)
            context.DrawRectangle(labelBackground, null, box, 4.0, 4.0)
            context.DrawText(label, Point(box.X + 6.0, box.Y + 3.0))
        | None -> ()

    // The whole control takes the pointer, where the picture is not drawn too
    interface ICustomHitTest with
        member _.HitTest(_point: Point) = true

module ZoomableImage =

    let create (attrs: IAttr<ZoomableImage> list) : IView<ZoomableImage> =
        ViewBuilder.Create<ZoomableImage>(attrs)

    let picture (bitmap: Bitmap) : IAttr<ZoomableImage> =
        AttrBuilder<ZoomableImage>.CreateProperty<Bitmap>(
            "ZoomableImage.picture",
            bitmap,
            ValueNone,
            // Taken away, the attribute is set to its default, null
            ValueSome (fun (control, bitmap) -> control.Picture <- (match box bitmap with null -> None | _ -> Some bitmap)),
            ValueNone,
            fun () -> Unchecked.defaultof<Bitmap>)

    /// The toolbar's last request, numbered so that the same request made again counts
    let requested (request: int * Zoom option) : IAttr<ZoomableImage> =
        AttrBuilder<ZoomableImage>.CreateProperty<int * Zoom option>(
            "ZoomableImage.requested",
            request,
            ValueNone,
            ValueSome (fun (control, request) -> control.Request request),
            ValueNone,
            fun () -> (0, None))

/// A picture of a note shown in place of the feed, larger, to zoom and move with the mouse. The
/// note's other pictures are a click away.
module ImageViewer =

    /// Pictures larger than this on a side are made smaller to it
    let private maxSide = 8192

    type Picture =
        | Loading
        | Loaded of Bitmap
        | Failed of string

    type Model = {
        /// The pictures of the note, in its order
        Urls: string list
        /// The one shown
        Index: int
        Pictures: Map<string, Picture>
        /// What the toolbar asked last, numbered so that asking the same again counts
        ZoomRequest: int * Zoom option
    }

    type Msg =
        | Back
        | Previous
        | Next
        | PictureLoaded of string * Result<Bitmap, string>
        | ZoomBy of Zoom

    type ExternalMsg =
        | NoOp
        | Close
        /// A picture is wanted at its full size
        | Load of string

    let current (model: Model) = List.item model.Index model.Urls

    /// Shows the picture at `index`, which is asked for unless it was already
    let private show (index: int) (model: Model) =
        let model = { model with Index = index }
        let url = current model
        if model.Pictures.ContainsKey url then model, NoOp
        else { model with Pictures = model.Pictures |> Map.add url Loading }, Load url

    /// The viewer of a note's pictures, showing the one at `index`
    let start (urls: string list) (index: int) =
        let urls = if urls.IsEmpty then [ "" ] else urls
        show (index |> max 0 |> min (urls.Length - 1)) { Urls = urls; Index = 0; Pictures = Map.empty; ZoomRequest = (0, None) }

    let update (msg: Msg) (model: Model) : Model * ExternalMsg =
        match msg with
        | Back -> model, Close
        | Previous when model.Index > 0 -> show (model.Index - 1) model
        | Next when model.Index < model.Urls.Length - 1 -> show (model.Index + 1) model
        | Previous
        | Next -> model, NoOp
        | PictureLoaded (url, result) when model.Pictures.ContainsKey url ->
            let picture =
                match result with
                | Ok bitmap -> Loaded bitmap
                | Error reason -> Failed reason
            { model with Pictures = model.Pictures |> Map.add url picture }, NoOp
        | PictureLoaded _ -> model, NoOp
        | ZoomBy zoom -> { model with ZoomRequest = (fst model.ZoomRequest + 1, Some zoom) }, NoOp

    /// The picture in `bytes`, made smaller when a side is longer than `maxSide`
    let decode (bytes: byte[]) : Result<Bitmap, string> =
        try
            use stream = new MemoryStream(bytes)
            let bitmap = new Bitmap(stream)
            let size = bitmap.PixelSize
            if size.Width <= maxSide && size.Height <= maxSide then Ok bitmap
            else
                bitmap.Dispose()
                stream.Position <- 0L
                Ok (if size.Width >= size.Height then Bitmap.DecodeToWidth(stream, maxSide) else Bitmap.DecodeToHeight(stream, maxSide))
        with _ ->
            Error "it is not a picture the app can show"

    let private toolButton (label: string) (tip: string) (enabled: bool) (onClick: unit -> unit) : IView =
        Button.create [
            Button.content label
            Button.padding (Thickness(10.0, 4.0))
            Button.isEnabled enabled
            ToolTip.tip tip
            Button.onClick (fun _ -> onClick ())
        ]

    let private header (model: Model) (loaded: bool) dispatch : IView =
        let count = model.Urls.Length
        DockPanel.create [
            DockPanel.dock Dock.Top
            DockPanel.margin (Spacing.bottom 6.0)
            DockPanel.children [
                Button.create [
                    Button.dock Dock.Left
                    Button.content "← Back"
                    Button.margin (Thickness(0.0, 0.0, 12.0, 0.0))
                    Button.onClick (fun _ -> dispatch Back)
                ]
                StackPanel.create [
                    StackPanel.dock Dock.Right
                    StackPanel.orientation Orientation.Horizontal
                    StackPanel.spacing 6.0
                    StackPanel.children [
                        if count > 1 then
                            toolButton "◀" "The note's previous picture" (model.Index > 0) (fun () -> dispatch Previous)
                            toolButton "▶" "The note's next picture" (model.Index < count - 1) (fun () -> dispatch Next)
                        toolButton "−" "Zoom out (or turn the mouse wheel)" loaded (fun () -> dispatch (ZoomBy ZoomOut))
                        toolButton "+" "Zoom in (or turn the mouse wheel)" loaded (fun () -> dispatch (ZoomBy ZoomIn))
                        toolButton "Fit" "As large as fits (or double-click)" loaded (fun () -> dispatch (ZoomBy Fit))
                        toolButton "1:1" "At its own size, one pixel of the picture to one of the screen" loaded (fun () -> dispatch (ZoomBy ActualSize))
                        toolButton "Open in browser" "Open the picture in the web browser" true (fun () -> Feed.openUrlInBrowser (current model))
                    ]
                ]
                TextBlock.create (Attrs.subheading @ Attrs.ellipsisText @ [
                    TextBlock.verticalAlignment VerticalAlignment.Center
                    TextBlock.text (if count > 1 then $"Picture {model.Index + 1} of {count}" else "Picture")
                ])
            ]
        ]

    let private notice (text: string) : IView =
        TextBlock.create (Attrs.caption @ Attrs.wrappedText @ [
            TextBlock.horizontalAlignment HorizontalAlignment.Center
            TextBlock.verticalAlignment VerticalAlignment.Center
            TextBlock.textAlignment TextAlignment.Center
            TextBlock.margin (Thickness 20.0)
            TextBlock.text text
        ])

    let view (model: Model) dispatch : IView =
        let url = current model
        let picture = model.Pictures |> Map.tryFind url |> Option.defaultValue Loading
        let loaded = match picture with Loaded _ -> true | _ -> false
        DockPanel.create [
            DockPanel.children [
                header model loaded dispatch
                TextBlock.create (Attrs.caption @ Attrs.ellipsisText @ [
                    TextBlock.dock Dock.Bottom
                    TextBlock.margin (Spacing.top 6.0)
                    TextBlock.text "Turn the mouse wheel to zoom, drag to move it, double-click to fit it or see it at its own size."
                ])
                Border.create [
                    Border.cornerRadius Radius.medium
                    Border.clipToBounds true
                    Border.background Colors.cardBackgroundAlt
                    Border.child (
                        match picture with
                        | Loaded bitmap ->
                            ZoomableImage.create [
                                ZoomableImage.picture bitmap
                                ZoomableImage.requested model.ZoomRequest
                            ]
                            // A new control for each picture, which starts fitted
                            |> View.withKey url
                            :> IView
                        | Loading -> notice "Loading the picture at its full size..."
                        | Failed reason -> notice $"The picture could not be loaded: {reason}.\n{url}")
                ]
            ]
        ]
        :> IView
