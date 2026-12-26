namespace Nostra.Desktop

#nowarn "9" // Frames are copied between buffers of libvlc's and the bitmap's by their addresses

open System
open System.Globalization
open System.Runtime.InteropServices
open System.Threading
open Avalonia
open Avalonia.Controls
open Avalonia.Controls.Shapes
open Avalonia.FuncUI.Builder
open Avalonia.FuncUI.DSL
open Avalonia.FuncUI.Types
open Avalonia.Input
open Avalonia.Interactivity
open Avalonia.Layout
open Avalonia.Media
open Avalonia.Media.Imaging
open Avalonia.Platform
open Avalonia.Threading
open LibVLCSharp.Shared
open Styles

/// Where libvlc draws a video's frames: libvlc decodes each frame into memory of the app's (its
/// video callbacks), and the control copies it into a bitmap it draws, fitted, on black. Drawn
/// this way the video is a control like the others, which clips, scrolls and has controls over
/// it, where libvlc's own window would cover them.
type VideoSurface() =
    inherit Control()

    // Frames longer than this on a side are made smaller by libvlc: a 4K frame is 33 MB to copy
    static let maxSide = 1920.0

    // The frames of the player shown
    let mutable current: VideoFrames option = None
    // 1 while a copy to the bitmap is posted to the UI thread and has not run
    let mutable copyPosted = 0
    let mutable bitmap: WriteableBitmap option = None

    let isCurrent (frames: VideoFrames) =
        current |> Option.exists (fun shown -> obj.ReferenceEquals(shown, frames))

    /// The media playing, whose video track gives the frames' size
    member val Media: Media option = None with get, set

    /// Called on the UI thread for each frame drawn
    member val FrameShown: unit -> unit = ignore with get, set

    /// Has libvlc draw the frames of `player` here, through frames of its own, returned: they
    /// are to be released once the player is stopped
    member this.Attach(player: MediaPlayer) : VideoFrames =
        let frames = VideoFrames()
        let format =
            MediaPlayer.LibVLCVideoFormatCb(fun _opaque chroma frameWidth frameHeight pitches lines ->
                let w, h = Vlc.frameSize maxSide (this.Media |> Option.bind Vlc.videoTrack) (frameWidth, frameHeight)
                // 32 bits a pixel: blue, green, red and a byte unused, as the bitmap has them
                Marshal.Copy("RV32"B, 0, chroma, 4)
                frameWidth <- w
                frameHeight <- h
                pitches <- w * 4u
                lines <- h
                frames.Allocate(int w, int h)
                1u)
        let cleanup = MediaPlayer.LibVLCVideoCleanupCb(fun _opaque -> frames.Free())
        let lockFrame =
            MediaPlayer.LibVLCVideoLockCb(fun _opaque planes ->
                Marshal.WriteIntPtr(planes, frames.Decoding)
                IntPtr.Zero)
        let unlockFrame = MediaPlayer.LibVLCVideoUnlockCb(fun _ _ _ -> ())
        let display =
            MediaPlayer.LibVLCVideoDisplayCb(fun _opaque _picture ->
                frames.Decoded()
                // One copy waits on the UI thread at most: a slow UI thread skips frames
                if Interlocked.Exchange(&copyPosted, 1) = 0 then
                    Dispatcher.UIThread.Post((fun () -> this.ShowFrame frames), DispatcherPriority.Render))
        frames.Callbacks <- [ box format; box cleanup; box lockFrame; box unlockFrame; box display ]
        player.SetVideoFormatCallbacks(format, cleanup)
        player.SetVideoCallbacks(lockFrame, unlockFrame, display)
        current <- Some frames
        frames

    /// Draws no more of `frames`, whose player is stopping. Their last picture stays until the
    /// next player draws, or they are released.
    member this.Forget(frames: VideoFrames) =
        if isCurrent frames then current <- None

    /// Frees `frames` once their player is stopped and calls them no more. The picture goes too
    /// unless another player draws here now.
    member this.Release(frames: VideoFrames) =
        this.Forget frames
        frames.Free()
        frames.Callbacks <- []
        if current.IsNone then
            bitmap |> Option.iter _.Dispose()
            bitmap <- None
            this.InvalidateVisual()

    // Writes the latest frame into the bitmap, on the UI thread
    member private this.ShowFrame(frames: VideoFrames) =
        Volatile.Write(&copyPosted, 0)
        let bitmapOfSize (size: PixelSize) =
            match bitmap with
            | Some frame when frame.PixelSize = size -> frame
            | previous ->
                previous |> Option.iter _.Dispose()
                let frame = new WriteableBitmap(size, Vector(96.0, 96.0), PixelFormat.Bgra8888, AlphaFormat.Opaque)
                bitmap <- Some frame
                frame
        if isCurrent frames && frames.TakeLatest bitmapOfSize then
            this.InvalidateVisual()
            this.FrameShown()

    override this.Render(context) =
        base.Render context
        let bounds = Rect(this.Bounds.Size)
        context.FillRectangle(Brushes.Black, bounds)
        match bitmap with
        | Some frame when frame.Size.Width > 0.0 && frame.Size.Height > 0.0 ->
            let size = frame.Size
            let scale = min (bounds.Width / size.Width) (bounds.Height / size.Height)
            let shown = Size(size.Width * scale, size.Height * scale)
            let origin = Point((bounds.Width - shown.Width) / 2.0, (bounds.Height - shown.Height) / 2.0)
            context.DrawImage(frame, Rect(size), Rect(origin, shown))
        | _ -> ()

/// What the player is doing, as libvlc last said
type private PlayState =
    | Opening
    | Playing
    | Paused
    | Ended
    | Failed of string

/// A video and its controls: play and pause, the time, a bar to seek, and the volume. It starts
/// playing `Source` when it is shown, and stops when taken away. A click on the video or Space
/// pauses it, the arrows go 5 seconds back or forward, M mutes it.
type VideoPlayerControl() as this =
    inherit Grid()

    // The volume and whether the sound is off, kept for the next video
    static let mutable volume = 100
    static let mutable muted = false

    static let iconBrush = Brushes.White :> IBrush
    static let barBackground = SolidColorBrush(Color.FromArgb(200uy, 24uy, 25uy, 28uy)) :> IBrush
    static let noticeBackground = SolidColorBrush(Color.FromArgb(170uy, 0uy, 0uy, 0uy)) :> IBrush

    // Icons in a box of 16 by 16
    static let playIcon = lazy (Geometry.Parse "M 4.5,2.5 L 13.5,8 L 4.5,13.5 Z")
    static let pauseIcon = lazy (Geometry.Parse "M 4,2.5 H 6.5 V 13.5 H 4 Z M 9.5,2.5 H 12 V 13.5 H 9.5 Z")
    static let soundIcon = lazy (Geometry.Parse "M 1.5,6 H 4.5 L 8,3 V 13 L 4.5,10 H 1.5 Z M 10.5,5.5 A 3.5,3.5 0 0 1 10.5,10.5 M 12.5,3.5 A 6.5,6.5 0 0 1 12.5,12.5")
    static let mutedIcon = lazy (Geometry.Parse "M 1.5,6 H 4.5 L 8,3 V 13 L 4.5,10 H 1.5 Z M 10.5,6 L 14.5,10 M 14.5,6 L 10.5,10")

    // How far the arrows go, in milliseconds
    static let skip = 5000L

    let mutable source = ""
    let mutable attached = false
    let mutable vlc: LibVLC option = None
    let mutable player: MediaPlayer option = None
    let mutable media: Media option = None
    // The frames the player draws into, released once it is stopped
    let mutable frames: VideoFrames option = None
    let mutable state = Opening
    // A frame was drawn, or the time moved (a video without pictures)
    let mutable loaded = false
    // libvlc's buffer, in percent: below 100 while it waits for the network
    let mutable buffering = 100.0f
    // The seek bar is held by the mouse: the time does not move it, and seeking follows it
    let mutable scrubbing = false
    // Where the seek bar was moved to, not yet sought
    let mutable pendingSeek: float option = None
    // The seek bar is being set from the player's time, not moved by the user
    let mutable settingBar = false
    // Ticks of the timer that leave the seek bar alone after a seek, while libvlc gets there
    let mutable barHeld = 0
    // Stopping, playing again and releasing the player run off the UI thread, one at a time
    let playerOps = obj ()

    let surface = VideoSurface()
    let notice = TextBlock(Foreground = Brushes.White, TextWrapping = TextWrapping.Wrap, TextAlignment = TextAlignment.Center, MaxWidth = 420.0)
    let noticeBox =
        Border(
            Background = noticeBackground,
            CornerRadius = CornerRadius 6.0,
            Padding = Thickness(14.0, 8.0),
            HorizontalAlignment = HorizontalAlignment.Center,
            VerticalAlignment = VerticalAlignment.Center,
            IsHitTestVisible = false,
            Child = notice)

    let icon (geometry: Lazy<Geometry>) (filled: bool) =
        Path(
            Data = geometry.Value,
            Width = 16.0,
            Height = 16.0,
            Stretch = Stretch.Uniform,
            Stroke = iconBrush,
            StrokeThickness = 1.5,
            StrokeLineCap = PenLineCap.Round,
            StrokeJoin = PenLineJoin.Round,
            Fill = (if filled then iconBrush else null))

    // The bar takes no focus: the keys stay with the player
    let playButton = Button(Padding = Thickness(10.0, 6.0), VerticalAlignment = VerticalAlignment.Center, Focusable = false)
    let timeText = TextBlock(Foreground = Colors.normalText, FontSize = FontSizes.small, VerticalAlignment = VerticalAlignment.Center, Margin = Thickness(10.0, 0.0))
    let seekBar = Slider(Minimum = 0.0, Maximum = 1.0, VerticalAlignment = VerticalAlignment.Center, IsEnabled = false, Margin = Thickness(4.0, 0.0), Focusable = false)
    let muteButton = Button(Padding = Thickness(10.0, 6.0), VerticalAlignment = VerticalAlignment.Center, Margin = Thickness(8.0, 0.0, 0.0, 0.0), Focusable = false)
    let volumeBar = Slider(Minimum = 0.0, Maximum = 100.0, Width = 90.0, VerticalAlignment = VerticalAlignment.Center, Margin = Thickness(4.0, 0.0, 8.0, 0.0), Focusable = false)
    let timer = DispatcherTimer(Interval = TimeSpan.FromMilliseconds 250.0)

    static let timeOf (milliseconds: int64) =
        let time = TimeSpan.FromMilliseconds(float (max 0L milliseconds))
        if time.TotalHours >= 1.0 then $"{int time.TotalHours}:{time.Minutes:D2}:{time.Seconds:D2}"
        else $"{time.Minutes}:{time.Seconds:D2}"

    do
        this.Focusable <- true
        this.Background <- Brushes.Black
        this.RowDefinitions <- RowDefinitions "*,Auto"

        let stage = Panel()
        stage.Children.Add surface
        stage.Children.Add noticeBox
        Grid.SetRow(stage, 0)
        this.Children.Add stage

        let bar = Grid(ColumnDefinitions = ColumnDefinitions "Auto,Auto,*,Auto,Auto", Background = barBackground)
        let place (column: int) (control: Control) =
            Grid.SetColumn(control, column)
            bar.Children.Add control
        place 0 playButton
        place 1 timeText
        place 2 seekBar
        place 3 muteButton
        place 4 volumeBar
        Grid.SetRow(bar, 1)
        this.Children.Add bar

        ToolTip.SetTip(playButton, "Play or pause (Space)")
        ToolTip.SetTip(muteButton, "Sound on or off (M)")
        ToolTip.SetTip(volumeBar, "Volume")
        volumeBar.Value <- float volume
        timeText.Text <- "0:00"
        playButton.Click.Add(fun _ -> this.TogglePlay())
        muteButton.Click.Add(fun _ -> this.ToggleMute())
        volumeBar.ValueChanged.Add(fun e -> this.SetVolume(int e.NewValue))
        seekBar.ValueChanged.Add(fun e -> this.SeekBarMoved e.NewValue)
        // The slider marks presses handled: they are seen on the tunnel phase
        seekBar.AddHandler(InputElement.PointerPressedEvent, EventHandler<PointerPressedEventArgs>(fun _ _ -> scrubbing <- true), RoutingStrategies.Tunnel, true)
        seekBar.AddHandler(InputElement.PointerReleasedEvent, EventHandler<PointerReleasedEventArgs>(fun _ _ -> this.EndScrub()), RoutingStrategies.Tunnel, true)
        seekBar.AddHandler(InputElement.PointerCaptureLostEvent, EventHandler<PointerCaptureLostEventArgs>(fun _ _ -> this.EndScrub()), RoutingStrategies.Bubble, true)
        surface.PointerPressed.Add(fun e ->
            if e.GetCurrentPoint(surface).Properties.IsLeftButtonPressed then
                this.Focus() |> ignore
                this.TogglePlay()
                e.Handled <- true)
        surface.FrameShown <- fun () -> this.MarkLoaded()
        timer.Tick.Add(fun _ -> this.Tick())
        this.ShowState()

    /// The address of the video
    member this.Source
        with get () = source
        and set (value: string) =
            if value <> source then
                source <- value
                if attached then
                    this.Stop()
                    this.Start()

    // Whether `p` is still the control's player: libvlc's events arrive late
    member private _.IsCurrent(p: MediaPlayer) =
        match player with
        | Some current -> obj.ReferenceEquals(current, p)
        | None -> false

    member private this.Start() =
        state <- Opening
        loaded <- false
        buffering <- 100.0f
        this.ShowState()
        let url = source
        // Loading libvlc takes a moment: not on the UI thread
        ThreadPool.QueueUserWorkItem(fun _ ->
            let loadedVlc = Vlc.instance.Force()
            Dispatcher.UIThread.Post(fun () -> this.Begin(url, loadedVlc)))
        |> ignore

    member private this.Begin(url: string, loadedVlc: Result<LibVLC, string>) =
        if attached && player.IsNone && url = source then
            match loadedVlc with
            | Error reason -> this.Fail(Vlc.missing reason)
            | Ok instance ->
                try
                    let newMedia = new Media(instance, Uri url)
                    let p = new MediaPlayer(instance)
                    surface.Media <- Some newMedia
                    let playerFrames = surface.Attach p
                    let onUi (action: unit -> unit) = Dispatcher.UIThread.Post(fun () -> if this.IsCurrent p then action ())
                    p.Playing.Add(fun _ ->
                        onUi (fun () ->
                            state <- Playing
                            // Set before the sound starts, the volume does not hold
                            p.Volume <- volume
                            p.Mute <- muted
                            this.ShowState()))
                    p.Paused.Add(fun _ -> onUi (fun () -> state <- Paused; this.ShowState()))
                    p.EndReached.Add(fun _ -> onUi (fun () -> state <- Ended; this.ShowState()))
                    p.EncounteredError.Add(fun _ -> onUi (fun () -> this.Fail "VLC could not open it."))
                    p.Buffering.Add(fun e ->
                        let cache = e.Cache
                        onUi (fun () -> buffering <- cache; this.ShowState()))
                    vlc <- Some instance
                    player <- Some p
                    media <- Some newMedia
                    frames <- Some playerFrames
                    p.Play newMedia |> ignore
                    timer.Start()
                with e ->
                    this.Fail e.Message

    // Stops and releases the player, off the UI thread: stopping waits for libvlc's threads
    member private this.Stop() =
        timer.Stop()
        match player with
        | Some p ->
            let oldMedia, oldFrames = media, frames
            player <- None
            media <- None
            frames <- None
            oldFrames |> Option.iter surface.Forget
            ThreadPool.QueueUserWorkItem(fun _ ->
                lock playerOps (fun () ->
                    p.Stop()
                    p.Dispose()
                    oldMedia |> Option.iter _.Dispose())
                // Kept until now: libvlc may call their callbacks until the player is stopped
                Dispatcher.UIThread.Post(fun () -> oldFrames |> Option.iter surface.Release))
            |> ignore
        | None -> ()

    /// Plays the video again from the start, or from `startAt` seconds: once it ended, libvlc
    /// has to open it again
    member private this.PlayAgain(startAt: float option) =
        match vlc, player with
        | Some instance, Some p ->
            let options =
                startAt
                |> Option.map (fun seconds -> ":start-time=" + seconds.ToString("0.###", CultureInfo.InvariantCulture))
                |> Option.toArray
            let newMedia = new Media(instance, Uri source, options)
            let oldMedia = media
            media <- Some newMedia
            surface.Media <- Some newMedia
            state <- Opening
            this.ShowState()
            ThreadPool.QueueUserWorkItem(fun _ ->
                lock playerOps (fun () ->
                    if this.IsCurrent p then
                        p.Stop()
                        p.Play newMedia |> ignore
                    oldMedia |> Option.iter _.Dispose()))
            |> ignore
        | _ -> ()

    member private this.TogglePlay() =
        match player with
        | Some p ->
            match state with
            | Ended -> this.PlayAgain None
            | Failed _ -> ()
            | Playing | Opening -> if p.CanPause then p.SetPause true
            | Paused -> p.SetPause false
        | None -> ()

    member private this.ToggleMute() =
        muted <- not muted
        player |> Option.iter (fun p -> p.Mute <- muted)
        this.ShowState()

    member private this.SetVolume(value: int) =
        volume <- value
        player |> Option.iter (fun p -> p.Volume <- value)
        // Turning the volume up turns the sound back on
        if muted && value > 0 then this.ToggleMute()

    member private this.SkipBy(milliseconds: int64) =
        match player with
        | Some p when state = Ended && milliseconds < 0L && p.Length > 0L ->
            this.PlayAgain(Some (float (max 0L (p.Length + milliseconds)) / 1000.0))
        | Some p when p.IsSeekable && state <> Ended ->
            p.Time <- max 0L (p.Time + milliseconds)
            barHeld <- 2
        | _ -> ()

    member private this.SeekBarMoved(value: float) =
        if not settingBar then
            pendingSeek <- Some value
            player |> Option.iter (fun p -> if p.Length > 0L then this.ShowTime(int64 (value * float p.Length), p.Length))
            if not scrubbing then this.ApplySeek()

    member private this.EndScrub() =
        if scrubbing then
            scrubbing <- false
            this.ApplySeek()

    member private this.ApplySeek() =
        match pendingSeek, player with
        | Some fraction, Some p ->
            pendingSeek <- None
            barHeld <- 2
            if state = Ended then
                if p.Length > 0L then this.PlayAgain(Some (fraction * float p.Length / 1000.0))
            elif p.IsSeekable then
                p.Position <- float32 fraction
        | _ -> ()

    member private this.ShowTime(time: int64, length: int64) =
        timeText.Text <- if length > 0L then $"{timeOf time} / {timeOf length}" else timeOf time

    member private this.Tick() =
        match player with
        | Some p ->
            // Ended, libvlc's time stays where it last told it, short of the end
            let length = p.Length
            let time = if state = Ended && length > 0L then length else p.Time
            if time > 0L then this.MarkLoaded()
            // While the bar is held, seeking follows it four times a second
            if scrubbing then this.ApplySeek()
            elif barHeld > 0 then barHeld <- barHeld - 1
            elif pendingSeek.IsNone then
                settingBar <- true
                seekBar.Value <- if length > 0L then float time / float length |> min 1.0 else 0.0
                settingBar <- false
                this.ShowTime(time, length)
            seekBar.IsEnabled <- p.IsSeekable || state = Ended
        | None -> ()

    member private this.MarkLoaded() =
        if not loaded then
            loaded <- true
            this.ShowState()

    member private this.Fail(reason: string) =
        state <- Failed reason
        this.ShowState()

    // Shows what the player is doing: the notice over the video and the buttons' icons
    member private this.ShowState() =
        let text =
            match state with
            | Failed reason -> Some $"The video could not be played. {reason}"
            | _ when not loaded -> Some "Loading the video..."
            | _ when buffering < 100.0f -> Some $"Loading... {int buffering}%%"
            | _ -> None
        notice.Text <- text |> Option.defaultValue ""
        noticeBox.IsVisible <- text.IsSome
        let playing = match state with Playing | Opening -> true | _ -> false
        playButton.Content <- icon (if playing then pauseIcon else playIcon) true
        playButton.IsEnabled <- (match state with Failed _ -> false | _ -> true)
        muteButton.Content <- icon (if muted then mutedIcon else soundIcon) false

    override this.OnAttachedToVisualTree(e) =
        base.OnAttachedToVisualTree e
        attached <- true
        if player.IsNone && source <> "" then this.Start()
        // Space and the arrows work at once
        Dispatcher.UIThread.Post(fun () -> if attached then this.Focus() |> ignore)

    override this.OnDetachedFromVisualTree(e) =
        base.OnDetachedFromVisualTree e
        attached <- false
        this.Stop()

    override this.OnKeyDown(e) =
        base.OnKeyDown e
        if not e.Handled then
            match e.Key with
            | Key.Space -> this.TogglePlay(); e.Handled <- true
            | Key.Left -> this.SkipBy -skip; e.Handled <- true
            | Key.Right -> this.SkipBy skip; e.Handled <- true
            | Key.M -> this.ToggleMute(); e.Handled <- true
            | _ -> ()

module VideoPlayerControl =

    let create (attrs: IAttr<VideoPlayerControl> list) : IView<VideoPlayerControl> =
        ViewBuilder.Create<VideoPlayerControl>(attrs)

    /// The address of the video to play
    let source (url: string) : IAttr<VideoPlayerControl> =
        AttrBuilder<VideoPlayerControl>.CreateProperty<string>(
            "VideoPlayerControl.source",
            url,
            ValueNone,
            ValueSome (fun (control, url) -> control.Source <- (match url with null -> "" | url -> url)),
            ValueNone,
            fun () -> "")

/// A video of a note, played in place of the feed
module VideoPlayer =

    type Model = {
        /// The address of the video
        Url: string
    }

    type Msg =
        | Back

    type ExternalMsg =
        | Close

    let init (url: string) = { Url = url }

    let update (msg: Msg) (model: Model) : Model * ExternalMsg =
        match msg with
        | Back -> model, Close

    // The file's name, from the end of its address
    let private fileName (url: string) =
        match Uri.TryCreate(url, UriKind.Absolute) with
        | true, uri when uri.Segments.Length > 1 -> Uri.UnescapeDataString(uri.Segments[uri.Segments.Length - 1])
        | _ -> url

    let private header (model: Model) dispatch : IView =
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
                Button.create [
                    Button.dock Dock.Right
                    Button.content "Open in browser"
                    Button.padding (Thickness(10.0, 4.0))
                    ToolTip.tip "Open the video in the web browser"
                    Button.onClick (fun _ -> Feed.openUrlInBrowser model.Url)
                ]
                TextBlock.create (Attrs.subheading @ Attrs.ellipsisText @ [
                    TextBlock.verticalAlignment VerticalAlignment.Center
                    TextBlock.text $"Video: {fileName model.Url}"
                ])
            ]
        ]

    let view (model: Model) dispatch : IView =
        DockPanel.create [
            DockPanel.children [
                header model dispatch
                TextBlock.create (Attrs.caption @ Attrs.ellipsisText @ [
                    TextBlock.dock Dock.Bottom
                    TextBlock.margin (Spacing.top 6.0)
                    TextBlock.text "Click the video or press Space to pause it. The arrows go 5 seconds back or forward, M turns the sound off."
                ])
                Border.create [
                    Border.cornerRadius Radius.medium
                    Border.clipToBounds true
                    Border.background Brushes.Black
                    Border.child (
                        VideoPlayerControl.create [ VideoPlayerControl.source model.Url ]
                        // A new player for each video
                        |> View.withKey model.Url
                        :> IView)
                ]
            ]
        ]
        :> IView
