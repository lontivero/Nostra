namespace Nostra.Desktop

#nowarn "9" // Frames are copied between buffers of libvlc's and the app's by their addresses

open System
open System.Runtime.InteropServices
open System.Threading
open System.Threading.Tasks
open Avalonia
open Avalonia.Media.Imaging
open LibVLCSharp.Shared
open SkiaSharp

/// libvlc, which plays the videos. It ships with the app on Windows and macOS; on Linux it is
/// the system's.
module Vlc =

    /// The app's libvlc, loaded the first time a video plays (it takes a moment), or why it
    /// could not be loaded
    let instance: Lazy<Result<LibVLC, string>> =
        lazy (
            try
                Core.Initialize()
                // The app draws the frames: libvlc writes no title over them, and keeps away from
                // the X server Avalonia uses
                Ok (new LibVLC("--no-xlib", "--no-video-title-show", "--quiet"))
            with e ->
                Error e.Message)

    /// What the player says when libvlc could not be loaded
    let missing (reason: string) =
        if OperatingSystem.IsLinux() then
            "Videos are played by VLC, which was not found. Install VLC (the vlc or libvlc package) to watch them here."
        else
            $"VLC, which plays videos, could not be loaded: {reason}"

    /// The size to ask libvlc's frames in: the video track's, with its pixels' shape, turned as
    /// libvlc turns it (its `suggested` size is portrait or landscape as the video is shown), and
    /// made smaller to `maxSide`. libvlc's suggested size alone can be off: a 320×176 video came
    /// as 320×194.
    let frameSize (maxSide: float) (track: VideoTrack option) (suggested: uint32 * uint32) : uint32 * uint32 =
        let suggestedWidth, suggestedHeight = float (fst suggested), float (snd suggested)
        let w, h =
            match track with
            | Some track when track.Width > 0u && track.Height > 0u ->
                let w =
                    if track.SarNum > 0u && track.SarDen > 0u then float track.Width * float track.SarNum / float track.SarDen
                    else float track.Width
                let h = float track.Height
                if (w > h) <> (suggestedWidth > suggestedHeight) && suggestedWidth <> suggestedHeight then h, w else w, h
            | _ -> suggestedWidth, suggestedHeight
        let scale = if w <= 0.0 || h <= 0.0 then 1.0 else min 1.0 (maxSide / max w h)
        uint32 (Math.Round(w * scale)) |> max 2u, uint32 (Math.Round(h * scale)) |> max 2u

    /// The video track of `media`, once libvlc read it
    let videoTrack (media: Media) =
        try
            media.Tracks
            |> Array.tryFind (fun track -> track.TrackType = TrackType.Video)
            |> Option.map _.Data.Video
        with _ -> None

/// The memory one player decodes its frames into, and its callbacks: libvlc's threads fill and
/// free it, the UI thread copies from it. Each player has its own, so a player that stops late
/// cannot free the frames of the next one.
type VideoFrames() =
    // Guards the buffers
    let sync = obj ()
    // Where libvlc decodes a frame, and the last whole frame, copied there when it is due
    let mutable decoding = IntPtr.Zero
    let mutable latest = IntPtr.Zero
    let mutable width = 0
    let mutable height = 0
    // A frame arrived since the last was taken
    let mutable fresh = false

    let free () =
        if decoding <> IntPtr.Zero then Marshal.FreeHGlobal decoding
        if latest <> IntPtr.Zero then Marshal.FreeHGlobal latest
        decoding <- IntPtr.Zero
        latest <- IntPtr.Zero
        width <- 0
        height <- 0
        fresh <- false

    /// libvlc keeps no reference to the callbacks: these do, until the player is released
    member val Callbacks: obj list = [] with get, set

    /// Frames of `w` by `h` pixels, 4 bytes each, will come
    member _.Allocate(w: int, h: int) =
        lock sync (fun () ->
            free ()
            decoding <- Marshal.AllocHGlobal(w * 4 * h)
            latest <- Marshal.AllocHGlobal(w * 4 * h)
            width <- w
            height <- h)

    member _.Free() = lock sync free

    /// Where libvlc decodes the next frame
    member _.Decoding = decoding

    /// A frame was decoded and is due: it is kept until taken
    member _.Decoded() =
        lock sync (fun () ->
            if decoding <> IntPtr.Zero then
                let bytes = int64 width * 4L * int64 height
                Buffer.MemoryCopy(decoding.ToPointer(), latest.ToPointer(), bytes, bytes)
                fresh <- true)

    /// A copy of the latest frame: its width, height and pixels (blue, green, red and a byte
    /// unused), once one came
    member _.Snapshot() : (int * int * byte[]) option =
        lock sync (fun () ->
            if latest = IntPtr.Zero then None
            else
                let pixels = Array.zeroCreate<byte> (width * 4 * height)
                Marshal.Copy(latest, pixels, 0, pixels.Length)
                Some (width, height, pixels))

    /// Copies the latest frame, when one came since the last taken, into the bitmap `target`
    /// gives for its size. Whether there was one.
    member _.TakeLatest(target: PixelSize -> WriteableBitmap) : bool =
        lock sync (fun () ->
            if not fresh || latest = IntPtr.Zero then false
            else
                let frame = target (PixelSize(width, height))
                use pixels = frame.Lock()
                let rowBytes = width * 4
                if pixels.RowBytes = rowBytes then
                    let bytes = int64 rowBytes * int64 height
                    Buffer.MemoryCopy(latest.ToPointer(), pixels.Address.ToPointer(), bytes, bytes)
                else
                    for row in 0 .. height - 1 do
                        Buffer.MemoryCopy(
                            (latest + nativeint (row * rowBytes)).ToPointer(),
                            (pixels.Address + nativeint (row * pixels.RowBytes)).ToPointer(),
                            int64 pixels.RowBytes,
                            int64 rowBytes)
                fresh <- false
                true)

/// Pictures of videos, for the cards of the videos in notes: a frame near the start of each,
/// which libvlc decodes without the sound, as it would play it, and the app keeps.
module VideoFrame =

    // A card is 200 high: frames are made smaller to this on their longer side
    let private maxSide = 640.0
    // Videos opened at once: each downloads its start and decodes it
    let private opened = new SemaphoreSlim(2)
    // How long a video has to show a frame
    let private timeout = TimeSpan.FromSeconds 20.0
    // A frame darker than this (its mean, of 255) is likely a fade from black: a brighter one is
    // waited for, as long as `brighterWithin`, and the brightest is kept
    let private darkBelow = 24.0
    let private brighterWithin = TimeSpan.FromSeconds 2.0

    /// How bright a frame is: the mean of its colors (blue, green, red and a byte unused), in one
    /// pixel of 7
    let brightness (pixels: byte[]) =
        let mutable sum = 0L
        let mutable count = 0L
        let mutable index = 0
        while index + 2 < pixels.Length do
            sum <- sum + int64 pixels[index] + int64 pixels[index + 1] + int64 pixels[index + 2]
            count <- count + 3L
            index <- index + 28
        if count = 0L then 0.0 else float sum / float count

    // The frame as JPEG
    let private encode (width: int, height: int, pixels: byte[]) =
        use bitmap = new SKBitmap(SKImageInfo(width, height, SKColorType.Bgra8888, SKAlphaType.Opaque))
        Marshal.Copy(pixels, 0, bitmap.GetPixels(), min pixels.Length (bitmap.RowBytes * height))
        use image = SKImage.FromBitmap bitmap
        use data = image.Encode(SKEncodedImageFormat.Jpeg, 80)
        data.ToArray()

    let private grabWith (vlc: LibVLC) (url: string) : Task<byte[] option> =
        task {
            let frames = VideoFrames()
            // The brightest frame so far, and whether a brighter one is being waited for
            let best = ref None
            let waiting = ref false
            let sync = obj ()
            // Its continuation must not run on libvlc's thread, which may not stop the player
            let finished = TaskCompletionSource(TaskCreationOptions.RunContinuationsAsynchronously)
            let finish () = finished.TrySetResult() |> ignore
            use media = new Media(vlc, Uri url, [| ":no-audio" |])
            let player = new MediaPlayer(vlc)
            let format =
                MediaPlayer.LibVLCVideoFormatCb(fun _opaque chroma frameWidth frameHeight pitches lines ->
                    let w, h = Vlc.frameSize maxSide (Vlc.videoTrack media) (frameWidth, frameHeight)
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
                    if not finished.Task.IsCompleted then
                        frames.Decoded()
                        match frames.Snapshot() with
                        | Some frame ->
                            let _, _, pixels = frame
                            let light = brightness pixels
                            let wait =
                                lock sync (fun () ->
                                    if best.Value |> Option.forall (fun (brightest, _) -> light > brightest) then
                                        best.Value <- Some (light, frame)
                                    let first = not waiting.Value
                                    waiting.Value <- true
                                    first)
                            if light >= darkBelow then finish ()
                            elif wait then Task.Delay(brighterWithin).ContinueWith(fun (_: Task) -> finish ()) |> ignore
                        | None -> ())
            player.SetVideoFormatCallbacks(format, cleanup)
            player.SetVideoCallbacks(lockFrame, unlockFrame, display)
            player.EndReached.Add(fun _ -> finish ())
            player.EncounteredError.Add(fun _ -> finish ())
            player.Play media |> ignore
            let! _ = Task.WhenAny(finished.Task, Task.Delay timeout)
            player.Stop()
            player.Dispose()
            frames.Free()
            // libvlc kept no reference to the callbacks: they had to live until it stopped
            GC.KeepAlive [ box format; box cleanup; box lockFrame; box unlockFrame; box display ]
            return lock sync (fun () -> best.Value) |> Option.map (snd >> encode)
        }

    /// A picture of the video at `url`, as JPEG: its first frame that is not dark, or the
    /// brightest of its first seconds. None when libvlc is missing or cannot show the video.
    /// Videos are opened two at a time, off the calling thread.
    let grab (url: string) : Task<byte[] option> =
        Task.Run<byte[] option>(fun () ->
            task {
                do! opened.WaitAsync()
                try
                    try
                        match Vlc.instance.Force() with
                        | Ok vlc -> return! grabWith vlc url
                        | Error _ -> return None
                    with _ ->
                        return None
                finally
                    opened.Release() |> ignore
            })
