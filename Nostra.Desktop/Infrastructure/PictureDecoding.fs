namespace Nostra.Desktop

open System.IO
open Avalonia
open Avalonia.Media.Imaging
open Avalonia.Platform
open SkiaSharp

/// Pictures decoded as they are meant to be seen. A phone stores a photo as its sensor took it,
/// and says in its EXIF how to turn it (and mirror it, for a selfie): its orientation. Avalonia
/// decodes with Skia's bitmap decoder, which draws the pixels as stored, and photos from phones
/// showed sideways. Skia's image decoder (`SKImage.FromEncodedData`) turns them.
module PictureDecoding =

    /// The size a picture is wanted at
    type Fit =
        /// Its own
        | Whole
        /// Made smaller when a side is longer than this, in pixels
        | Within of int
        /// This wide, in pixels
        | ToWidth of int

    // How the picture is stored: TopLeft, as it is shown, when its EXIF says nothing or it has none
    let private originOf (bytes: byte[]) =
        use data = SKData.CreateCopy bytes
        match SKCodec.Create data with
        | null -> SKEncodedOrigin.TopLeft
        | codec ->
            try codec.EncodedOrigin
            finally codec.Dispose()

    // The picture turned as its orientation says, at the size `fit` asks, in a bitmap of Avalonia's
    let private turned (fit: Fit) (bytes: byte[]) : Bitmap =
        match SKImage.FromEncodedData bytes with
        | null -> invalidArg (nameof bytes) "not a picture"
        | image ->
            use image = image
            let scale =
                match fit with
                | Whole -> 1.0
                | Within side -> min 1.0 (float side / float (max image.Width image.Height))
                | ToWidth width -> float width / float image.Width
            let sideOf (length: int) = max 1 (int (round (float length * scale)))
            let info = SKImageInfo(sideOf image.Width, sideOf image.Height, SKColorType.Bgra8888, SKAlphaType.Premul)
            use pixels = new SKBitmap(info)
            use canvas = new SKCanvas(pixels)
            // Linear between the levels of a mipmap, as Avalonia's high quality: at its own size,
            // each pixel as it is
            let sampling = SKSamplingOptions(SKFilterMode.Linear, SKMipmapMode.Linear)
            canvas.DrawImage(image, SKRect.Create(float32 info.Width, float32 info.Height), sampling)
            canvas.Flush()
            new Bitmap(PixelFormat.Bgra8888, AlphaFormat.Premul, pixels.GetPixels(), PixelSize(info.Width, info.Height), Vector(96.0, 96.0), pixels.RowBytes)

    /// The picture in `bytes`, as its EXIF orientation says to show it, at the size `fit` asks.
    /// Throws when it is not a picture.
    let decode (fit: Fit) (bytes: byte[]) : Bitmap =
        if originOf bytes <> SKEncodedOrigin.TopLeft then
            turned fit bytes
        else
            use stream = new MemoryStream(bytes)
            match fit with
            | Whole -> new Bitmap(stream)
            | ToWidth width -> Bitmap.DecodeToWidth(stream, width)
            | Within side ->
                let bitmap = new Bitmap(stream)
                let size = bitmap.PixelSize
                if size.Width <= side && size.Height <= side then
                    bitmap
                else
                    bitmap.Dispose()
                    stream.Position <- 0L
                    if size.Width >= size.Height then Bitmap.DecodeToWidth(stream, side)
                    else Bitmap.DecodeToHeight(stream, side)
