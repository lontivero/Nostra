namespace Nostra.Desktop

open System.Threading.Tasks
open Avalonia
open Avalonia.Media.Imaging
open AsyncImageLoader.Loaders

/// Loads the pictures that notes and link previews show from their URLs. The library's own loader
/// keeps each picture at its full size for the whole session: a phone photo takes 48 MB, and
/// scaling a few of them down on every frame made scrolling slow. This one keeps pictures at most
/// maxSize pixels on each side.
type ScaledImageLoader(maxSize: int) =
    inherit RamCachedWebImageLoader()

    override _.LoadAsync(url: string) : Task<Bitmap | null> =
        // base can't be used inside the task, so the full-size load starts here
        let loading = base.LoadAsync url
        task {
            match! loading with
            | null -> return (null: Bitmap | null)
            | bitmap ->
                let size = bitmap.PixelSize
                let scale = min 1.0 (min (float maxSize / float size.Width) (float maxSize / float size.Height))
                if scale >= 1.0 then
                    return bitmap
                else
                    let scaledSize = PixelSize(max 1 (int (float size.Width * scale)), max 1 (int (float size.Height * scale)))
                    let scaled = bitmap.CreateScaledBitmap(scaledSize, BitmapInterpolationMode.HighQuality)
                    bitmap.Dispose()
                    return scaled
        }
