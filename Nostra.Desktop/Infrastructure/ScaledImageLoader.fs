namespace Nostra.Desktop

open System.IO
open System.Threading.Tasks
open Avalonia
open Avalonia.Media.Imaging
open AsyncImageLoader.Loaders

/// Loads the pictures that notes and link previews show from their URLs. The library's own loader
/// keeps each picture at its full size for the whole session: a phone photo takes 48 MB, and
/// scaling a few of them down on every frame made scrolling slow. This one keeps pictures at most
/// maxSize pixels on each side.
///
/// A picture whose source names a folder of the picture cache (`PictureSource.cachedIn`) is read
/// from that folder, under `cacheFolder`, or else downloaded and written there.
///
/// A frame of a video (`PictureSource.videoFrame`) is made by libvlc (`VideoFrame.grab`) where a
/// picture would be downloaded: it is kept in memory or on disk as a picture is.
type ScaledImageLoader(maxSize: int, cacheFolder: string) =
    inherit RamCachedWebImageLoader()

    static let decode (bytes: byte[]) =
        try
            use stream = new MemoryStream(bytes)
            Some (new Bitmap(stream))
        with _ -> None

    // Protected members can't be used inside a task, but a member that uses them can
    member private this.Download(url: string) = this.LoadDataFromExternalAsync url

    override this.LoadDataFromExternalAsync(url: string) : Task<byte[] | null> =
        match PictureSource.videoOf url with
        | Some video ->
            task {
                match! VideoFrame.grab video with
                | Some bytes -> return (bytes: byte[] | null)
                | None -> return null
            }
        | None -> base.LoadDataFromExternalAsync url

    member private this.LoadCached(url: string, folder: string) : Task<Bitmap | null> =
        task {
            match PictureCache.tryRead folder url |> Option.bind decode with
            | Some bitmap -> return bitmap
            | None ->
                match! this.Download url with
                | null -> return (null: Bitmap | null)
                | bytes ->
                    match decode bytes with
                    | Some bitmap ->
                        PictureCache.write folder url bytes
                        return bitmap
                    | None -> return (null: Bitmap | null)
        }

    override this.LoadAsync(source: string) : Task<Bitmap | null> =
        // base can't be used inside the task, so the full-size load starts here
        let loading =
            match PictureSource.parse source with
            | url, Some folder -> this.LoadCached(url, Path.Combine(cacheFolder, folder))
            | url, None -> base.LoadAsync url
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
