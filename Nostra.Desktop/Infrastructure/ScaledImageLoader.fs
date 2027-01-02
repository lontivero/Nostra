namespace Nostra.Desktop

open System.Collections.Concurrent
open System.Collections.Generic
open System.IO
open System.Threading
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
///
/// Pictures are decoded here (`PictureDecoding`), turned as their EXIF says: the library's loader
/// drew a phone's photo as stored, sideways.
///
/// A picture asked for again while it loads waits for that load. The library's memory cache did
/// not: the controls ask from the thread pool, all at once, and a custom emoji written six times
/// in a note was downloaded six times.
///
/// Pictures are downloaded with the app's picture client (`NostrService.pictureClient`: its
/// User-Agent, its timeouts), `maxDownloads` at once, the others waiting for their turn: every
/// picture on screen started at once, and a phone's photo of 18 MB shared the bandwidth with
/// the profile pictures beside it, which all came late.
type ScaledImageLoader(maxSize: int, cacheFolder: string) =
    inherit RamCachedWebImageLoader(NostrService.pictureClient.Value, false)

    static let maxDownloads = 8
    static let downloads = new SemaphoreSlim(maxDownloads)

    static let decode (bytes: byte[]) =
        try
            Some (PictureDecoding.decode PictureDecoding.Whole bytes)
        with _ -> None

    // The picture's bytes, or null when it could not be downloaded, as the library's download
    static let download (url: string) : Task<byte[] | null> =
        task {
            do! downloads.WaitAsync()
            try
                try
                    let! bytes = NostrService.pictureClient.Value.GetByteArrayAsync url
                    return (bytes: byte[] | null)
                with _ ->
                    return null
            finally
                downloads.Release() |> ignore
        }

    // The loads under way, by source
    let loading = ConcurrentDictionary<string, Lazy<Task<Bitmap | null>>>()

    // Protected members can't be used inside a task, but a member that uses them can
    member private this.Download(url: string) = this.LoadDataFromExternalAsync url

    member private this.Provide(source: string) = base.ProvideImageAsync source

    member private this.Provide(source: string, storage: Avalonia.Platform.Storage.IStorageProvider | null) =
        base.ProvideImageAsync(source, storage)

    // The load of `source` under way, or a new one made by `load`, forgotten once done: the
    // memory cache keeps the picture, and a load that failed is tried again the next time
    member private this.Shared(source: string, load: unit -> Task<Bitmap | null>) : Task<Bitmap | null> =
        let shared = loading.GetOrAdd(source, fun _ -> Lazy<Task<Bitmap | null>>(load))
        task {
            try
                return! shared.Value
            finally
                loading.TryRemove(KeyValuePair(source, shared)) |> ignore
        }

    override this.ProvideImageAsync(source: string) =
        this.Shared(source, fun () -> this.Provide source)

    override this.ProvideImageAsync(source: string, storage: Avalonia.Platform.Storage.IStorageProvider | null) =
        this.Shared(source, fun () -> this.Provide(source, storage))

    override this.LoadDataFromExternalAsync(url: string) : Task<byte[] | null> =
        match PictureSource.videoOf url with
        | Some video ->
            task {
                match! VideoFrame.grab video with
                | Some bytes -> return (bytes: byte[] | null)
                | None -> return null
            }
        | None -> download url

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

    // Downloaded, then decoded here: the library's own load decodes as Avalonia does
    member private this.LoadDownloaded(url: string) : Task<Bitmap | null> =
        task {
            match! this.Download url with
            | null -> return (null: Bitmap | null)
            | bytes ->
                match decode bytes with
                | Some bitmap -> return bitmap
                | None -> return (null: Bitmap | null)
        }

    override this.LoadAsync(source: string) : Task<Bitmap | null> =
        // base can't be used inside the task, so the full-size load starts here
        let loading =
            match PictureSource.parse source with
            | url, Some folder -> this.LoadCached(url, Path.Combine(cacheFolder, folder))
            | url, None when url.StartsWith "http://" || url.StartsWith "https://" || (PictureSource.videoOf url).IsSome ->
                this.LoadDownloaded url
            // A file or a resource of the app's, which the library reads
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
