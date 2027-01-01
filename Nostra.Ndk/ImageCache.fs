namespace Nostra.Ndk

open System
open System.Collections.Concurrent
open System.Collections.Generic
open System.IO
open System.Net.Http
open Nostra
open Nostra.Client
open Nostra.Client.Request
open Nostra.Client.Communication
open Nostra.Client.Response

// ============================================================================
// IMAGE CACHE - Fetch and cache profile images to disk
// ============================================================================
/// The picture of each author's profile, one file per author, named after their public key,
/// with the URL it was downloaded from beside it. A picture is never removed: a new picture of the
/// author replaces it. Files saved before URLs were recorded have none, and count as not current.
module ImageCache =
    type ImageFetchStatus =
        | NotFetched
        | Fetching
        | Fetched
        | Failed

    type ImageCache = {
        CacheDir: string
        /// By author and URL, the downloads of this session
        Status: ConcurrentDictionary<string, ImageFetchStatus>
    }

    let create (cacheDir: string) =
        Directory.CreateDirectory(cacheDir) |> ignore
        // What a crash left half written: not pictures, which are never removed
        for file in Directory.GetFiles(cacheDir, "*.tmp") do
            if DateTime.UtcNow - File.GetLastWriteTimeUtc file > TimeSpan.FromHours 1.0 then
                try File.Delete file with _ -> ()
        { CacheDir = cacheDir; Status = ConcurrentDictionary<string, ImageFetchStatus>() }

    let private getImagePath (cache: ImageCache) (authorKey: byte[]) =
        let hex = Utils.toHex authorKey
        Path.Combine(cache.CacheDir, $"{hex}.jpg")

    let private getUrlPath (cache: ImageCache) (authorKey: byte[]) =
        let hex = Utils.toHex authorKey
        Path.Combine(cache.CacheDir, $"{hex}.url")

    let exists (authorKey: byte[]) (cache: ImageCache) =
        let path = getImagePath cache authorKey
        File.Exists(path)

    /// The URL the author's picture was downloaded from, when it was recorded
    let savedUrl (authorKey: byte[]) (cache: ImageCache) =
        let path = getUrlPath cache authorKey
        if File.Exists path then
            try Some (File.ReadAllText path)
            with _ -> None
        else None

    /// Whether the author's saved picture is the one at `url`
    let isCurrent (authorKey: byte[]) (url: string) (cache: ImageCache) =
        exists authorKey cache && savedUrl authorKey cache = Some url

    let tryLoad (authorKey: byte[]) (cache: ImageCache) =
        let path = getImagePath cache authorKey
        if File.Exists(path) then
            try Some (File.ReadAllBytes(path))
            with _ -> None
        else None

    /// The author's saved picture, if it is the one at `url`
    let tryLoadCurrent (authorKey: byte[]) (url: string) (cache: ImageCache) =
        if savedUrl authorKey cache = Some url then tryLoad authorKey cache else None

    // Writes a file whole or not at all, in place of the one there
    let private replace (path: string) (write: string -> unit) =
        let temporary = $"{path}.{Guid.NewGuid():N}.tmp"
        try
            write temporary
            File.Move(temporary, path, true)
            true
        with _ ->
            try File.Delete temporary with _ -> ()
            false

    /// Saves the author's picture, downloaded from `url`, in place of the one saved before. The
    /// URL is written after the picture: a picture is current only once it is whole.
    let save (authorKey: byte[]) (url: string) (data: byte[]) (cache: ImageCache) =
        replace (getImagePath cache authorKey) (fun path -> File.WriteAllBytes(path, data))
        && replace (getUrlPath cache authorKey) (fun path -> File.WriteAllText(path, url))

    let private statusKey (authorKey: byte[]) (url: string) = $"{Utils.toHex authorKey} {url}"

    let getStatus (authorKey: byte[]) (url: string) (cache: ImageCache) =
        match cache.Status.TryGetValue(statusKey authorKey url) with
        | true, status -> status
        | false, _ -> if isCurrent authorKey url cache then Fetched else NotFetched

    let setStatus (authorKey: byte[]) (url: string) (status: ImageFetchStatus) (cache: ImageCache) =
        cache.Status.[statusKey authorKey url] <- status

    let fetchAndCache (imageUrl: string) (authorKey: byte[]) (cache: ImageCache) = async {
        if String.IsNullOrEmpty(imageUrl) then
            return (false, "Empty URL")
        else
            let setStatus status = setStatus authorKey imageUrl status cache
            try
                setStatus Fetching
                use client = new HttpClient()
                client.Timeout <- TimeSpan.FromSeconds(15.0)
                client.DefaultRequestHeaders.Add("User-Agent", "Mozilla/5.0 (compatible; Nostra/1.0)")

                let! response = client.GetAsync(imageUrl) |> Async.AwaitTask
                if response.IsSuccessStatusCode then
                    let! bytes = response.Content.ReadAsByteArrayAsync() |> Async.AwaitTask
                    if bytes.Length > 0 && bytes.Length < 5 * 1024 * 1024 then
                        let saved = save authorKey imageUrl bytes cache
                        setStatus (if saved then Fetched else Failed)
                        if saved then return (true, "")
                        else return (false, "Failed to save to disk")
                    else
                        setStatus Failed
                        return (false, $"Invalid size: {bytes.Length} bytes")
                else
                    setStatus Failed
                    return (false, $"HTTP {int response.StatusCode}")
            with ex ->
                setStatus Failed
                return (false, ex.Message)
    }
