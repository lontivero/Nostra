namespace Nostra.Desktop

open System
open System.IO
open System.Security.Cryptography
open System.Text

/// Pictures kept on disk ("Display and cache" in Settings > Content), in a folder for each kind:
/// each file is a picture as it was downloaded, named after the SHA-256 of its URL, removed some
/// days after it was downloaded (`keptFor`). Profile pictures are not here: Ndk keeps them in its
/// image folder, by author, and never removes them.
module PictureCache =

    /// Next to Ndk's event store and image folder
    let defaultFolder =
        Path.Combine(Environment.GetFolderPath(Environment.SpecialFolder.LocalApplicationData), "nostra", "pictures")

    // The folders of the kinds of pictures, in the picture cache
    let notes = "notes"
    let previews = "previews"
    /// The pictures made of the videos in notes, cached with note pictures
    let videoFrames = "video-frames"
    /// The pictures of custom emoji (NIP-30), cached with note pictures
    let emoji = "emoji"
    /// The banners of authors' pages, cached with profile pictures
    let banners = "banners"
    let fullSize = "full-size"

    /// The folder of a kind of pictures, in the default picture cache
    let folderOf (kind: string) = Path.Combine(defaultFolder, kind)

    /// How long each kind's pictures are kept after they were downloaded: note pictures, the
    /// pictures of their videos and custom emoji 15 days, the others a week. Reading a picture does not keep it longer.
    let keptFor = [
        notes, TimeSpan.FromDays 15.0
        videoFrames, TimeSpan.FromDays 15.0
        emoji, TimeSpan.FromDays 15.0
        previews, TimeSpan.FromDays 7.0
        banners, TimeSpan.FromDays 7.0
        fullSize, TimeSpan.FromDays 7.0
    ]

    /// How many days a kind's pictures are kept
    let daysKept (kind: string) =
        keptFor |> List.tryFind (fst >> (=) kind) |> Option.map (snd >> _.TotalDays) |> Option.defaultValue 0.0

    /// Removes from the picture cache in `folder` the pictures downloaded longer ago than their
    /// kind keeps them (`keptFor`), and what a crash left half written. Returns how many files went.
    let removeExpired (folder: string) (now: DateTime) =
        keptFor
        |> List.sumBy (fun (kind, kept) ->
            let directory = Path.Combine(folder, kind)
            let files = try Directory.GetFiles directory with _ -> [||]
            files
            |> Array.filter (fun file ->
                let age = now - File.GetLastWriteTimeUtc file
                age > kept || (file.EndsWith ".tmp" && age > TimeSpan.FromHours 1.0))
            |> Array.sumBy (fun file -> try File.Delete file; 1 with _ -> 0))

    let private fileOf (folder: string) (url: string) =
        Path.Combine(folder, Convert.ToHexStringLower(SHA256.HashData(Encoding.UTF8.GetBytes url)))

    /// The picture downloaded from `url`, if `folder` holds it
    let tryRead (folder: string) (url: string) =
        try
            let path = fileOf folder url
            if File.Exists path then Some (File.ReadAllBytes path) else None
        with _ -> None

    /// Keeps in `folder` the picture downloaded from `url`. It is written whole or not at all: a
    /// picture cut short by a crash would be read as it is.
    let write (folder: string) (url: string) (bytes: byte[]) =
        let path = fileOf folder url
        let temporary = $"{path}.{Guid.NewGuid():N}.tmp"
        try
            Directory.CreateDirectory folder |> ignore
            File.WriteAllBytes(temporary, bytes)
            File.Move(temporary, path, true)
        with _ ->
            try File.Delete temporary with _ -> ()

/// What a picture control is given to load (`ImageLoader.SetSource`). The app has one loader for
/// every picture (`ScaledImageLoader`), so a picture to keep on disk says so in its source: its
/// URL, after the name of its folder in the picture cache.
module PictureSource =

    let private marker = "nostra-cached:"

    /// The source of a picture kept in `folder` of the picture cache
    let cachedIn (folder: string) (url: string) = $"{marker}{folder}:{url}"

    /// The source of a picture of a kind whose pictures are kept in `folder` when `choice` says so
    let ofChoice (choice: PictureChoice) (folder: string) (url: string) =
        if choice = DisplayAndCache then cachedIn folder url else url

    // A frame of a video is asked for by its URL after this, in place of a picture's URL
    let private videoMarker = "nostra-video:"

    /// The source of a picture of the video at `url`, a frame near its start that libvlc takes
    /// (`VideoFrame.grab`), kept on disk when `choice` says so, with the note pictures' choice
    let videoFrame (choice: PictureChoice) (url: string) =
        ofChoice choice PictureCache.videoFrames (videoMarker + url)

    /// The video a source's URL asks a frame of, when it asks for one
    let videoOf (url: string) =
        if url.StartsWith videoMarker then Some (url.Substring videoMarker.Length) else None

    /// The URL in a source, and the folder that keeps the picture, if one does
    let parse (source: string) : string * string option =
        if source.StartsWith marker then
            let rest = source.Substring marker.Length
            match rest.IndexOf ':' with
            | -1 -> source, None
            | colon -> rest.Substring(colon + 1), Some (rest.Substring(0, colon))
        else
            source, None
