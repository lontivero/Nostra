namespace Nostra.Desktop

open System
open System.IO
open System.Threading.Tasks
open Avalonia.Controls
open Avalonia.Input
open Avalonia.Input.Platform
open Avalonia.Media.Imaging
open Avalonia.Platform.Storage

/// Pictures and videos for the compose box, which go to the account's media servers: pasted,
/// dropped on it or chosen in a file dialog
module ClipboardMedia =

    /// A file to upload: its bytes, its MIME type, and its name when a file was copied
    type Media = {
        Bytes: byte[]
        ContentType: string
        Name: string option
    }

    /// The largest file uploaded: it is held whole in memory, and servers refuse larger ones
    let maxBytes = 100L * 1024L * 1024L

    let private typesByExtension =
        dict [
            ".png", "image/png"
            ".jpg", "image/jpeg"
            ".jpeg", "image/jpeg"
            ".gif", "image/gif"
            ".webp", "image/webp"
            ".avif", "image/avif"
            ".mp4", "video/mp4"
            ".webm", "video/webm"
            ".mov", "video/quicktime" ]

    /// The MIME type of a picture or video, by its file's extension; None for other files
    let contentTypeOf (fileName: string) =
        match typesByExtension.TryGetValue ((string (Path.GetExtension fileName)).ToLowerInvariant()) with
        | true, contentType -> Some contentType
        | _ -> None

    // Why a file is not uploaded, when it is not a picture or video
    let private notMedia =
        let extensions = typesByExtension.Keys |> Seq.map (fun extension -> extension.TrimStart '.') |> String.concat ", "
        $"it is not a picture or video the app uploads ({extensions})"

    /// A size for people to read: "830 bytes", "120 KB", "4.2 MB"
    let describeSize (bytes: int64) =
        if bytes < 1024L then $"{bytes} bytes"
        elif bytes < 1024L * 1024L then $"{bytes / 1024L} KB"
        else $"%.1f{float bytes / 1024.0 / 1024.0} MB"

    /// What a file pasted is called: its name, or what it is, with its size
    let describe (media: Media) =
        let what =
            match media.Name with
            | Some name -> name
            | None when media.ContentType.StartsWith "video/" -> "a video"
            | None -> "a picture"
        $"{what} ({describeSize media.Bytes.LongLength})"

    let private tooLarge (size: int64) =
        Error $"it is {describeSize size}, more than the {describeSize maxBytes} the app uploads"

    // A stream's bytes, up to `maxBytes`
    let private readAtMost (stream: Stream) = task {
        use memory = new MemoryStream()
        let buffer = Array.zeroCreate<byte> 81920
        let mutable total = 0L
        let mutable reading = true
        while reading do
            let! read = stream.ReadAsync(buffer, 0, buffer.Length)
            total <- total + int64 read
            if read = 0 || total > maxBytes then reading <- false
            else memory.Write(buffer, 0, read)
        return if total > maxBytes then tooLarge total else Ok (memory.ToArray())
    }

    // The types of pictures a clipboard may hold as they were copied, the ones preferred first:
    // the copy keeps its size and quality, where a bitmap would become a PNG
    let private pictureTypes = [ "image/png"; "image/jpeg"; "image/gif"; "image/webp" ]

    /// What the clipboard holds to upload: the first picture or video among the files copied, or
    /// else a picture, unless it also holds text, which is pasted then. None: nothing to upload.
    let tryRead (clipboard: IClipboard) : Task<Result<Media, string> option> = task {
        let! formats = clipboard.GetDataFormatsAsync()
        let has (format: DataFormat) = formats |> Seq.exists (fun held -> held = format)
        let! files =
            if has DataFormat.File then clipboard.TryGetFilesAsync()
            else Task.FromResult (null: IStorageItem[] | null)
        // A file manager copies files with their paths as text: the files are what was meant
        let mediaFile =
            files
            |> Option.ofObj
            |> Option.defaultValue [||]
            |> Array.tryPick (function
                | :? IStorageFile as file -> contentTypeOf file.Name |> Option.map (fun contentType -> file, contentType)
                | _ -> None)
        match mediaFile with
        | Some (file, contentType) ->
            use! stream = file.OpenReadAsync()
            let! bytes = readAtMost stream
            return Some (bytes |> Result.map (fun bytes -> { Bytes = bytes; ContentType = contentType; Name = Some file.Name }))
        | None when has DataFormat.Text ->
            return None
        | None ->
            match pictureTypes |> List.tryFind (fun pictureType -> formats |> Seq.exists (fun held -> held.Identifier = pictureType)) with
            | Some pictureType ->
                let! bytes = clipboard.TryGetValueAsync(DataFormat.CreateBytesPlatformFormat pictureType)
                return
                    match bytes with
                    | null -> None
                    | bytes when bytes.LongLength > maxBytes -> Some (tooLarge bytes.LongLength)
                    | bytes -> Some (Ok { Bytes = bytes; ContentType = pictureType; Name = None })
            | None when has DataFormat.Bitmap ->
                let! bitmap = clipboard.TryGetBitmapAsync()
                match bitmap with
                | null -> return None
                | bitmap ->
                    use bitmap = bitmap
                    use memory = new MemoryStream()
                    bitmap.Save(memory, PngBitmapEncoderOptions.Default)
                    return Some (Ok { Bytes = memory.ToArray(); ContentType = "image/png"; Name = None })
            | None ->
                return None
    }

    /// What a picture or video pasted is called when it cannot be uploaded
    let pasted = "What was pasted"

    // A file to upload, or why it is not uploaded, with its name
    let private readItem (item: IStorageItem) : Task<string * Result<Media, string>> = task {
        match item with
        | :? IStorageFile as file ->
            match contentTypeOf file.Name with
            | Some contentType ->
                try
                    // A file too large is not read at all, when its size is known
                    let! properties = file.GetBasicPropertiesAsync()
                    match Option.ofNullable properties.Size with
                    | Some size when int64 size > maxBytes ->
                        return file.Name, tooLarge (int64 size)
                    | _ ->
                        use! stream = file.OpenReadAsync()
                        let! bytes = readAtMost stream
                        return file.Name, bytes |> Result.map (fun bytes -> { Bytes = bytes; ContentType = contentType; Name = Some file.Name })
                with ex ->
                    return file.Name, Error $"it could not be read: {ex.GetBaseException().Message}"
            | None ->
                return file.Name, Error notMedia
        | folder ->
            return folder.Name, Error "it is a folder"
    }

    /// Reads files dropped or chosen, one after another, and gives `upload` each picture or video,
    /// or why a file is not uploaded, with its name
    let attach (items: IStorageItem seq) (upload: string * Result<Media, string> -> unit) = task {
        for item in List.ofSeq items do
            let! media = readItem item
            upload media
    }

    // The files a dialog offers of each type, by extension. The patterns are given in both cases,
    // as a file chooser may tell them apart ("IMG_0001.JPG").
    let private filesOfType (name: string) (extensions: string seq) =
        FilePickerFileType(
            name,
            Patterns = [| for extension in extensions do
                            "*" + extension
                            "*" + extension.ToUpperInvariant() |],
            MimeTypes = (extensions |> Seq.map (fun extension -> typesByExtension[extension]) |> Seq.distinct |> Array.ofSeq))

    /// The files a file dialog offers: the pictures and videos the app uploads
    let fileType = filesOfType "Pictures and videos" typesByExtension.Keys

    /// The pictures alone, for a profile's picture or banner
    let pictureType =
        typesByExtension
        |> Seq.filter (fun entry -> entry.Value.StartsWith "image/")
        |> Seq.map _.Key
        |> filesOfType "Pictures"

    // Opens a file dialog and gives `upload` what is chosen, as `attach` does
    let private pickWith (options: FilePickerOpenOptions) (storage: IStorageProvider) (upload: string * Result<Media, string> -> unit) = task {
        let! chosen =
            task {
                try
                    let! files = storage.OpenFilePickerAsync options
                    return Ok files
                with ex ->
                    return Error ex
            }
        match chosen with
        | Ok files -> do! attach (Seq.cast files) upload
        | Error ex -> upload ("The file dialog", Error $"it could not be opened: {ex.GetBaseException().Message}")
    }

    /// Opens a file dialog for pictures and videos, several at a time, and gives `upload` what
    /// is chosen, as `attach` does. Nothing chosen: nothing is uploaded.
    let pick (storage: IStorageProvider) (upload: string * Result<Media, string> -> unit) =
        let options = FilePickerOpenOptions(Title = "Attach pictures or videos", AllowMultiple = true, FileTypeFilter = [| fileType |])
        pickWith options storage upload

    /// Opens a file dialog, titled `title`, for one picture, and gives `upload` the one chosen
    let pickPicture (title: string) (storage: IStorageProvider) (upload: string * Result<Media, string> -> unit) =
        let options = FilePickerOpenOptions(Title = title, AllowMultiple = false, FileTypeFilter = [| pictureType |])
        pickWith options storage upload

    /// Pastes what the clipboard holds in a text box: a picture or video goes to `upload` (named
    /// `pasted`), text is typed in as the box pastes it. For the box's PastingFromClipboard event,
    /// marked handled before: the box itself pastes nothing but text.
    let paste (clipboard: IClipboard) (textBox: TextBox) (upload: string * Result<Media, string> -> unit) = task {
        let! media =
            task {
                try return! tryRead clipboard
                with ex -> return Some (Error $"the clipboard could not be read: {ex.GetBaseException().Message}")
            }
        match media with
        | Some media -> upload (pasted, media)
        | None ->
            match! clipboard.TryGetTextAsync() with
            | null | "" -> ()
            | text -> textBox.RaiseEvent(TextInputEventArgs(RoutedEvent = InputElement.TextInputEvent, Text = text))
    }
