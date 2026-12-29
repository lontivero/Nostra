namespace Nostra.Desktop

open System
open System.IO
open Thoth.Json.Net
open Nostra

/// The app's configuration: the relays it uses besides an account's, and in place of the lists an
/// account lacks, and the applications events open with. The code names no relay. The app ships
/// with config.json beside its binaries (`shippedPath`); the first run copies it next to the
/// accounts file (`pathNextTo`), and the app reads that copy, which the user may change. A list
/// the copy lacks is the shipped file's. The app writes in it the applications only
/// (`saveApplications`), and keeps the rest as it is.
module AppConfig =

    type Config = {
        /// The app's own relays (Settings > Relays, "Shared relays"), the same for every account:
        /// it reads from them and publishes to them besides each account's relays
        SharedRelays: string list
        /// Where Search looks for words (NIP-50) while the account lists no search relays (kind 10007)
        SearchRelays: string list
        /// What every event's menu opens it with ("Open with"), in this order: Settings > Content
        /// adds and removes them
        Applications: ExternalApp list
    }

    let empty = { SharedRelays = []; SearchRelays = []; Applications = [] }

    let private fileName = "config.json"

    /// The configuration of the app whose accounts are saved in `accountsFile`
    let pathNextTo (accountsFile: string) =
        Path.Combine(Path.GetDirectoryName accountsFile |> Option.ofObj |> Option.defaultValue "", fileName)

    /// The config.json that ships with the app, beside its binaries (in a script too, which runs
    /// from the SDK's folder: the folder of this assembly, not the process's)
    let shippedPath =
        let folder =
            match typeof<Config>.Assembly.Location with
            // An app published as a single file has no location
            | null | "" -> AppContext.BaseDirectory
            | location -> Path.GetDirectoryName location |> Option.ofObj |> Option.defaultValue AppContext.BaseDirectory
        Path.Combine(folder, fileName)

    // What a file says: each list it has. An address that is not a relay's is left out, and so is
    // an application without a name of its own or a web address.
    type private Read = {
        Shared: string list option
        Search: string list option
        Applications: ExternalApp list option
    }

    let private relaysDecoder : Decoder<string list> =
        Decode.list Decode.string |> Decode.map (List.choose RelayList.parseUrl >> List.distinct)

    let private applicationsDecoder : Decoder<ExternalApp list> =
        let entry =
            Decode.oneOf [
                Decode.object (fun get -> Some (get.Required.Field "name" Decode.string, get.Required.Field "uri" Decode.string))
                Decode.succeed None
            ]
        Decode.list entry
        |> Decode.map (fun entries ->
            entries
            |> List.choose id
            |> List.fold (fun apps (name, uri) ->
                match ExternalApp.parse name uri apps with
                | Ok app -> apps @ [ app ]
                | Error _ -> apps) [])

    let private readDecoder : Decoder<Read> =
        Decode.object (fun get ->
            { Shared = get.Optional.Field "sharedRelays" relaysDecoder
              Search = get.Optional.Field "searchRelays" relaysDecoder
              Applications = get.Optional.Field "applications" applicationsDecoder })

    let private read (path: string) : Result<Read, string> =
        try
            File.ReadAllText path
            |> Decode.fromString readDecoder
            // Thoth explains on several lines
            |> Result.mapError (fun error -> path + ": " + error.ReplaceLineEndings(" "))
        with error ->
            Error $"{path}: {error.Message}"

    /// The configuration in `path`, and what went wrong reading it. The first time, `path` is
    /// written with what the shipped file says. A list `path` lacks, or a `path` that cannot be
    /// read (left as it is), is the shipped file's; without either, a list is empty.
    let load (shipped: string) (path: string) : Config * string list =
        let created =
            if File.Exists path || not (File.Exists shipped) then Ok ()
            else
                try
                    Path.GetDirectoryName path |> Option.ofObj |> Option.iter (Directory.CreateDirectory >> ignore)
                    // Its text, not the file: a copy would keep the mode of a read-only install
                    File.WriteAllText(path, File.ReadAllText shipped)
                    Ok ()
                with error ->
                    Error $"{path} could not be written: {error.Message}"
        let own = if File.Exists path then Some (read path) else None
        let defaults = if File.Exists shipped then read shipped else Error $"{shipped} is missing"
        let listOf field =
            match own |> Option.bind (Result.toOption >> Option.bind field) with
            | Some relays -> relays
            | None -> defaults |> Result.toOption |> Option.bind field |> Option.defaultValue []
        let problems =
            [ match created with Error problem -> problem | Ok () -> ()
              match own with Some (Error problem) -> problem | _ -> ()
              match defaults with Error problem when own |> Option.forall Result.isError -> problem | _ -> () ]
        { SharedRelays = listOf _.Shared; SearchRelays = listOf _.Search; Applications = listOf _.Applications }, problems

    // The applications as config.json writes them
    let private encodeApplications (apps: ExternalApp list) : JsonValue =
        apps
        |> List.map (fun app -> Encode.object [ "name", Encode.string app.Name; "uri", Encode.string app.Uri ])
        |> Encode.list

    // A file's fields with `apps` as its "applications", in their place, or last when it had none
    let private withApplications (apps: ExternalApp list) (fields: (string * JsonValue) list) =
        let applications = encodeApplications apps
        if fields |> List.exists (fun (key, _) -> key = "applications") then
            fields |> List.map (fun (key, value) -> key, (if key = "applications" then applications else value))
        else
            fields @ [ "applications", applications ]

    /// Writes the applications in `path`, as its "applications", in one step (a crash while
    /// writing leaves the previous file). The file is read as JSON values, not as a `Config`: the
    /// rest of it stays as written, its keys in their order, with what the decoders would leave
    /// out and the lists it lacks (the shipped file's). A file that is not a JSON object is not
    /// replaced.
    let saveApplications (path: string) (apps: ExternalApp list) : Result<unit, string> =
        try
            let fields =
                if File.Exists path then File.ReadAllText path |> Decode.fromString (Decode.keyValuePairs Decode.value)
                else Ok []
            match fields with
            | Error error ->
                // Thoth explains on several lines
                Error (path + ": " + error.ReplaceLineEndings(" "))
            | Ok fields ->
                Path.GetDirectoryName path |> Option.ofObj |> Option.iter (Directory.CreateDirectory >> ignore)
                let temporary = path + ".tmp"
                File.WriteAllText(temporary, Encode.toString 2 (Encode.object (withApplications apps fields)) + Environment.NewLine)
                File.Move(temporary, path, true)
                Ok ()
        with error ->
            Error (path + ": " + error.Message.ReplaceLineEndings(" "))
