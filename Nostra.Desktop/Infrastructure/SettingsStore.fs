namespace Nostra.Desktop

open System.IO
open Thoth.Json.Net

/// The settings file, settings.json, next to the accounts file: what Settings > Content chose for
/// each kind of picture, the proof of work of each account's events and whether they name the app,
/// the amounts a zap offers (App settings > Zaps) and the tag feed each account's Home shows. A
/// setting the file does not have, or has a value the app does not know for, keeps its default.
module SettingsStore =

    type Saved = {
        Pictures: PictureSettings
        /// The bits of proof of work (NIP-13) of each account's events, by the hex of its public
        /// key (see `ProofOfWork`)
        ProofOfWork: Map<string, int>
        /// The accounts whose events do not say they were published with the app (NIP-89's
        /// "client" tag), by the hex of their public key (see `ClientTagChoice`)
        WithoutClientTag: Set<string>
        /// The amounts, in sats, a note's zap button offers (see `ZapAmounts`)
        ZapAmounts: int64 list
        /// The tag feed each account's Home shows, by the hex of its public key: the "d" tag of its
        /// set (see Tag feeds). An account left out shows the accounts it follows.
        HomeFeeds: Map<string, string>
    }

    let defaults = { Pictures = PictureSettings.defaults; ProofOfWork = Map.empty; WithoutClientTag = Set.empty; ZapAmounts = ZapAmounts.defaults; HomeFeeds = Map.empty }

    /// The settings file of the app whose accounts are saved in `accountsFile`
    let pathNextTo (accountsFile: string) =
        Path.Combine(Path.GetDirectoryName accountsFile |> Option.ofObj |> Option.defaultValue "", "settings.json")

    let private kindName = function
        | ProfilePictures -> "profilePictures"
        | NotePictures -> "notePictures"
        | LinkPreviewPictures -> "linkPreviewPictures"
        | FullSizePictures -> "fullSizePictures"

    let private choices = [ DoNotDisplay; Display; DisplayAndCache ]

    let private choiceName = function
        | DoNotDisplay -> "doNotDisplay"
        | Display -> "display"
        | DisplayAndCache -> "displayAndCache"

    let encode (saved: Saved) =
        Encode.object [
            "version", Encode.int 1
            "pictures", Encode.object [
                for kind in PictureSettings.kinds ->
                    kindName kind, Encode.string (choiceName (PictureSettings.choiceOf kind saved.Pictures))
            ]
            "proofOfWork", Encode.object [
                for KeyValue (account, bits) in saved.ProofOfWork -> account, Encode.int bits
            ]
            // Whether each account's events name the app; left out when they do
            "clientTag", Encode.object [
                for account in saved.WithoutClientTag -> account, Encode.bool false
            ]
            "zapAmounts", Encode.list [ for sats in saved.ZapAmounts -> Encode.int64 sats ]
            "homeFeeds", Encode.object [
                for KeyValue (account, identifier) in saved.HomeFeeds -> account, Encode.string identifier
            ]
        ]
        |> Encode.toString 2

    // A value that is not a known choice is read as none, not as an error
    let private choiceDecoder : Decoder<PictureChoice option> =
        Decode.oneOf [
            Decode.string |> Decode.map (fun name -> choices |> List.tryFind (fun choice -> choiceName choice = name))
            Decode.succeed None
        ]

    let private picturesDecoder : Decoder<PictureSettings> =
        Decode.object (fun get ->
            PictureSettings.kinds
            |> List.fold (fun settings kind ->
                match get.Optional.Field (kindName kind) choiceDecoder |> Option.flatten with
                | Some choice -> PictureSettings.withChoice kind choice settings
                | None -> settings) PictureSettings.defaults)

    // An entry that is not a number of bits is left out: that account's events get none
    let private proofOfWorkDecoder : Decoder<Map<string, int>> =
        Decode.oneOf [
            Decode.keyValuePairs (Decode.oneOf [ Decode.int |> Decode.map Some; Decode.succeed None ])
            |> Decode.map (fun entries ->
                entries
                |> List.choose (fun (account, bits) ->
                    match bits |> Option.map ProofOfWork.clamp with
                    | Some bits when bits > 0 -> Some (account, bits)
                    | _ -> None)
                |> Map.ofList)
            Decode.succeed Map.empty
        ]

    // The accounts whose entry is false. Any other value leaves the account's events naming the app.
    let private withoutClientTagDecoder : Decoder<Set<string>> =
        Decode.oneOf [
            Decode.keyValuePairs (Decode.oneOf [ Decode.bool |> Decode.map Some; Decode.succeed None ])
            |> Decode.map (List.choose (function account, Some false -> Some account | _ -> None) >> Set.ofList)
            Decode.succeed Set.empty
        ]

    // Amounts that are not numbers of sats are left out, and without any the defaults are offered
    let private zapAmountsDecoder : Decoder<int64 list> =
        Decode.oneOf [
            Decode.list (Decode.oneOf [ Decode.int64 |> Decode.map Some; Decode.succeed None ])
            |> Decode.map (List.choose id >> ZapAmounts.normalize)
            Decode.succeed ZapAmounts.defaults
        ]

    // An entry that is not a text is left out: that account's Home shows the accounts it follows
    let private homeFeedsDecoder : Decoder<Map<string, string>> =
        Decode.oneOf [
            Decode.keyValuePairs (Decode.oneOf [ Decode.string |> Decode.map Some; Decode.succeed None ])
            |> Decode.map (List.choose (function account, Some identifier -> Some (account, identifier) | _ -> None) >> Map.ofList)
            Decode.succeed Map.empty
        ]

    let private savedDecoder : Decoder<Saved> =
        Decode.object (fun get ->
            { Pictures = get.Optional.Field "pictures" picturesDecoder |> Option.defaultValue PictureSettings.defaults
              ProofOfWork = get.Optional.Field "proofOfWork" proofOfWorkDecoder |> Option.defaultValue Map.empty
              WithoutClientTag = get.Optional.Field "clientTag" withoutClientTagDecoder |> Option.defaultValue Set.empty
              ZapAmounts = get.Optional.Field "zapAmounts" zapAmountsDecoder |> Option.defaultValue ZapAmounts.defaults
              HomeFeeds = get.Optional.Field "homeFeeds" homeFeedsDecoder |> Option.defaultValue Map.empty })

    let decode (json: string) : Result<Saved, string> =
        Decode.fromString savedDecoder json

    /// The saved settings. A missing file means nothing was changed yet: the defaults.
    let load (path: string) : Result<Saved, string> =
        if File.Exists path then
            // Thoth explains on several lines
            try File.ReadAllText path |> decode |> Result.mapError _.ReplaceLineEndings(" ")
            with error -> Error error.Message
        else
            Ok defaults

    /// Replaces the file with the settings, in one step: a crash while writing leaves the
    /// previous file in place
    let save (path: string) (saved: Saved) : Result<unit, string> =
        try
            Path.GetDirectoryName path |> Option.ofObj |> Option.iter (Directory.CreateDirectory >> ignore)
            let temporary = path + ".tmp"
            File.WriteAllText(temporary, encode saved)
            File.Move(temporary, path, true)
            Ok ()
        with error ->
            Error error.Message
