namespace Nostra.Desktop

open System
open System.IO
open Thoth.Json.Net

/// The notifications file, notifications.json, next to the accounts file: when each account last
/// looked at its notifications, so that the next run counts as new only those that came after.
/// An entry that cannot be read is left out: that account's notifications count as never seen.
module NotificationsStore =

    /// By the account's public key, in hex
    type Saved = Map<string, NotificationsSeen>

    /// The notifications file of the app whose accounts are saved in `accountsFile`
    let pathNextTo (accountsFile: string) =
        Path.Combine(Path.GetDirectoryName accountsFile |> Option.ofObj |> Option.defaultValue "", "notifications.json")

    let private toUnixSeconds (time: DateTime) =
        DateTimeOffset(DateTime.SpecifyKind(time, DateTimeKind.Utc)).ToUnixTimeSeconds()

    let encode (saved: Saved) =
        Encode.object [
            "version", Encode.int 1
            "accounts", Encode.object [
                for KeyValue (account, seen) in saved ->
                    account, Encode.object [
                        "seenAt", Encode.int64 (toUnixSeconds seen.At)
                        "seenIds", seen.Ids |> Seq.map Encode.string |> List.ofSeq |> Encode.list
                    ]
            ]
        ]
        |> Encode.toString 2

    let private seenDecoder : Decoder<NotificationsSeen> =
        Decode.object (fun get ->
            { At = DateTimeOffset.FromUnixTimeSeconds(get.Required.Field "seenAt" Decode.int64).UtcDateTime
              Ids = get.Optional.Field "seenIds" (Decode.list Decode.string) |> Option.defaultValue [] |> Set.ofList })

    // An entry that is not a time seen is read as none, not as an error
    let private savedDecoder : Decoder<Saved> =
        Decode.object (fun get ->
            get.Optional.Field "accounts" (Decode.keyValuePairs (Decode.oneOf [ Decode.map Some seenDecoder; Decode.succeed None ]))
            |> Option.defaultValue []
            |> List.choose (fun (account, seen) -> seen |> Option.map (fun seen -> account.ToLowerInvariant(), seen))
            |> Map.ofList)

    let decode (json: string) : Result<Saved, string> =
        Decode.fromString savedDecoder json

    /// What was saved. A missing file means no account looked at its notifications yet.
    let load (path: string) : Result<Saved, string> =
        if File.Exists path then
            // Thoth explains on several lines
            try File.ReadAllText path |> decode |> Result.mapError _.ReplaceLineEndings(" ")
            with error -> Error error.Message
        else
            Ok Map.empty

    /// Replaces the file, in one step: a crash while writing leaves the previous file in place
    let save (path: string) (saved: Saved) : Result<unit, string> =
        try
            Path.GetDirectoryName path |> Option.ofObj |> Option.iter (Directory.CreateDirectory >> ignore)
            let temporary = path + ".tmp"
            File.WriteAllText(temporary, encode saved)
            File.Move(temporary, path, true)
            Ok ()
        with error ->
            Error error.Message
