namespace Nostra.Desktop

open System
open System.IO
open Thoth.Json.Net

/// The messages file, messages.json, next to the accounts file: what each account read of its
/// private messages (`MessagesRead`), so that the next run counts as unread only what came after.
/// It holds no message: they are in their gift wraps, in Ndk's store. An entry that cannot be
/// read is left out: that account's messages count as read until the app opens them again.
module MessagesStore =

    /// By the account's public key, in hex
    type Saved = Map<string, MessagesRead>

    /// The messages file of the app whose accounts are saved in `accountsFile`
    let pathNextTo (accountsFile: string) =
        Path.Combine(Path.GetDirectoryName accountsFile |> Option.ofObj |> Option.defaultValue "", "messages.json")

    let private toUnixSeconds (time: DateTime) =
        DateTimeOffset(DateTime.SpecifyKind(time, DateTimeKind.Utc)).ToUnixTimeSeconds()

    let private ofUnixSeconds (seconds: int64) =
        DateTimeOffset.FromUnixTimeSeconds(seconds).UtcDateTime

    let encode (saved: Saved) =
        Encode.object [
            "version", Encode.int 1
            "accounts", Encode.object [
                for KeyValue (account, read) in saved ->
                    account, Encode.object [
                        "since", Encode.int64 (toUnixSeconds read.Since)
                        "rooms", Encode.object [
                            for KeyValue (room, at) in read.Rooms -> room, Encode.int64 (toUnixSeconds at)
                        ]
                    ]
            ]
        ]
        |> Encode.toString 2

    let private readDecoder : Decoder<MessagesRead> =
        Decode.object (fun get ->
            { Since = get.Required.Field "since" Decode.int64 |> ofUnixSeconds
              Rooms =
                get.Optional.Field "rooms" (Decode.keyValuePairs Decode.int64)
                |> Option.defaultValue []
                |> List.map (fun (room, at) -> room, ofUnixSeconds at)
                |> Map.ofList })

    // An entry that is not what an account read is read as none, not as an error
    let private savedDecoder : Decoder<Saved> =
        Decode.object (fun get ->
            get.Optional.Field "accounts" (Decode.keyValuePairs (Decode.oneOf [ Decode.map Some readDecoder; Decode.succeed None ]))
            |> Option.defaultValue []
            |> List.choose (fun (account, read) -> read |> Option.map (fun read -> account.ToLowerInvariant(), read))
            |> Map.ofList)

    let decode (json: string) : Result<Saved, string> =
        Decode.fromString savedDecoder json

    /// What was saved. A missing file means no account opened its messages yet.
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
