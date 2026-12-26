namespace Nostra

open System
open System.IO
open System.Runtime.InteropServices

module DataDirectory =
    let getDefaultDataDirectory () =
        let appName = "nostra"
        if RuntimeInformation.IsOSPlatform(OSPlatform.Windows) then
            Path.Combine(Environment.GetFolderPath(Environment.SpecialFolder.ApplicationData), appName)
        elif RuntimeInformation.IsOSPlatform(OSPlatform.OSX) then
            Path.Combine(Environment.GetFolderPath(Environment.SpecialFolder.UserProfile), "Library", "Application Support", appName)
        else
            Path.Combine(Environment.GetFolderPath(Environment.SpecialFolder.UserProfile), $".{appName}")

module Utils =
    open System

    let toHex (bytes: byte[]) =
        bytes |> Convert.ToHexString |> (fun s -> s.ToLower())

    let fromHex (str: string) = Convert.FromHexString str

    let (|Base64|_|) (len: int) (str: string) =
        let ishexa c =
            (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f') || (c >= 'A' && c <= 'F')

        match str with
        | s when s.Length = len && s.ToCharArray() |> Array.forall ishexa ->
            Some (fromHex s)
        | _ -> None

    let toUnixTime date =
        date - DateTime.UnixEpoch |> (fun t -> t.TotalSeconds) |> uint32

    let fromUnixTime (unixDateTime : int64) =
        (int64 unixDateTime * TimeSpan.TicksPerSecond + DateTime.UnixEpoch.Ticks |> DateTime)

    let toBE (v : int) =
        v |> BitConverter.GetBytes |> Array.rev

    let fromBE (vs : byte[]) =
        vs |> Array.rev |> BitConverter.ToInt32

[<RequireQualifiedAccess>]
module Option =
    let ofTuple = function
        | true, value -> Some value
        | _ -> None

    let ofChoice = function
        | Choice1Of2 v -> Some v
        | _ -> None

[<RequireQualifiedAccess>]
module List =
    let ungroup lst =
        List.collect (fun (k, vs) -> List.map (fun v -> k, v) vs) lst

    let lift lst =
        if List.contains None lst then
            None
        else
            Some (List.map Option.get lst)

    let addUniques items list =
        items
        |> List.append list
        |> List.distinct

[<RequireQualifiedAccess>]
module Result =
    let requiresOk = function
        | Ok v -> v
        | Error e -> failwith e

    let ofChoice = function
        | Choice1Of2 v -> Ok v
        | Choice2Of2 e -> Error e

[<RequireQualifiedAccess>]
module Regex =
    open System.Text.RegularExpressions
    let matches pattern input =
        let ms = Regex.Matches(input, pattern, RegexOptions.Multiline ||| RegexOptions.Compiled ||| RegexOptions.CultureInvariant)
        ms |> Seq.collect (_.Groups) |> Seq.filter (_.Success) |> Seq.map (fun g -> g.Name, g.Value)

module Monad =
    type Reader<'environment, 'a> = Reader of ('environment -> 'a)

    let injectedWith environment (Reader action) =
        action environment

module ClientContext =
    type Reader<'a> = unit -> 'a
    type AsyncReader<'a> = byte[] -> Async<'a>
    type Writer<'a> = 'a -> unit
    type AsyncWriter<'a> = 'a -> Async<unit>

    type WebSocketMessageKind = Text | Binary | Close

    type WebSocketResult = { Count: int; EndOfMessage: bool; MessageKind: WebSocketMessageKind }

    type IOWebSocket =
        { read: AsyncReader<WebSocketResult>
          write: AsyncWriter<byte[]> }

    type IOLogger =
        { logInfo: Writer<string>
          logWarn: Writer<string>
          logDebug: Writer<string>
          logError: Writer<string> }

    type Context =
        { WebSocket: IOWebSocket
          Logger: IOLogger }
