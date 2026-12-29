namespace Nostra

open System
open System.Buffers.Text
open System.Net.Http
open System.Net.Http.Headers
open System.Security.Cryptography
open System.Text
open System.Threading.Tasks
open Thoth.Json.Net

/// Blossom (https://github.com/hzrd149/blossom): files ("blobs") kept on HTTP servers, each named
/// by its SHA-256. A user lists the servers they keep theirs on in a replaceable event (BUD-03),
/// and signs an authorization for what they ask a server to do (BUD-11): an upload is
/// authorized by an event made for it, not by an account on the server.
[<RequireQualifiedAccess>]
module Blossom =
    open Utils

    /// What a server says of a blob it keeps (BUD-02)
    type BlobDescriptor = {
        /// Where the blob can be downloaded: an http or https address, with an extension for its type
        Url: string
        /// The blob's SHA-256, in lowercase hex. A server must keep the blob as it came, but some
        /// change pictures (to take their metadata out): the hash is then the changed blob's.
        Sha256: string
        Size: int64 option
        /// Its MIME type
        Type: string option
        Uploaded: DateTime option
        /// The NIP-94 tags the server gives it (BUD-08: "m", "x", "dim", "blurhash"...)
        Nip94: Tag list
    }

    /// What an authorization allows: the "t" tag of BUD-11
    [<RequireQualifiedAccess>]
    type Verb =
        | Get
        | Upload
        | List
        | Delete
        | Media

    module Verb =
        let toString = function
            | Verb.Get -> "get"
            | Verb.Upload -> "upload"
            | Verb.List -> "list"
            | Verb.Delete -> "delete"
            | Verb.Media -> "media"

    /// Why a server did not take a blob
    type UploadError =
        /// It answered with this status, and maybe why (its X-Reason header, or a short text)
        | Refused of status: int * reason: string option
        /// It could not be reached, or did not answer in time
        | Unreachable of string
        /// It said it took the blob, but its answer was not a blob descriptor
        | UnexpectedAnswer of string

    module UploadError =
        /// What went wrong, as a sentence's end: "the server " + describe error
        let describe = function
            | Refused (status, Some reason) -> $"refused it ({status}): {reason}"
            | Refused (401, None) -> "refused it (401): it did not accept the authorization"
            | Refused (402, None) -> "refused it (402): it asks for payment"
            | Refused (413, None) -> "refused it (413): the file is too large"
            | Refused (415, None) -> "refused it (415): it does not take files of this type"
            | Refused (status, None) -> $"refused it ({status})"
            | Unreachable reason -> $"could not be reached: {reason}"
            | UnexpectedAnswer reason -> $"answered with something unexpected: {reason}"

    // Servers

    /// A server's address as it is kept, from what a user typed: http or https, its host in
    /// lowercase, its path if it has one, without the slash at its end. A host alone
    /// ("cdn.satellite.earth") is taken as an https address.
    let parseServer (text: string) : Uri option =
        let text = text.Trim()
        let withScheme = if text.Contains "://" then text else "https://" + text
        match Uri.TryCreate(withScheme, UriKind.Absolute) with
        | true, NonNull uri when
            (uri.Scheme = Uri.UriSchemeHttps || uri.Scheme = Uri.UriSchemeHttp)
            && uri.Host <> "" && uri.UserInfo = "" && uri.Query = "" && uri.Fragment = "" ->
            Some (Uri (uri.GetLeftPart(UriPartial.Path).TrimEnd '/'))
        | _ -> None

    /// A server's address as text, without the slash at its end: "https://cdn.satellite.earth"
    let serverText (server: Uri) =
        server.GetLeftPart(UriPartial.Path).TrimEnd '/'

    /// The address of one of a server's endpoints, under its path: `endpoint server "upload"`
    let endpoint (server: Uri) (path: string) =
        Uri $"{serverText server}/{path}"

    // The server a "server" tag names, if it names one
    let private serverOf (tag: Tag) =
        match tag with
        | Tag ("server", url :: _) -> parseServer url
        | _ -> None

    /// The servers the tags of a user's server list name (BUD-03, kind 10063), in their order: the
    /// one they trust most first. What is not an http or https address is left out, and so are repeats.
    let servers (tags: Tag list) : Uri list =
        tags |> List.choose serverOf |> List.distinct

    /// The servers of a user's server list, as `servers` reads them
    let serversOf (event: Event) : Uri list = servers event.Tags

    /// The tags of a server list with these servers, in this order: they take the place of its
    /// "server" tags, where the first one was (at the end, in a list without one). A server it
    /// had keeps its tag as written; its other tags stay as they were, and so do "server" tags
    /// that name no server.
    let withServers (servers: Uri list) (tags: Tag list) : Tag list =
        let names = serverOf >> Option.isSome
        let serverTags =
            servers
            |> List.distinct
            |> List.map (fun server ->
                tags
                |> List.tryFind (fun tag -> serverOf tag = Some server)
                |> Option.defaultValue (Tag ("server", [ serverText server ])))
        match tags |> List.tryFindIndex names with
        | None -> tags @ serverTags
        | Some first ->
            let before, after = List.splitAt first tags
            before @ serverTags @ (after |> List.filter (names >> not))

    /// A user's server list (BUD-03), the server they trust most first. Its kind is replaceable:
    /// the list a user publishes replaces the one they published before.
    let createServerListEvent (servers: Uri list) : Event.UnsignedEvent =
        Event.create Kind.BlossomServerList (withServers servers []) ""

    // Authorization

    /// A blob's name: its SHA-256, in lowercase hex
    let hashOf (blob: byte[]) =
        blob |> SHA256.HashData |> toHex

    /// An authorization (BUD-11) to do what `verb` says, explained by `description` (a person may
    /// read it), until `expiration`. With `hashes`, for those blobs only: uploads and deletions
    /// must name theirs. With `servers`, on those servers only (they are named by their host).
    let createAuthorization (verb: Verb) (description: string) (hashes: string list) (servers: Uri list) (expiration: DateTime) : Event.UnsignedEvent =
        let tags = [
            Tag ("t", [ Verb.toString verb ])
            Tag ("expiration", [ string (toUnixTime expiration) ])
            yield! hashes |> List.map (fun hash -> Tag ("x", [ hash.ToLowerInvariant() ]))
            yield! servers |> List.map (fun server -> Tag ("server", [ server.Host ]))
        ]
        Event.create Kind.BlossomAuthorization tags description

    /// The value of the Authorization header that carries a signed authorization: the scheme
    /// "Nostr" and the event's JSON in base64url, without padding (BUD-11)
    let authorizationHeader (authorization: Event) =
        let token = authorization |> Event.serialize |> Encoding.UTF8.GetBytes |> Base64Url.EncodeToString
        AuthenticationHeaderValue("Nostr", token)

    /// How long an upload's authorization lasts: an upload over a slow connection may take a while
    let uploadAuthorizationLifetime = TimeSpan.FromHours 1.0

    // Blob descriptors

    module Decode =
        // What cannot be read as `decoder` wants counts as missing
        let private orNone (decoder: Decoder<'value>) : Decoder<'value option> =
            Decode.oneOf [ Decode.map Some decoder; Decode.succeed None ]

        let private optional name decoder (get: Decode.IGetters) =
            get.Optional.Field name (orNone decoder) |> Option.flatten

        // A number, which some servers write as text
        let private number : Decoder<int64> =
            Decode.oneOf [
                Decode.int64
                Decode.string |> Decode.andThen (fun text ->
                    match Int64.TryParse text with
                    | true, n -> Decode.succeed n
                    | _ -> Decode.fail $"{text} is not a number")
            ]

        // Tags as BUD-08 gives them, an array of arrays, or as an object of texts
        let private nip94 : Decoder<Tag list> =
            Decode.oneOf [
                Decode.list (orNone Tag.Decode.tag) |> Decode.map (List.choose id)
                Decode.keyValuePairs Decode.string |> Decode.map (List.map (fun (key, value) -> Tag (key, [ value ])))
            ]

        let blobDescriptor : Decoder<BlobDescriptor> =
            Decode.object (fun get ->
                { Url = get.Required.Field "url" Decode.string
                  Sha256 = get.Required.Field "sha256" (Decode.string |> Decode.map _.ToLowerInvariant())
                  Size = get |> optional "size" number
                  Type = get |> optional "type" Decode.string |> Option.filter (fun text -> text <> "")
                  Uploaded = get |> optional "uploaded" number |> Option.map fromUnixTime
                  Nip94 = get |> optional "nip94" nip94 |> Option.defaultValue [] })

    /// Reads what a server answers about a blob. Its address must be an http or https one.
    let parseBlobDescriptor (json: string) : Result<BlobDescriptor, string> =
        Decode.fromString Decode.blobDescriptor json
        |> Result.bind (fun descriptor ->
            match Uri.TryCreate(descriptor.Url, UriKind.Absolute) with
            | true, NonNull uri when uri.Scheme = Uri.UriSchemeHttps || uri.Scheme = Uri.UriSchemeHttp -> Ok descriptor
            | _ -> Error $"the blob's address ({descriptor.Url}) is not an http or https one")

    /// The "imeta" tag (NIP-92) a note gives a blob it links to: its address, type, hash and size,
    /// then what the server said of it (BUD-08: "dim", "blurhash", "thumb"...), each as "key value"
    let imetaTag (descriptor: BlobDescriptor) =
        let own = [
            "url", Some descriptor.Url
            "m", descriptor.Type
            "x", Some descriptor.Sha256
            "size", descriptor.Size |> Option.map string ]
        let ownKeys = own |> List.map fst
        let fromServer =
            descriptor.Nip94
            |> List.choose (function
                | Tag (key, value :: _) when not (List.contains key ownKeys) && value <> "" -> Some (key, value)
                | _ -> None)
        let fields = [
            for key, value in own do
                match value with
                | Some value -> yield $"{key} {value}"
                | None -> ()
            for key, value in fromServer do
                yield $"{key} {value}" ]
        Tag ("imeta", fields)

    // Uploads

    // Why a server refused: its X-Reason header, or else the short text it answered with
    let private reasonOf (response: HttpResponseMessage) (body: string) =
        let header =
            match response.Headers.TryGetValues "X-Reason" with
            | true, NonNull values -> values |> Seq.tryHead |> Option.map _.Trim() |> Option.filter (fun text -> text <> "")
            | _ -> None
        let isText =
            response.Content.Headers.ContentType
            |> Option.ofObj
            |> Option.exists (fun contentType -> contentType.MediaType = "text/plain")
        match header with
        | Some reason -> Some reason
        | None when isText && body.Trim() <> "" && body.Length <= 300 -> Some (body.Trim())
        | None -> None

    /// Uploads a blob to a server (BUD-02's PUT /upload), with an authorization signed with
    /// `secret` for that blob only. `contentType` is its MIME type ("image/png"). The server
    /// answers with where the blob can be downloaded.
    let upload (client: HttpClient) (secret: SecretKey) (contentType: string) (blob: byte[]) (server: Uri) = async {
        let hash = hashOf blob
        let authorization =
            createAuthorization Verb.Upload "Upload Blob" [ hash ] [] (DateTime.UtcNow + uploadAuthorizationLifetime)
            |> Event.sign secret
        use request = new HttpRequestMessage(HttpMethod.Put, endpoint server "upload")
        request.Headers.Authorization <- authorizationHeader authorization
        request.Headers.Add("X-SHA-256", hash)
        let content = new ByteArrayContent(blob)
        content.Headers.ContentType <-
            match MediaTypeHeaderValue.TryParse contentType with
            | true, NonNull mediaType -> mediaType
            | _ -> MediaTypeHeaderValue "application/octet-stream"
        request.Content <- content
        let! cancellation = Async.CancellationToken
        // In a task, a failed request throws its own exception: through Async.AwaitTask it comes
        // as an AggregateException, and a timeout cancels the whole computation
        let send = task {
            try
                use! response = client.SendAsync(request, cancellation)
                let! body = response.Content.ReadAsStringAsync(cancellation)
                if response.IsSuccessStatusCode then
                    return parseBlobDescriptor body |> Result.mapError UnexpectedAnswer
                else
                    return Error (Refused (int response.StatusCode, reasonOf response body))
            with
            | :? TaskCanceledException when not cancellation.IsCancellationRequested ->
                return Error (Unreachable "it did not answer in time")
            | :? HttpRequestException as ex ->
                return Error (Unreachable (ex.GetBaseException().Message))
        }
        return! Async.AwaitTask send
    }

    /// Uploads a blob to the first of `servers` that takes it, trying them in their order: the
    /// server and what it answered. If none takes it, what each answered, in the same order.
    let uploadToFirst (client: HttpClient) (secret: SecretKey) (contentType: string) (blob: byte[]) (servers: Uri list) =
        let rec tryFrom failures servers = async {
            match servers with
            | [] -> return Error (List.rev failures)
            | server :: rest ->
                match! upload client secret contentType blob server with
                | Ok descriptor -> return Ok (server, descriptor)
                | Error error -> return! tryFrom ((server, error) :: failures) rest
        }
        tryFrom [] servers
