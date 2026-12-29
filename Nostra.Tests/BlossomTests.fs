module BlossomTests

open System
open System.Buffers.Text
open System.IO
open System.Net
open System.Net.Http
open System.Net.Sockets
open System.Text
open Xunit
open FsUnit.Xunit
open Nostra
open Thoth.Json.Net

let private secret = SecretKey.createNewRandom ()

// What a picture's bytes could be: a PNG's header, then anything
let private blob = Array.append [| 0x89uy; 0x50uy; 0x4Euy; 0x47uy; 0x0Duy; 0x0Auy; 0x1Auy; 0x0Auy |] (Encoding.UTF8.GetBytes "pixels")

let private client = new HttpClient(Timeout = TimeSpan.FromSeconds 10.0)

/// A request a fake server received
type private Request = {
    Method: string
    Path: string
    Headers: Map<string, string>
    ContentType: string
    Body: byte[]
}

/// What a fake server answers
type private Answer = {
    Status: int
    /// Its X-Reason header
    Reason: string option
    ContentType: string
    Body: string
}

/// A Blossom server on localhost, at `Url`, that answers every request with what `answer` says
/// and keeps the requests
type private FakeServer =
    { Url: Uri
      Requests: ResizeArray<Request>
      Listener: HttpListener }
    interface IDisposable with
        member server.Dispose() = server.Listener.Stop()

let private freePort () =
    let listener = new TcpListener(IPAddress.Loopback, 0)
    listener.Start()
    let port = (listener.LocalEndpoint :?> IPEndPoint).Port
    listener.Stop()
    port

let private startServer (path: string) (answer: Uri -> Request -> Answer) =
    let port = freePort ()
    let url = Uri $"http://127.0.0.1:{port}{path}"
    let listener = new HttpListener()
    listener.Prefixes.Add $"http://127.0.0.1:{port}/"
    listener.Start()
    let requests = ResizeArray()
    let rec serve () = async {
        let! context = listener.GetContextAsync() |> Async.AwaitTask
        use body = new MemoryStream()
        do! context.Request.InputStream.CopyToAsync body |> Async.AwaitTask
        let headers = context.Request.Headers
        let request = {
            Method = context.Request.HttpMethod
            Path = (nonNull context.Request.Url).AbsolutePath
            Headers = headers.AllKeys |> Seq.choose Option.ofObj |> Seq.map (fun key -> key, string headers[key]) |> Map.ofSeq
            ContentType = string context.Request.ContentType
            Body = body.ToArray() }
        lock requests (fun () -> requests.Add request)
        let answer = answer url request
        let response = context.Response
        response.StatusCode <- answer.Status
        response.ContentType <- answer.ContentType
        answer.Reason |> Option.iter (fun reason -> response.Headers.Add("X-Reason", reason))
        let bytes = Encoding.UTF8.GetBytes answer.Body
        response.ContentLength64 <- int64 bytes.Length
        do! response.OutputStream.WriteAsync(bytes, 0, bytes.Length) |> Async.AwaitTask
        response.Close()
        return! serve ()
    }
    // Stopping the listener ends the loop with an exception
    Async.Start (async { try do! serve () with _ -> () })
    { Url = url; Requests = requests; Listener = listener }

// A server that takes every blob, as BUD-02 says
let private descriptorFor (server: Uri) (request: Request) =
    let hash = Blossom.hashOf request.Body
    { Status = 201
      Reason = None
      ContentType = "application/json"
      Body = $"""{{"url":"{Blossom.serverText server}/{hash}.png","sha256":"{hash}","size":{request.Body.Length},"type":"{request.ContentType}","uploaded":1725105921}}""" }

let private answering status reason contentType body (_: Uri) (_: Request) =
    { Status = status; Reason = reason; ContentType = contentType; Body = body }

// An address nothing listens at
let private unreachable () = Uri $"http://127.0.0.1:{freePort ()}"

// The authorization a request carried
let private authorizationOf (request: Request) =
    let header = request.Headers["Authorization"]
    header |> should startWith "Nostr "
    let json = Base64Url.DecodeFromChars((header.Substring "Nostr ".Length).AsSpan()) |> Encoding.UTF8.GetString
    match Decode.fromString Event.Decode.event json with
    | Ok event -> event
    | Error error -> failwith error

let private server = Blossom.parseServer >> Option.get

type ``Blossom servers (BUD-03)``() =

    [<Fact>]
    let ``Reads what a user typed as a server's address`` () =
        Blossom.parseServer "nosto.re" |> should equal (Some (Uri "https://nosto.re"))
        Blossom.parseServer "  https://Blossom.Primal.NET/ " |> Option.map Blossom.serverText |> should equal (Some "https://blossom.primal.net")
        Blossom.parseServer "http://localhost:3000/media/" |> Option.map Blossom.serverText |> should equal (Some "http://localhost:3000/media")
        Blossom.parseServer "wss://relay.damus.io" |> should equal (None: Uri option)
        Blossom.parseServer "https://cdn.example.com/?token=1" |> should equal (None: Uri option)
        Blossom.parseServer "" |> should equal (None: Uri option)

    [<Fact>]
    let ``An endpoint is under the server's path`` () =
        Blossom.endpoint (server "https://cdn.example.com") "upload" |> should equal (Uri "https://cdn.example.com/upload")
        Blossom.endpoint (server "https://example.com/blossom/") "upload" |> should equal (Uri "https://example.com/blossom/upload")

    [<Fact>]
    let ``A server list keeps the order its owner gave`` () =
        let servers = [ server "https://cdn.self.hosted"; server "https://cdn.satellite.earth/"; server "nostr.download" ]
        let event = Blossom.createServerListEvent servers |> Event.sign secret
        event.Kind |> should equal Kind.BlossomServerList
        Event.isReplaceable event |> should be True
        event.Content |> should equal ""
        event.Tags |> should equal [
            Tag ("server", [ "https://cdn.self.hosted" ])
            Tag ("server", [ "https://cdn.satellite.earth" ])
            Tag ("server", [ "https://nostr.download" ]) ]
        Blossom.serversOf event |> should equal servers

    [<Fact>]
    let ``Reading a server list leaves out what is not a server`` () =
        let event =
            Event.create Kind.BlossomServerList [
                Tag ("server", [ "https://cdn.self.hosted" ])
                Tag ("r", [ "https://cdn.other.host" ])
                Tag ("server", [ "wss://relay.damus.io" ])
                Tag ("server", [])
                Tag ("server", [ "https://cdn.self.hosted/" ])
                Tag ("server", [ "https://cdn.satellite.earth" ]) ] ""
            |> Event.sign secret
        Blossom.serversOf event |> should equal [ server "https://cdn.self.hosted"; server "https://cdn.satellite.earth" ]

    [<Fact>]
    let ``Changing a server list keeps its other tags where they were`` () =
        let tags = [
            Tag ("alt", [ "Blossom servers" ])
            Tag ("server", [ "https://cdn.self.hosted/" ])
            Tag ("server", [ "wss://relay.damus.io" ])
            Tag ("server", [ "https://cdn.satellite.earth" ])
            Tag ("client", [ "other" ]) ]
        // The default changed, and a server added: the servers it had keep their tags as written
        Blossom.withServers [ server "https://cdn.satellite.earth"; server "https://cdn.self.hosted"; server "nostr.download" ] tags
        |> should equal [
            Tag ("alt", [ "Blossom servers" ])
            Tag ("server", [ "https://cdn.satellite.earth" ])
            Tag ("server", [ "https://cdn.self.hosted/" ])
            Tag ("server", [ "https://nostr.download" ])
            Tag ("server", [ "wss://relay.damus.io" ])
            Tag ("client", [ "other" ]) ]
        // Each server once, and no server left
        Blossom.withServers [ server "https://cdn.self.hosted"; server "https://cdn.self.hosted/" ] tags
        |> Blossom.servers |> should equal [ server "https://cdn.self.hosted" ]
        Blossom.withServers [] tags
        |> should equal [ Tag ("alt", [ "Blossom servers" ]); Tag ("server", [ "wss://relay.damus.io" ]); Tag ("client", [ "other" ]) ]
        // A list without servers gets them at its end
        Blossom.withServers [ server "nostr.download" ] [ Tag ("alt", [ "x" ]) ]
        |> should equal [ Tag ("alt", [ "x" ]); Tag ("server", [ "https://nostr.download" ]) ]

type ``Blossom authorizations (BUD-11)``() =

    [<Fact>]
    let ``An upload's authorization names the blob and when it expires`` () =
        let expiration = DateTime(2030, 1, 1, 0, 0, 0, DateTimeKind.Utc)
        let hash = "B1674191A88EC5CDD733E4240A81803105DC412D6C6708D53AB94FC248F4F553"
        let authorization =
            Blossom.createAuthorization Blossom.Verb.Upload "Upload Blob" [ hash ] [ server "https://CDN.example.com/blossom" ] expiration
        authorization.Kind |> should equal Kind.BlossomAuthorization
        authorization.Content |> should equal "Upload Blob"
        authorization.Tags |> should equal [
            Tag ("t", [ "upload" ])
            Tag ("expiration", [ "1893456000" ])
            Tag ("x", [ hash.ToLowerInvariant() ])
            Tag ("server", [ "cdn.example.com" ]) ]

    [<Fact>]
    let ``The header carries the signed authorization in base64url, without padding`` () =
        let authorization =
            Blossom.createAuthorization Blossom.Verb.Delete "Delete old blobs" [ Blossom.hashOf blob ] [] (DateTime.UtcNow.AddMinutes 5.0)
            |> Event.sign secret
        let header = Blossom.authorizationHeader authorization
        header.Scheme |> should equal "Nostr"
        let token = nonNull header.Parameter
        token.IndexOfAny [| '+'; '/'; '=' |] |> should equal -1
        let json = Base64Url.DecodeFromChars(token.AsSpan()) |> Encoding.UTF8.GetString
        let decoded = Decode.fromString Event.Decode.event json |> Result.requiresOk
        Event.verify decoded |> should be True
        Event.serialize decoded |> should equal (Event.serialize authorization)

type ``Blob descriptors (BUD-02)``() =

    // The example of BUD-02
    [<Fact>]
    let ``Reads a blob descriptor`` () =
        let descriptor =
            Blossom.parseBlobDescriptor """{"url":"https://cdn.example.com/b1674191a88ec5cdd733e4240a81803105dc412d6c6708d53ab94fc248f4f553.pdf","sha256":"b1674191a88ec5cdd733e4240a81803105dc412d6c6708d53ab94fc248f4f553","size":184292,"type":"application/pdf","uploaded":1725105921}"""
            |> Result.requiresOk
        let expected : Blossom.BlobDescriptor = {
            Url = "https://cdn.example.com/b1674191a88ec5cdd733e4240a81803105dc412d6c6708d53ab94fc248f4f553.pdf"
            Sha256 = "b1674191a88ec5cdd733e4240a81803105dc412d6c6708d53ab94fc248f4f553"
            Size = Some 184292L
            Type = Some "application/pdf"
            Uploaded = Some (DateTime(2024, 8, 31, 12, 5, 21))
            Nip94 = [] }
        descriptor |> should equal expected

    [<Fact>]
    let ``Reads what servers add or write their own way`` () =
        let descriptor =
            Blossom.parseBlobDescriptor """{"url":"https://cdn.example.com/abc.png","sha256":"ABC","size":"1024","type":"","magnet":"magnet:?xt=urn:btih:abc","nip94":[["m","image/png"],["dim","800x600"],["blurhash","LEHV6nWB2yk8"]]}"""
            |> Result.requiresOk
        descriptor.Sha256 |> should equal "abc"
        descriptor.Size |> should equal (Some 1024L)
        descriptor.Type |> should equal (None: string option)
        descriptor.Uploaded |> should equal (None: DateTime option)
        descriptor.Nip94 |> should equal [ Tag ("m", [ "image/png" ]); Tag ("dim", [ "800x600" ]); Tag ("blurhash", [ "LEHV6nWB2yk8" ]) ]

    [<Fact>]
    let ``A note describes a blob it links to with an imeta tag (NIP-92)`` () =
        let descriptor =
            Blossom.parseBlobDescriptor """{"url":"https://cdn.example.com/abc.png","sha256":"abc","size":1024,"type":"image/png","nip94":[["url","https://cdn.example.com/abc.png"],["m","image/png"],["dim","800x600"],["blurhash","LEHV6nWB2yk8"],["ox","def"]]}"""
            |> Result.requiresOk
        Blossom.imetaTag descriptor |> should equal (
            Tag ("imeta", [ "url https://cdn.example.com/abc.png"; "m image/png"; "x abc"; "size 1024"; "dim 800x600"; "blurhash LEHV6nWB2yk8"; "ox def" ]))
        Blossom.imetaTag { descriptor with Type = None; Size = None; Nip94 = [] }
        |> should equal (Tag ("imeta", [ "url https://cdn.example.com/abc.png"; "x abc" ]))

    [<Fact>]
    let ``A descriptor without a blob's address is not one`` () =
        Blossom.parseBlobDescriptor """{"sha256":"abc","size":3}""" |> Result.isError |> should be True
        Blossom.parseBlobDescriptor """{"url":"ftp://cdn.example.com/abc","sha256":"abc"}""" |> Result.isError |> should be True
        Blossom.parseBlobDescriptor "<html>Uploaded!</html>" |> Result.isError |> should be True

type ``Blossom uploads``() =

    [<Fact>]
    let ``Uploads a blob with an authorization for it alone`` () =
        use fake = startServer "" descriptorFor
        let result = Blossom.upload client secret "image/png" blob fake.Url |> Async.RunSynchronously
        let hash = Blossom.hashOf blob
        let request = fake.Requests |> Seq.exactlyOne
        request.Method |> should equal "PUT"
        request.Path |> should equal "/upload"
        request.Headers["X-SHA-256"] |> should equal hash
        request.ContentType |> should equal "image/png"
        request.Body |> should equal blob
        let authorization = authorizationOf request
        Event.verify authorization |> should be True
        authorization.PubKey |> AuthorId.toHex |> should equal (SecretKey.getPubKey secret |> AuthorId.toHex)
        authorization.Kind |> should equal Kind.BlossomAuthorization
        authorization.Tags |> Tag.findByKey "t" |> should equal [ "upload" ]
        authorization.Tags |> Tag.findByKey "x" |> should equal [ hash ]
        Event.isExpired authorization DateTime.UtcNow |> should be False
        match result with
        | Ok descriptor ->
            descriptor.Sha256 |> should equal hash
            descriptor.Url |> should equal $"{Blossom.serverText fake.Url}/{hash}.png"
        | Error error -> failwith $"the server {Blossom.UploadError.describe error}"

    [<Fact>]
    let ``Uploads under the server's path`` () =
        use fake = startServer "/blossom" descriptorFor
        Blossom.upload client secret "image/png" blob fake.Url |> Async.RunSynchronously |> Result.isOk |> should be True
        (fake.Requests |> Seq.exactlyOne).Path |> should equal "/blossom/upload"

    [<Fact>]
    let ``Tries the next server when one does not take the blob`` () =
        use refusing = startServer "" (answering 401 (Some "pubkey not on the allow list") "text/plain" "")
        use accepting = startServer "" descriptorFor
        let result =
            Blossom.uploadToFirst client secret "image/png" blob [ unreachable (); refusing.Url; accepting.Url ]
            |> Async.RunSynchronously
        match result with
        | Ok (used, descriptor) ->
            used |> should equal accepting.Url
            descriptor.Sha256 |> should equal (Blossom.hashOf blob)
        | Error failures -> failwith $"{failures}"
        refusing.Requests.Count |> should equal 1

    [<Fact>]
    let ``Says what each server answered when none takes the blob`` () =
        let nobody = unreachable ()
        use refusing = startServer "" (answering 401 (Some "pubkey not on the allow list") "text/plain" "")
        use tooLarge = startServer "" (answering 413 None "text/plain" "File too large. Max allowed size is 100MB.")
        use broken = startServer "" (answering 500 None "text/html" "<html><body>Internal Server Error</body></html>")
        let result =
            Blossom.uploadToFirst client secret "image/png" blob [ nobody; refusing.Url; tooLarge.Url; broken.Url ]
            |> Async.RunSynchronously
        match result with
        | Error [ first, Blossom.Unreachable _; second, secondError; third, thirdError; fourth, fourthError ] ->
            first |> should equal nobody
            (second, secondError) |> should equal (refusing.Url, Blossom.Refused (401, Some "pubkey not on the allow list"))
            (third, thirdError) |> should equal (tooLarge.Url, Blossom.Refused (413, Some "File too large. Max allowed size is 100MB."))
            (fourth, fourthError) |> should equal (broken.Url, Blossom.Refused (500, None))
        | other -> failwith $"{other}"

    [<Fact>]
    let ``A server that does not answer with a descriptor did not take the blob`` () =
        use fake = startServer "" (answering 200 None "text/html" "<html>Uploaded!</html>")
        match Blossom.upload client secret "image/png" blob fake.Url |> Async.RunSynchronously with
        | Error (Blossom.UnexpectedAnswer _) -> ()
        | other -> failwith $"{other}"

    [<Fact>]
    let ``A server that does not answer in time could not be reached`` () =
        use impatient = new HttpClient(Timeout = TimeSpan.FromMilliseconds 200.0)
        use slow = startServer "" (fun url request -> Threading.Thread.Sleep 1000; descriptorFor url request)
        use accepting = startServer "" descriptorFor
        match Blossom.uploadToFirst impatient secret "image/png" blob [ slow.Url; accepting.Url ] |> Async.RunSynchronously with
        | Ok (used, _) -> used |> should equal accepting.Url
        | other -> failwith $"{other}"
        match Blossom.upload impatient secret "image/png" blob slow.Url |> Async.RunSynchronously with
        | Error (Blossom.Unreachable reason) -> reason |> should equal "it did not answer in time"
        | other -> failwith $"{other}"

    [<Fact>]
    let ``No servers, no upload`` () =
        match Blossom.uploadToFirst client secret "image/png" blob [] |> Async.RunSynchronously with
        | Error [] -> ()
        | other -> failwith $"{other}"
