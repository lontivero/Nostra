namespace Nostra

open System
open System.Net.Http
open System.Threading.Tasks
open Thoth.Json.Net

/// A relay's information document (NIP-11), as a client reads it. Relays fill in what they
/// choose: every field may be missing, and a field that cannot be read counts as missing.
/// (`Nostra.Relay.InfoDocument` is the relay's own, which fills in defaults.)
[<RequireQualifiedAccess>]
module RelayInformation =

    /// A value of the relay's limitations: a number, yes or no, or text
    type Limit =
        | Number of int64
        | Flag of bool
        | Text of string

    /// A fee: its amount, its unit (msats, sats...), how long it pays for in seconds, and the
    /// kinds of events it is for (none: all)
    type Fee = {
        Amount: int64
        Unit: string
        Period: int64 option
        Kinds: int list
    }

    type Document = {
        Name: string option
        Description: string option
        Banner: string option
        Icon: string option
        /// The public key of the relay's administrator, in hex
        Pubkey: string option
        Contact: string option
        SupportedNips: int list
        Software: string option
        Version: string option
        TermsOfService: string option
        PrivacyPolicy: string option
        PostingPolicy: string option
        PaymentsUrl: string option
        /// The limitations the relay states, in its order and by its names (max_message_length,
        /// auth_required...). Those it leaves out or sets to null are not there.
        Limitation: (string * Limit) list
        /// The fees, by what they pay for: admission, subscription, publication
        Fees: (string * Fee list) list
        Countries: string list
        Languages: string list
        Tags: string list
    }

    // What cannot be read as `decoder` wants counts as missing
    let private orNone (decoder: Decoder<'value>) : Decoder<'value option> =
        Decode.oneOf [ Decode.map Some decoder; Decode.succeed None ]

    // Text with something in it
    let private text : Decoder<string option> =
        orNone Decode.string |> Decode.map (Option.map _.Trim() >> Option.filter (fun text -> text <> ""))

    // A list without the items that cannot be read
    let private listOf (decoder: Decoder<'value>) : Decoder<'value list> =
        orNone (Decode.list (orNone decoder)) |> Decode.map (Option.defaultValue [] >> List.choose id)

    // An object's fields that can be read, in its order
    let private fieldsOf (decoder: Decoder<'value>) : Decoder<(string * 'value) list> =
        orNone (Decode.keyValuePairs (orNone decoder))
        |> Decode.map (Option.defaultValue [] >> List.choose (fun (key, value) -> value |> Option.map (fun value -> key, value)))

    // A number, which some relays write as text
    let private number : Decoder<int> =
        Decode.oneOf [
            Decode.int
            Decode.string |> Decode.andThen (fun text ->
                match Int32.TryParse text with
                | true, n -> Decode.succeed n
                | _ -> Decode.fail $"{text} is not a number")
        ]

    let private limit : Decoder<Limit> =
        Decode.oneOf [
            Decode.map Flag Decode.bool
            Decode.map Number Decode.int64
            Decode.map (fun (n: float) -> Text (string n)) Decode.float
            Decode.map Text Decode.string
        ]

    let private fee : Decoder<Fee> =
        Decode.object (fun get -> {
            Amount = get.Required.Field "amount" Decode.int64
            Unit = get.Optional.Field "unit" text |> Option.flatten |> Option.defaultValue "msats"
            Period = get.Optional.Field "period" (orNone Decode.int64) |> Option.flatten
            Kinds = get.Optional.Field "kinds" (listOf number) |> Option.defaultValue []
        })

    let decode : Decoder<Document> =
        Decode.object (fun get ->
            let textField name = get.Optional.Field name text |> Option.flatten
            let listField name decoder = get.Optional.Field name (listOf decoder) |> Option.defaultValue []
            {
                Name = textField "name"
                Description = textField "description"
                Banner = textField "banner"
                Icon = textField "icon"
                Pubkey = textField "pubkey"
                Contact = textField "contact"
                SupportedNips = listField "supported_nips" number |> List.distinct
                Software = textField "software"
                Version = textField "version"
                TermsOfService = textField "terms_of_service"
                PrivacyPolicy = textField "privacy_policy"
                PostingPolicy = textField "posting_policy"
                PaymentsUrl = textField "payments_url"
                Limitation = get.Optional.Field "limitation" (fieldsOf limit) |> Option.defaultValue []
                Fees = get.Optional.Field "fees" (fieldsOf (listOf fee)) |> Option.defaultValue []
                Countries = listField "relay_countries" Decode.string
                Languages = listField "language_tags" Decode.string
                Tags = listField "tags" Decode.string
            })

    let parse (json: string) : Result<Document, string> =
        Decode.fromString decode json

    /// Where a relay serves its document: its address over http, https for wss
    let documentUrl (relay: string) : Uri option =
        match Uri.TryCreate(relay.Trim(), UriKind.Absolute) with
        | true, uri when uri.Scheme = "wss" || uri.Scheme = "ws" ->
            let address = UriBuilder uri
            address.Scheme <- if uri.Scheme = "wss" then "https" else "http"
            address.Port <- if uri.IsDefaultPort then -1 else uri.Port
            Some address.Uri
        | _ -> None

    /// A relay's address written one way, to know it however it was written: wss://Nos.lol/ and
    /// wss://nos.lol are the same relay
    let normalizeUrl (relay: string) =
        match Uri.TryCreate(relay.Trim(), UriKind.Absolute) with
        | true, uri ->
            let port = if uri.IsDefaultPort then "" else $":{uri.Port}"
            $"{uri.Scheme}://{uri.Host}{port}{uri.AbsolutePath.TrimEnd '/'}{uri.Query}"
        | _ -> relay.Trim()

    /// Asks a relay for its document: at its address over http (`documentUrl`), accepting
    /// application/nostr+json, with the app's User-Agent (`Client.userAgent`): some relays refuse a
    /// request without one. The document, and its JSON as the relay wrote it.
    let fetch (client: HttpClient) (relay: string) : Async<Result<Document * string, string>> = async {
        match documentUrl relay with
        | None -> return Error "its address is not a relay's (wss:// or ws://)"
        | Some url ->
            let! cancellation = Async.CancellationToken
            // In a task, a failed request throws its own exception: through Async.AwaitTask it
            // comes as an AggregateException, and a timeout cancels the whole computation
            let ask = task {
                try
                    use request = new HttpRequestMessage(HttpMethod.Get, url)
                    request.Headers.Add("Accept", "application/nostr+json")
                    request.Headers.Add("User-Agent", Client.userAgent)
                    use! response = client.SendAsync(request, cancellation)
                    if not response.IsSuccessStatusCode then
                        return Error $"it answered {int response.StatusCode} {response.ReasonPhrase}"
                    else
                        let! json = response.Content.ReadAsStringAsync(cancellation)
                        match parse json with
                        | Ok document -> return Ok (document, json)
                        | Error _ -> return Error "it answered with something that is not a relay information document"
                with
                | :? TaskCanceledException when not cancellation.IsCancellationRequested ->
                    return Error "it did not answer in time"
                // Not a cancellation of the caller's, which goes on as one
                | ex when not (ex :? OperationCanceledException) ->
                    return Error (ex.GetBaseException().Message)
            }
            return! Async.AwaitTask ask
    }
