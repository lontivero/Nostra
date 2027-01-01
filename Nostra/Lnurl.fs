namespace Nostra

open System
open System.Net.Http
open System.Text
open System.Threading.Tasks
open Thoth.Json.Net

/// LNURL-pay (LUD-06, LUD-16): how a payer asks the payee's Lightning server for an invoice of
/// the amount it chooses, and zaps (NIP-57) through it. The app pays nothing itself: a wallet
/// pays the invoice.
[<RequireQualifiedAccess>]
module Lnurl =

    // An LNURL in bech32 (LUD-01): "lnurl1" and the URL's bytes, in either case, "lightning:"
    // before it or not. Bech32's limit of 90 letters does not apply.
    let private decodeBech32 (text: string) =
        let lower = text.ToLowerInvariant()
        if text <> lower && text <> text.ToUpperInvariant() then None
        elif not (lower.StartsWith "lnurl1") then None
        else
            // A letter outside ASCII is no bech32 letter: decode reads past its table
            match (try Bech32.decode lower with _ -> None) with
            | Some ("lnurl", bytes) ->
                match Uri.TryCreate(Encoding.UTF8.GetString bytes, UriKind.Absolute) with
                | true, NonNull url when url.Scheme = "https" || url.Scheme = "http" -> Some url
                | _ -> None
            | _ -> None

    /// Where a profile's Lightning address says its payee is asked for invoices: a lightning
    /// address (LUD-16, "lud16": "name@domain", asked at https://domain/.well-known/lnurlp/name,
    /// http for an onion domain), an LNURL in bech32 ("lud06", LUD-01), or a "lnurlp://" URL
    /// (LUD-17). None when the text is none of them.
    let payUrl (text: string) : Uri option =
        let text = if isNull text then "" else text.Trim()
        let text = if text.StartsWith("lightning:", StringComparison.OrdinalIgnoreCase) then text.Substring 10 else text
        if text.StartsWith("lnurlp://", StringComparison.OrdinalIgnoreCase) then
            let rest = text.Substring 9
            let scheme = if (rest.Split '/').[0].EndsWith ".onion" then "http" else "https"
            match Uri.TryCreate($"{scheme}://{rest}", UriKind.Absolute) with
            | true, NonNull url -> Some url
            | _ -> None
        elif text.Contains '@' then
            Nip05.parse text
            |> Option.map (fun address ->
                let scheme = if address.Domain.EndsWith ".onion" then "http" else "https"
                Uri $"{scheme}://{address.Domain}/.well-known/lnurlp/{Uri.EscapeDataString address.Name}")
        else
            decodeBech32 text

    /// The LNURL of an address in bech32, in lowercase: what a zap request's "lnurl" tag holds
    let encode (url: Uri) : string =
        Bech32.encode "lnurl" (Encoding.UTF8.GetBytes url.OriginalString |> List.ofArray)

    /// What the payee's server takes (LUD-06's payRequest)
    type PayRequest = {
        /// Where the invoice is asked for (`invoiceUrl`)
        Callback: Uri
        /// The least and the most it takes, in millisats
        MinSendable: int64
        MaxSendable: int64
        /// The key it signs zap receipts with, when it takes zap requests and publishes their
        /// receipts (NIP-57's "allowsNostr" and "nostrPubkey"). None: a payment to it is no zap.
        NostrPubkey: AuthorId option
    }

    // What an LNURL server answers when it refuses: {"status": "ERROR", "reason": "..."}
    let private refusal (json: string) =
        let decoder =
            Decode.object (fun get ->
                get.Optional.Field "status" Decode.string, get.Optional.Field "reason" Decode.string)
        match Decode.fromString decoder json with
        | Ok (Some status, reason) when status.Equals("ERROR", StringComparison.OrdinalIgnoreCase) ->
            Some (reason |> Option.filter (String.IsNullOrWhiteSpace >> not) |> Option.defaultValue "no reason given")
        | _ -> None

    // A number of millisats, which some servers write as text
    let private millisats : Decoder<int64> =
        Decode.oneOf [ Decode.int64; Decode.string |> Decode.andThen (fun text ->
            match Int64.TryParse text with
            | true, value -> Decode.succeed value
            | _ -> Decode.fail "not a number") ]

    /// Reads the server's answer at `payUrl`: what it takes, or why not (`host` names it)
    let readPayRequest (host: string) (json: string) : Result<PayRequest, string> =
        match refusal json with
        | Some reason -> Error $"{host} refused: {reason}"
        | None ->
            let decoder =
                Decode.object (fun get ->
                    {| Tag = get.Optional.Field "tag" Decode.string
                       Callback = get.Optional.Field "callback" Decode.string
                       Min = get.Optional.Field "minSendable" millisats
                       Max = get.Optional.Field "maxSendable" millisats
                       AllowsNostr = get.Optional.Field "allowsNostr" (Decode.oneOf [ Decode.bool; Decode.succeed false ]) |> Option.defaultValue false
                       NostrPubkey = get.Optional.Field "nostrPubkey" (Decode.oneOf [ Decode.string |> Decode.map Some; Decode.succeed None ]) |> Option.flatten |})
            match Decode.fromString decoder json with
            | Error _ -> Error $"{host} answered with something that is not an LNURL-pay request"
            | Ok answer ->
                let callback =
                    answer.Callback
                    |> Option.bind (fun callback ->
                        match Uri.TryCreate(callback, UriKind.Absolute) with
                        | true, NonNull url when url.Scheme = "https" || url.Scheme = "http" -> Some url
                        | _ -> None)
                match answer.Tag, callback, answer.Min, answer.Max with
                | Some "payRequest", Some callback, Some minimum, Some maximum when minimum > 0L && minimum <= maximum ->
                    Ok { Callback = callback
                         MinSendable = minimum
                         MaxSendable = maximum
                         NostrPubkey =
                            if answer.AllowsNostr then
                                answer.NostrPubkey |> Option.bind (fun key -> AuthorId.parse (key.ToLowerInvariant()) |> Result.toOption)
                            else None }
                | Some tag, _, _, _ when tag <> "payRequest" -> Error $"{host} answered with an LNURL of another kind ({tag}), not a pay request"
                | _ -> Error $"{host} answered with something that is not an LNURL-pay request"

    // Sats, with their thousands, from millisats rounded up for a minimum and down for a maximum
    let private satsText (millisats: int64) = (millisats / 1000L).ToString "N0"

    /// Whether the server takes `millisats`: it says the least and the most
    let accepts (pay: PayRequest) (millisats: int64) (host: string) : Result<unit, string> =
        if millisats >= pay.MinSendable && millisats <= pay.MaxSendable then Ok ()
        else
            let least = satsText (pay.MinSendable + 999L)
            let most = satsText pay.MaxSendable
            Error $"{host} takes from {least} to {most} sats"

    /// Where the invoice for `millisats` is asked: the callback, its own query kept, with the
    /// amount and, for a zap, the signed zap request (`Zap.signedRequest`) and the LNURL
    /// (NIP-57: amount, nostr, lnurl)
    let invoiceUrl (pay: PayRequest) (millisats: int64) (zap: (Event * string) option) : Uri =
        let parameters = [
            "amount", string millisats
            match zap with
            | Some (request, lnurl) ->
                "nostr", Event.serialize request
                "lnurl", lnurl
            | None -> () ]
        let query = parameters |> List.map (fun (name, value) -> $"{name}={Uri.EscapeDataString value}") |> String.concat "&"
        let callback = pay.Callback.AbsoluteUri
        let separator =
            if not (callback.Contains '?') then "?"
            elif callback.EndsWith "?" || callback.EndsWith "&" then "" else "&"
        Uri (callback + separator + query)

    /// Reads the callback's answer: the invoice ("pr"), which must ask for the `millisats` asked
    /// for, as LUD-06 says a wallet checks; or why not (`host` names the server)
    let readInvoice (host: string) (millisats: int64) (json: string) : Result<Bolt11.Invoice, string> =
        match refusal json with
        | Some reason -> Error $"{host} refused: {reason}"
        | None ->
            match Decode.fromString (Decode.field "pr" Decode.string) json with
            | Error _ -> Error $"{host} answered with something that is not an invoice"
            | Ok text ->
                match Bolt11.parse text with
                | None -> Error $"{host} sent an invoice that does not read"
                | Some invoice when invoice.AmountMillisats <> Some millisats ->
                    let asked = invoice.AmountMillisats |> Option.map (fun amount -> $"{satsText amount} sats") |> Option.defaultValue "any amount"
                    Error $"{host} sent an invoice for {asked}, not the {satsText millisats} sats asked for"
                | Some invoice -> Ok invoice

    // Asks a server with GET: the body of its answer, a refusal's too, which says why
    let private ask (client: HttpClient) (url: Uri) : Async<Result<string, string>> = async {
        let! cancellation = Async.CancellationToken
        let host = url.Authority
        // In a task, a failed request throws its own exception: through Async.AwaitTask it comes
        // as an AggregateException, and a timeout cancels the whole computation
        let asked = task {
            try
                use request = new HttpRequestMessage(HttpMethod.Get, url)
                request.Headers.Add("User-Agent", Client.userAgent)
                request.Headers.Add("Accept", "application/json")
                use! response = client.SendAsync(request, cancellation)
                let! body = response.Content.ReadAsStringAsync(cancellation)
                if response.IsSuccessStatusCode || (refusal body).IsSome then return Ok body
                else return Error $"{host} answered {int response.StatusCode} {response.ReasonPhrase}"
            with
            | :? TaskCanceledException when not cancellation.IsCancellationRequested ->
                return Error $"{host} did not answer in time"
            | :? HttpRequestException as ex ->
                return Error $"{host} could not be reached: {ex.GetBaseException().Message}"
            // Not a cancellation of the caller's, which goes on as one
            | ex when not (ex :? OperationCanceledException) ->
                return Error $"{host} could not be asked: {ex.GetBaseException().Message}"
        }
        return! Async.AwaitTask asked
    }

    /// An invoice asked for a zap, and whether it is one
    type ZapInvoice = {
        Invoice: Bolt11.Invoice
        /// The key the payee's server signs its zap receipts with (NIP-57's nostrPubkey): a
        /// receipt signed with another is not its. None when it takes no zap requests: the
        /// invoice is a payment alone, which no app counts as a zap.
        Receipter: AuthorId option
    }

    /// Asks the Lightning server of `lightning` (a profile's lud16 or lud06: `payUrl`) for an
    /// invoice of `millisats` that zaps `target`: the zap request is signed with `secret`, or is
    /// private (`Zap.Privacy`), and asks for its receipt on `relays`. A server that takes no zap
    /// requests is asked for an invoice all the same, without one (`Receipter` None).
    let zapInvoice (client: HttpClient) (secret: SecretKey) (privacy: Zap.Privacy) (lightning: string) (target: Zap.Target) (millisats: int64) (relays: string list) (comment: string) : Async<Result<ZapInvoice, string>> = async {
        match payUrl lightning with
        | None -> return Error $"\"{lightning}\" is not a lightning address nor an LNURL"
        | Some url ->
            let host = url.Authority
            match! ask client url with
            | Error reason -> return Error reason
            | Ok json ->
                match readPayRequest host json |> Result.bind (fun pay -> accepts pay millisats host |> Result.map (fun () -> pay)) with
                | Error reason -> return Error reason
                | Ok pay ->
                    let lnurl = encode url
                    let zap =
                        pay.NostrPubkey
                        |> Option.map (fun _ -> Zap.signedRequest secret privacy target millisats lnurl relays comment, lnurl)
                    let callback = invoiceUrl pay millisats zap
                    match! ask client callback with
                    | Error reason -> return Error reason
                    | Ok json ->
                        return
                            readInvoice callback.Authority millisats json
                            |> Result.map (fun invoice -> { Invoice = invoice; Receipter = pay.NostrPubkey })
    }
