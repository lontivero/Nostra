module LnurlTests

open System
open System.Net
open Xunit
open FsUnit.Xunit
open Thoth.Json.Net
open Nostra
open FakeHttp

let private sender = SecretKey.createNewRandom ()
let private payee = SecretKey.createNewRandom ()
// The key the payee's Lightning server signs receipts with
let private server = SecretKey.createNewRandom () |> SecretKey.getPubKey

let private note = Event.createNote "worth a zap" |> Event.sign payee

// 2,121 sats (see Bolt11Tests)
let private invoice = "lnbc21210n1p4n9kngpp5qe6cysjzfccfx6h8nwryyttdhuwgktx0e9ga58wj4en0wz7ytrpqsp5vkls2mn0na9c35tasmchmw6yl7awdfrccyg3ks9n5m6at5cn4xasxqyz5vqnp4qvyndeaqzman7h898jxm98dzkm0mlrsx36s93smrur7h0azyyuxc5rzjq25carzepgd4vqsyn44jrk85ezrpju92xyrk9apw4cdjh6yrwt5jgqqqqrt49lmtcqqqqqqqqqqq86qq9qrzjq24zzcghls5e84xngvfdz4ytpw5267v4hq7z39s7h8t3xswpeh50mapyqr6zgqqqq8hxk2qqae4jsqyugqcqzpudqq9qyyssqk20evs5z39ufc503f7af2nhwezr6nw257y2y2g0rsqehuwdgrccs973n5qmhk6dgtg5gm2rh9s8ywre26g7wk6hxm6tgdjuad8k6wcsq0x0lyl"
let private invoiceMillisats = 2_121_000L

let private payRequest (extra: string) =
    $"""{{"tag":"payRequest","callback":"https://wallet.example.com/lnurlp/bob/callback","minSendable":1000,"maxSendable":10000000000,"metadata":"[[\"text/plain\",\"Pay bob\"]]"{extra}}}"""

let private zapping = payRequest $""","allowsNostr":true,"nostrPubkey":"{AuthorId.toHex server}" """

let private pay (json: string) = Lnurl.readPayRequest "wallet.example.com" json

let private okPay (json: string) =
    match pay json with
    | Ok pay -> pay
    | Error reason -> failwith reason

let private tagsNamed (name: string) (event: Event) =
    event.Tags |> List.choose (function Tag (key, values) when key = name -> Some values | _ -> None)

// The query of a URL, each parameter unescaped
let private queryOf (url: Uri) =
    url.Query.TrimStart('?').Split('&', StringSplitOptions.RemoveEmptyEntries)
    |> Array.map (fun pair ->
        match pair.Split('=', 2) with
        | [| name; value |] -> name, Uri.UnescapeDataString value
        | _ -> pair, "")
    |> Map.ofArray

type ``Lightning addresses and LNURLs (LUD-01, LUD-16)``() =

    [<Fact>]
    let ``A lightning address is asked at its domain's well-known address`` () =
        Lnurl.payUrl "bob@wallet.example.com" |> Option.map string |> should equal (Some "https://wallet.example.com/.well-known/lnurlp/bob")
        Lnurl.payUrl " Bob@Wallet.Example.com " |> Option.map string |> should equal (Some "https://wallet.example.com/.well-known/lnurlp/bob")
        Lnurl.payUrl "lightning:bob@wallet.example.com" |> Option.map string |> should equal (Some "https://wallet.example.com/.well-known/lnurlp/bob")
        // An onion service has no certificate
        Lnurl.payUrl "bob@abcdefgh.onion" |> Option.map string |> should equal (Some "http://abcdefgh.onion/.well-known/lnurlp/bob")

    // LUD-01's example
    [<Fact>]
    let ``An LNURL is the URL it encodes, in either case`` () =
        let lnurl = "LNURL1DP68GURN8GHJ7UM9WFMXJCM99E3K7MF0V9CXJ0M385EKVCENXC6R2C35XVUKXEFCV5MKVV34X5EKZD3EV56NYD3HXQURZEPEXEJXXEPNXSCRVWFNV9NXZCN9XQ6XYEFHVGCXXCMYXYMNSERXFQ5FNS"
        let url = Some "https://service.com/api?q=3fc3645b439ce8e7f2553a69e5267081d96dcd340693afabe04be7b0ccd178df"
        Lnurl.payUrl lnurl |> Option.map _.OriginalString |> should equal url
        Lnurl.payUrl (lnurl.ToLowerInvariant()) |> Option.map _.OriginalString |> should equal url
        Lnurl.payUrl ("lightning:" + lnurl) |> Option.map _.OriginalString |> should equal url
        Lnurl.payUrl "lnurlp://service.com/api?q=3" |> Option.map _.OriginalString |> should equal (Some "https://service.com/api?q=3")

    [<Fact>]
    let ``An address's LNURL reads back as the address`` () =
        let url = Uri "https://wallet.example.com/.well-known/lnurlp/bob"
        let lnurl = Lnurl.encode url
        lnurl |> should startWith "lnurl1"
        Lnurl.payUrl lnurl |> should equal (Some url)

    [<Fact>]
    let ``Text that is neither is no address`` () =
        for text in [ ""; "bob"; "@wallet.example.com"; "bob@localhost"; "lnurl1notbech32"; "lnurl1dp68gurn8ghj7um9"; "https://wallet.example.com"; "lnbc1pvjluez"; "lnurl1ü" ] do
            Lnurl.payUrl text |> should equal (None: Uri option)

type ``LNURL-pay requests (LUD-06)``() =

    [<Fact>]
    let ``A server that zaps says where to ask, how much it takes and the key of its receipts`` () =
        let request = okPay zapping
        request.Callback |> string |> should equal "https://wallet.example.com/lnurlp/bob/callback"
        request.MinSendable |> should equal 1000L
        request.MaxSendable |> should equal 10_000_000_000L
        request.NostrPubkey |> Option.map AuthorId.toHex |> should equal (Some (AuthorId.toHex server))

    [<Fact>]
    let ``A server that does not take zap requests has no key of receipts`` () =
        (okPay (payRequest "")).NostrPubkey |> should equal (None: AuthorId option)
        (okPay (payRequest $""","allowsNostr":false,"nostrPubkey":"{AuthorId.toHex server}" """)).NostrPubkey |> should equal (None: AuthorId option)
        (okPay (payRequest ""","allowsNostr":true""")).NostrPubkey |> should equal (None: AuthorId option)
        // Amounts written as text are read
        (okPay """{"tag":"payRequest","callback":"https://wallet.example.com/cb","minSendable":"1000","maxSendable":"2000"}""").MaxSendable |> should equal 2000L

    [<Fact>]
    let ``A refusal, or an answer that is no pay request, says why`` () =
        pay """{"status":"ERROR","reason":"No such user"}""" |> should equal (Error "wallet.example.com refused: No such user": Result<Lnurl.PayRequest, string>)
        pay """{"tag":"withdrawRequest","callback":"https://wallet.example.com/cb"}""" |> should equal (Error "wallet.example.com answered with an LNURL of another kind (withdrawRequest), not a pay request": Result<Lnurl.PayRequest, string>)
        for json in [ "<html>Not found</html>"; """{"tag":"payRequest","minSendable":1000,"maxSendable":2000}"""; """{"tag":"payRequest","callback":"ftp://x.com","minSendable":1000,"maxSendable":2000}"""; """{"tag":"payRequest","callback":"https://x.com","minSendable":3000,"maxSendable":2000}""" ] do
            pay json |> should equal (Error "wallet.example.com answered with something that is not an LNURL-pay request": Result<Lnurl.PayRequest, string>)

    [<Fact>]
    let ``An amount out of the server's bounds is not asked for`` () =
        let request = { okPay zapping with MinSendable = 10_500L; MaxSendable = 2_000_000L }
        Lnurl.accepts request 21_000L "wallet.example.com" |> should equal (Ok (): Result<unit, string>)
        Lnurl.accepts request 2_100_000L "wallet.example.com" |> should equal (Error "wallet.example.com takes from 11 to 2,000 sats": Result<unit, string>)
        Lnurl.accepts request 10_000L "wallet.example.com" |> should equal (Error "wallet.example.com takes from 11 to 2,000 sats": Result<unit, string>)

    [<Fact>]
    let ``The invoice is asked at the callback, with the amount, the zap request and the LNURL`` () =
        let lnurl = Lnurl.encode (Uri "https://wallet.example.com/.well-known/lnurlp/bob")
        let request = Zap.createRequest (Zap.ZappedEvent note) 21_000L lnurl [ "wss://relay.example.com" ] "" |> Event.sign sender
        let url = Lnurl.invoiceUrl (okPay zapping) 21_000L (Some (request, lnurl))
        url.GetLeftPart UriPartial.Path |> should equal "https://wallet.example.com/lnurlp/bob/callback"
        let query = queryOf url
        query["amount"] |> should equal "21000"
        query["lnurl"] |> should equal lnurl
        Decode.fromString Event.Decode.event query["nostr"] |> Result.map _.Id |> should equal (Ok request.Id: Result<EventId, string>)
        // A payment that is no zap asks for the amount alone, after the callback's own query
        let withQuery = { okPay zapping with Callback = Uri "https://wallet.example.com/cb?user=bob" }
        Lnurl.invoiceUrl withQuery 21_000L None |> string |> should equal "https://wallet.example.com/cb?user=bob&amount=21000"

    [<Fact>]
    let ``The invoice sent must ask for the amount asked for`` () =
        Lnurl.readInvoice "wallet.example.com" invoiceMillisats $"""{{"pr":"{invoice}","routes":[]}}""" |> Result.map _.Text |> should equal (Ok invoice: Result<string, string>)
        Lnurl.readInvoice "wallet.example.com" 21_000L $"""{{"pr":"{invoice}"}}""" |> Result.map _.Text
        |> should equal (Error "wallet.example.com sent an invoice for 2,121 sats, not the 21 sats asked for": Result<string, string>)
        Lnurl.readInvoice "wallet.example.com" 21_000L """{"status":"ERROR","reason":"Amount too low"}""" |> Result.map _.Text
        |> should equal (Error "wallet.example.com refused: Amount too low": Result<string, string>)
        Lnurl.readInvoice "wallet.example.com" 21_000L """{"pr":"lnbc1notaninvoice"}""" |> Result.map _.Text
        |> should equal (Error "wallet.example.com sent an invoice that does not read": Result<string, string>)
        Lnurl.readInvoice "wallet.example.com" 21_000L "{}" |> Result.map _.Text
        |> should equal (Error "wallet.example.com answered with something that is not an invoice": Result<string, string>)

type ``Zap requests (NIP-57)``() =

    [<Fact>]
    let ``A zap request names the relays of its receipt, the amount, the LNURL, the author, the note and its kind`` () =
        let request = Zap.createRequest (Zap.ZappedEvent note) 21_000L "lnurl1abc" [ "wss://one.example.com"; "wss://two.example.com" ] "Great note"
        request.Kind |> should equal Kind.ZapRequest
        request.Content |> should equal "Great note"
        let signed = Event.sign sender request
        tagsNamed "relays" signed |> should equal [ [ "wss://one.example.com"; "wss://two.example.com" ] ]
        tagsNamed "amount" signed |> should equal [ [ "21000" ] ]
        tagsNamed "lnurl" signed |> should equal [ [ "lnurl1abc" ] ]
        tagsNamed "p" signed |> should equal [ [ AuthorId.toHex note.PubKey ] ]
        tagsNamed "e" signed |> should equal [ [ EventId.toHex note.Id ] ]
        tagsNamed "k" signed |> should equal [ [ "1" ] ]
        tagsNamed "a" signed |> should equal ([]: string list list)

    [<Fact>]
    let ``A zap request of an article also names its address`` () =
        let article = Event.create Kind.Article [ Tag ("d", [ "my-article" ]) ] "# Title" |> Event.sign payee
        let signed = Zap.createRequest (Zap.ZappedEvent article) 21_000L "lnurl1abc" [] "" |> Event.sign sender
        tagsNamed "a" signed |> should equal [ [ (Event.addressOf article).Value ] ]
        tagsNamed "k" signed |> should equal [ [ "30023" ] ]

    [<Fact>]
    let ``Its receipt reads back who paid, for what, and the invoice paid`` () =
        let request = Zap.createRequest (Zap.ZappedEvent note) invoiceMillisats "lnurl1abc" [] "Great note" |> Event.sign sender
        let receipt =
            Event.create Kind.ZapReceipt
                [ Tag ("p", [ AuthorId.toHex note.PubKey ])
                  Tag ("e", [ EventId.toHex note.Id ])
                  Tag ("bolt11", [ invoice.ToUpperInvariant() ])
                  Tag ("description", [ Event.serialize request ]) ] ""
            |> Event.sign (SecretKey.createNewRandom ())
        let zap = Zap.ofReceipt receipt
        zap.Sender |> Option.map AuthorId.toHex |> should equal (Some (AuthorId.toHex (SecretKey.getPubKey sender)))
        zap.Comment |> should equal "Great note"
        zap.Event |> should equal (Some note.Id)
        zap.AmountMillisats |> should equal (Some invoiceMillisats)
        zap.Invoice |> should equal (Some invoice)

type ``Zap invoices``() =

    let zapInvoiceOf (privacy: Zap.Privacy) (target: Zap.Target) (answer: Request -> Answer) =
        let client, requests = client (TimeSpan.FromMilliseconds 300.0) answer
        let result = Lnurl.zapInvoice client sender privacy "bob@wallet.example.com" target invoiceMillisats [ "wss://relay.example.com" ] "" |> Async.RunSynchronously
        result, List.ofSeq requests

    let zapInvoice = zapInvoiceOf Zap.Public (Zap.ZappedEvent note)

    [<Fact>]
    let ``A zap asks the address's server what it takes, then its callback for the invoice, with the signed request`` () =
        let result, requests =
            zapInvoice (fun request ->
                if request.Url.AbsolutePath.StartsWith "/.well-known/" then Respond (HttpStatusCode.OK, zapping)
                else Respond (HttpStatusCode.OK, $"""{{"pr":"{invoice}"}}"""))
        result |> Result.map (fun zap -> zap.Invoice.Text, zap.Receipter |> Option.map AuthorId.toHex) |> should equal (Ok (invoice, Some (AuthorId.toHex server)): Result<string * string option, string>)
        requests |> List.map (fun request -> request.Url.GetLeftPart UriPartial.Path)
        |> should equal [ "https://wallet.example.com/.well-known/lnurlp/bob"; "https://wallet.example.com/lnurlp/bob/callback" ]
        requests |> List.map _.UserAgent |> List.distinct |> should equal [ Client.userAgent ]
        let sent = queryOf requests[1].Url
        sent["amount"] |> should equal (string invoiceMillisats)
        sent["lnurl"] |> should equal (Lnurl.encode (Uri "https://wallet.example.com/.well-known/lnurlp/bob"))
        match Decode.fromString Event.Decode.event sent["nostr"] with
        | Ok request ->
            request.Kind |> should equal Kind.ZapRequest
            request.PubKey |> AuthorId.toHex |> should equal (AuthorId.toHex (SecretKey.getPubKey sender))
            Event.verify request |> should equal true
            tagsNamed "relays" request |> should equal [ [ "wss://relay.example.com" ] ]
            tagsNamed "e" request |> should equal [ [ EventId.toHex note.Id ] ]
        | Error reason -> failwith reason

    [<Fact>]
    let ``A server that takes no zap requests is asked for a plain invoice`` () =
        let result, requests =
            zapInvoice (fun request ->
                if request.Url.AbsolutePath.StartsWith "/.well-known/" then Respond (HttpStatusCode.OK, payRequest "")
                else Respond (HttpStatusCode.OK, $"""{{"pr":"{invoice}"}}"""))
        result |> Result.map (fun zap -> zap.Receipter.IsSome) |> should equal (Ok false: Result<bool, string>)
        (queryOf requests[1].Url).ContainsKey "nostr" |> should equal false

    [<Fact>]
    let ``A server that refuses, fails or does not answer says so`` () =
        let refused, _ = zapInvoice (fun _ -> Respond (HttpStatusCode.NotFound, """{"status":"ERROR","reason":"No such user"}"""))
        refused |> Result.map (fun zap -> zap.Receipter.IsSome) |> should equal (Error "wallet.example.com refused: No such user": Result<bool, string>)
        let failed, _ = zapInvoice (fun _ -> Respond (HttpStatusCode.InternalServerError, "oops"))
        failed |> Result.map (fun zap -> zap.Receipter.IsSome) |> should equal (Error "wallet.example.com answered 500 Internal Server Error": Result<bool, string>)
        let silent, _ = zapInvoice (fun _ -> Never)
        silent |> Result.map (fun zap -> zap.Receipter.IsSome) |> should equal (Error "wallet.example.com did not answer in time": Result<bool, string>)
        let tooMuch, requests =
            zapInvoice (fun _ -> Respond (HttpStatusCode.OK, zapping.Replace("10000000000", "1000000")))
        tooMuch |> Result.map (fun zap -> zap.Receipter.IsSome) |> should equal (Error "wallet.example.com takes from 1 to 1,000 sats": Result<bool, string>)
        // The callback is not asked
        requests.Length |> should equal 1

    [<Fact>]
    let ``A private zap sends a request that names the payer nowhere, which the payee reads`` () =
        let result, requests =
            zapInvoiceOf Zap.Private (Zap.ZappedEvent note) (fun request ->
                if request.Url.AbsolutePath.StartsWith "/.well-known/" then Respond (HttpStatusCode.OK, zapping)
                else Respond (HttpStatusCode.OK, $"""{{"pr":"{invoice}"}}"""))
        result |> Result.map _.Invoice.Text |> should equal (Ok invoice: Result<string, string>)
        let sent = (queryOf requests[1].Url)["nostr"]
        sent.Contains (AuthorId.toHex (SecretKey.getPubKey sender)) |> should equal false
        match Decode.fromString Event.Decode.event sent with
        | Ok request ->
            Event.verify request |> should equal true
            (Zap.openPrivate payee request |> Option.map (_.PubKey >> AuthorId.toHex)) |> should equal (Some (AuthorId.toHex (SecretKey.getPubKey sender)))
        | Error reason -> failwith reason

type ``Profile and private zaps``() =

    let payeeKey = SecretKey.getPubKey payee
    let senderKey = SecretKey.getPubKey sender
    let stranger = SecretKey.createNewRandom ()
    let at = DateTime(2027, 1, 1, 12, 0, 0, DateTimeKind.Utc)
    let privateZap target comment = Zap.createPrivateRequest sender target 21_000L "lnurl1abc" [ "wss://relay.example.com" ] comment at
    let receiptOf (request: Event) =
        Event.create Kind.ZapReceipt
            [ Tag ("p", [ AuthorId.toHex payeeKey ]); Tag ("e", [ EventId.toHex note.Id ]); Tag ("bolt11", [ invoice ]); Tag ("description", [ Event.serialize request ]) ] ""
        |> Event.sign (SecretKey.createNewRandom ())
    let paidBy (payers: Event option) = payers |> Option.map (fun payers -> AuthorId.toHex payers.PubKey, payers.Content)

    [<Fact>]
    let ``A zap of a profile names its author alone`` () =
        let signed = Zap.createRequest (Zap.ZappedProfile payeeKey) 21_000L "lnurl1abc" [] "" |> Event.sign sender
        tagsNamed "p" signed |> should equal [ [ AuthorId.toHex payeeKey ] ]
        [ "e"; "a"; "k" ] |> List.collect (fun name -> tagsNamed name signed) |> should equal ([]: string list list)

    [<Fact>]
    let ``A private zap's request is signed with a key made from the payer's, the note and its time, as Damus and Amethyst make it`` () =
        let request = privateZap (Zap.ZappedEvent note) "for you"
        let createdAt = DateTimeOffset(at).ToUnixTimeSeconds()
        let made = Security.Cryptography.SHA256.HashData(Text.Encoding.UTF8.GetBytes(SecretKey.toHex sender + EventId.toHex note.Id + string createdAt))
        SecretKey.toBytes (Zap.privateKey sender (EventId.toHex note.Id) createdAt) |> should equal made
        AuthorId.toHex request.PubKey |> should equal (AuthorId.toHex (SecretKey.getPubKey (Zap.privateKey sender (EventId.toHex note.Id) createdAt)))
        request.CreatedAt |> should equal at
        Event.verify request |> should equal true
        // What it says openly: no comment, and the payer's request encrypted in bech32
        request.Content |> should equal ""
        tagsNamed "e" request |> should equal [ [ EventId.toHex note.Id ] ]
        tagsNamed "amount" request |> should equal [ [ "21000" ] ]
        match tagsNamed "anon" request with
        | [ [ sealed ] ] ->
            sealed.StartsWith "pzap1" |> should equal true
            sealed.Contains "_iv1" |> should equal true
        | other -> failwithf "anon tags: %A" other

    [<Fact>]
    let ``The payee and the payer read who paid and what they wrote; nobody else does`` () =
        let request = privateZap (Zap.ZappedEvent note) "for you"
        let expected = Some (AuthorId.toHex senderKey, "for you")
        Zap.openPrivate payee request |> paidBy |> should equal expected
        Zap.openPrivate sender request |> paidBy |> should equal expected
        // It carries the same tags as the request, as Amethyst's does
        (Zap.openPrivate payee request).Value.Tags |> should equal (request.Tags |> List.filter (function Tag ("anon", _) -> false | _ -> true))
        Zap.openPrivate stranger request |> should equal (None: Event option)
        Zap.openPrivate payee (Zap.createRequest (Zap.ZappedEvent note) 21_000L "lnurl1abc" [] "" |> Event.sign sender) |> should equal (None: Event option)

    [<Fact>]
    let ``A private zap of a profile is made from the profile's key, and read the same`` () =
        let request = privateZap (Zap.ZappedProfile payeeKey) "hi"
        let createdAt = DateTimeOffset(at).ToUnixTimeSeconds()
        AuthorId.toHex request.PubKey |> should equal (AuthorId.toHex (SecretKey.getPubKey (Zap.privateKey sender (AuthorId.toHex payeeKey) createdAt)))
        Zap.openPrivate payee request |> paidBy |> should equal (Some (AuthorId.toHex senderKey, "hi"))
        Zap.openPrivate sender request |> paidBy |> should equal (Some (AuthorId.toHex senderKey, "hi"))

    [<Fact>]
    let ``A request whose note is not the one its payer's request names is not read`` () =
        let request = privateZap (Zap.ZappedEvent note) "for you"
        let other = Event.createNote "another note" |> Event.sign payee
        let key = Zap.privateKey sender (EventId.toHex note.Id) (DateTimeOffset(at).ToUnixTimeSeconds())
        let moved =
            { Event.toUnsignedEvent request with
                Tags = request.Tags |> List.map (function Tag ("e", _) -> Tag ("e", [ EventId.toHex other.Id ]) | tag -> tag) }
            |> Event.sign key
        Zap.openPrivate payee moved |> should equal (None: Event option)

    [<Fact>]
    let ``The receipt of a private zap says no one paid, as an anonymous one's`` () =
        let zap = Zap.ofReceipt (receiptOf (privateZap (Zap.ZappedEvent note) "for you"))
        zap.Sender |> should equal (None: AuthorId option)
        zap.Comment |> should equal ""
        zap.Event |> should equal (Some note.Id)
        let anonymous = { Zap.createRequest (Zap.ZappedEvent note) 21_000L "lnurl1abc" [] "" with Tags = [ Tag ("anon", []) ] } |> Event.sign stranger
        (Zap.ofReceipt (receiptOf anonymous)).Sender |> should equal (None: AuthorId option)
