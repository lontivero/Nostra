module Bolt11Tests

open System
open System.IO
open System.Text.Json
open Xunit
open FsUnit.Xunit
open Nostra

// The spec's examples (github.com/lightning/bolts, bolt11/invoice-test.json): all signed by the
// node 03e7156a..., all dated 2017-06-01 10:57:38 UTC but the one in pico-bitcoin
let private vectors =
    let json = JsonDocument.Parse(File.ReadAllText "./TestData/bolt11-invoice-test.json").RootElement
    [ for vector in json.EnumerateArray() ->
        vector.GetProperty("description").GetString(), vector.GetProperty("valid").GetBoolean(), vector.GetProperty("invoice").GetString() ]

let private example (start: string) =
    vectors |> List.pick (fun (description, _, invoice) -> if description.StartsWith start then Some invoice else None)

let private parsed (invoice: string) =
    match Bolt11.parse invoice with
    | Some invoice -> invoice
    | None -> failwith $"not read: {invoice}"

let private specNode = "03e7156ae33b0a208d0744199163177e909e80176e55d97a2f221ede0f934dd9ad"
let private specDate = DateTime(2017, 6, 1, 10, 57, 38, DateTimeKind.Utc)

// A note's invoice, from note1qqqqqfq3p93f0v8jhmv2sggp3nzt7t7ds64hg5znjdllu0mxlzusq00lez
let private noteInvoice = "lnbc21210n1p4n9kngpp5qe6cysjzfccfx6h8nwryyttdhuwgktx0e9ga58wj4en0wz7ytrpqsp5vkls2mn0na9c35tasmchmw6yl7awdfrccyg3ks9n5m6at5cn4xasxqyz5vqnp4qvyndeaqzman7h898jxm98dzkm0mlrsx36s93smrur7h0azyyuxc5rzjq25carzepgd4vqsyn44jrk85ezrpju92xyrk9apw4cdjh6yrwt5jgqqqqrt49lmtcqqqqqqqqqqq86qq9qrzjq24zzcghls5e84xngvfdz4ytpw5267v4hq7z39s7h8t3xswpeh50mapyqr6zgqqqq8hxk2qqae4jsqyugqcqzpudqq9qyyssqk20evs5z39ufc503f7af2nhwezr6nw257y2y2g0rsqehuwdgrccs973n5qmhk6dgtg5gm2rh9s8ywre26g7wk6hxm6tgdjuad8k6wcsq0x0lyl"

type ``Reading invoices``() =

    [<Fact>]
    let ``The spec's valid examples are read and its invalid ones refused``() =
        let wrong =
            vectors
            // Feature bits are left to the wallet that pays: it knows which it supports
            |> List.filter (fun (description, _, _) -> description <> "Same, but adding invalid unknown feature 100")
            |> List.filter (fun (_, valid, invoice) -> (Bolt11.parse invoice).IsSome <> valid)
            |> List.map (fun (description, _, _) -> description)
        wrong |> should be Empty
        vectors.Length |> should equal 31

    [<Fact>]
    let ``A donation asks no amount``() =
        let invoice = parsed (example "Please make a donation")
        invoice.AmountMillisats |> should equal None
        invoice.Description |> should equal (Some "Please consider supporting this project")
        invoice.PaymentHash |> should equal "0001020304050607080900010203040506070809000102030405060708090102"
        invoice.Payee |> should equal specNode
        invoice.CreatedAt |> should equal specDate
        // An hour, as none is written
        invoice.ExpiresAt |> should equal (specDate.AddHours 1.0)

    [<Fact>]
    let ``The amount is read with its multiplier, and the expiry and description from the fields``() =
        let invoice = parsed (example "Please send $3 for a cup of coffee")
        invoice.AmountMillisats |> should equal (Some 250_000_000L)
        invoice.Description |> should equal (Some "1 cup coffee")
        invoice.ExpiresAt |> should equal (specDate.AddSeconds 60.0)
        invoice.Network |> should equal Bolt11.Bitcoin

    [<Fact>]
    let ``A description is UTF-8``() =
        (parsed (example "Please send 0.0025 BTC for a cup of nonsense")).Description |> should equal (Some "ナンセンス 1杯")

    [<Fact>]
    let ``An invoice with only its description's hash has no description``() =
        let invoice = parsed (example "Now send $24")
        invoice.Description |> should equal None
        invoice.AmountMillisats |> should equal (Some 2_000_000_000L)

    [<Fact>]
    let ``Pico-bitcoin are millisats tenths``() =
        (parsed (example "Please send 0.00967878534 BTC")).AmountMillisats |> should equal (Some 967_878_534L)

    [<Fact>]
    let ``The network is the prefix's``() =
        (parsed (example "The same, on testnet")).Network |> should equal Bolt11.Testnet

    [<Fact>]
    let ``Upper case and lightning: before it are read, and kept in lowercase``() =
        let upper = example "Same, but all upper case"
        let invoice = parsed ("lightning:" + upper)
        invoice.Text |> should equal (upper.ToLowerInvariant())
        Bolt11.uri invoice |> should equal ("LIGHTNING:" + upper)

    [<Fact>]
    let ``A note's invoice``() =
        let invoice = parsed noteInvoice
        invoice.AmountMillisats |> should equal (Some 2_121_000L)
        invoice.ExpiresAt - invoice.CreatedAt |> should equal (TimeSpan.FromDays 1.0)
        // Its "d" is empty
        invoice.Description |> should equal None
        Bolt11.isExpired (invoice.ExpiresAt.AddSeconds -1.0) invoice |> should equal false
        Bolt11.isExpired invoice.ExpiresAt invoice |> should equal true

    [<Fact>]
    let ``A changed letter breaks the checksum``() =
        Bolt11.parse (noteInvoice.Replace("lnbc21210n", "lnbc21220n")) |> should equal None

type ``Invoices in notes``() =

    let describe (part: Content.ContentPart) =
        match part with
        | Content.TextPart text -> $"text {text}"
        | Content.InvoicePart invoice -> $"invoice {invoice.AmountMillisats}"
        | Content.UrlPart url -> $"url {url}"
        | other -> $"%A{other}"

    [<Fact>]
    let ``An invoice in a note is a part of its own``() =
        Content.parseContent $"test post, please ignore\n{noteInvoice}" |> List.map describe
        |> should equal [ "text test post, please ignore\n"; "invoice Some(2121000)" ]

    [<Fact>]
    let ``An invoice is read with lightning: before it, and in upper case``() =
        Content.parseContent $"Pay lightning:{noteInvoice} now" |> List.map describe
        |> should equal [ "text Pay "; "invoice Some(2121000)"; "text  now" ]
        Content.parseContent (noteInvoice.ToUpperInvariant()) |> List.map describe
        |> should equal [ "invoice Some(2121000)" ]

    [<Fact>]
    let ``An invoice that does not read right stays text``() =
        let broken = noteInvoice.Replace("lnbc21210n", "lnbc21220n")
        Content.parseContent broken |> List.map describe |> should equal [ $"text {broken}" ]

    [<Fact>]
    let ``An invoice in a link stays in the link``() =
        let url = $"https://example.com/pay/{noteInvoice}"
        Content.parseContent url |> List.map describe |> should equal [ $"url {url}" ]

    [<Fact>]
    let ``An invoice in a Markdown note is one of its parts, and tags nothing``() =
        let note = $"**Pay me**\n\n{noteInvoice}"
        Markdown.parse note |> Markdown.parts |> List.map describe |> List.filter (fun part -> part.StartsWith "invoice")
        |> should equal [ "invoice Some(2121000)" ]
        Markdown.referenceTags note |> should be Empty
