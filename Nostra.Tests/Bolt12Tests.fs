module Bolt12Tests

open System
open System.IO
open System.Text.Json
open Xunit
open FsUnit.Xunit
open Nostra

// The spec's examples (github.com/lightning/bolts, bolt12/offers-test.json and
// format-string-test.json)
let private vectorsOf (file: string) (textKey: string) (labelKey: string) =
    let json = JsonDocument.Parse(File.ReadAllText $"./TestData/{file}").RootElement
    [ for vector in json.EnumerateArray() ->
        vector.GetProperty(labelKey).GetString(), vector.GetProperty("valid").GetBoolean(), vector.GetProperty(textKey).GetString() ]

let private offers = vectorsOf "bolt12-offers-test.json" "bolt12" "description"
let private formats = vectorsOf "bolt12-format-string-test.json" "string" "comment"

let private example (description: string) =
    offers |> List.pick (fun (label, _, offer) -> if label = description then Some offer else None)

let private parsed (offer: string) =
    match Bolt12.parse offer with
    | Some offer -> offer
    | None -> failwith $"not read: {offer}"

type ``Reading offers``() =

    [<Fact>]
    let ``The spec's valid offers are read and its invalid ones refused``() =
        let wrong =
            offers
            // Feature bits are left to the wallet that pays, as for BOLT11 invoices
            |> List.filter (fun (label, _, _) -> label <> "Contains unknown feature 122")
            |> List.filter (fun (_, valid, offer) -> (Bolt12.parse offer).IsSome <> valid)
            |> List.map (fun (label, _, _) -> label)
        wrong |> should be Empty
        offers.Length |> should equal 53

    [<Fact>]
    let ``The spec's ways of writing an offer are read, and its wrong ones refused``() =
        formats
        |> List.filter (fun (_, valid, text) -> (Bolt12.parse text).IsSome <> valid)
        |> List.map (fun (label, _, _) -> label)
        |> should be Empty

    [<Fact>]
    let ``An offer split by + and spaces, or in uppercase, is the same offer``() =
        let texts = formats |> List.filter (fun (_, valid, _) -> valid) |> List.map (fun (_, _, text) -> (parsed text).Text)
        texts |> List.distinct |> should equal [ texts.Head ]
        texts.Head |> should startWith "lno1pqps7sjqpgtyzm3qv4uxzmtsd3jjqer9wd3hy6tsw35k7msjzfpy7nz5yqcnygrfdej82um5wf5k2"
        Bolt12.qrText (parsed texts.Head) |> should equal (texts.Head.ToUpperInvariant())

    [<Fact>]
    let ``A minimal offer asks no amount and does not expire``() =
        let offer = parsed (example "Minimal bolt12 offer")
        offer.Amount |> should equal None
        offer.Description |> should equal None
        offer.ExpiresAt |> should equal None
        offer.Network |> should equal (Some Bolt11.Bitcoin)
        Bolt12.isExpired DateTime.MaxValue offer |> should equal false

    [<Fact>]
    let ``An amount is in millisats, or in a currency's smallest unit``() =
        (parsed (example "with amount")).Amount |> should equal (Some (Bolt12.Millisats 10_000L))
        (parsed (example "with currency")).Amount |> should equal (Some (Bolt12.InCurrency ("USD", 10_000L)))

    [<Fact>]
    let ``Description, issuer, expiry and quantity are read``() =
        (parsed (example "with description (but no amount)")).Description |> should equal (Some "Test vectors")
        (parsed (example "with issuer")).Issuer |> should equal (Some "https://bolt12.org BOLT12 industries")
        let expiring = parsed (example "with expiry")
        expiring.ExpiresAt |> should equal (Some (DateTime(2034, 12, 31, 13, 30, 0, DateTimeKind.Utc)))
        Bolt12.isExpired (DateTime(2034, 12, 31, 13, 29, 59, DateTimeKind.Utc)) expiring |> should equal false
        Bolt12.isExpired (DateTime(2034, 12, 31, 13, 30, 0, DateTimeKind.Utc)) expiring |> should equal true
        (parsed (example "with quantity")).QuantityMax |> should equal (Some 5L)
        (parsed (example "with unlimited (or unknown) quantity")).QuantityMax |> should equal (Some 0L)

    [<Fact>]
    let ``The network is the chains', Bitcoin when it names none or Bitcoin among others``() =
        (parsed (example "for testnet")).Network |> should equal (Some Bolt11.Testnet)
        (parsed (example "for bitcoin or liquidv1")).Network |> should equal (Some Bolt11.Bitcoin)

    [<Fact>]
    let ``Invoices and invoice requests are not offers``() =
        let offer = example "Minimal bolt12 offer"
        Bolt12.parse (offer.Replace("lno1", "lni1")) |> should equal None
        Bolt12.parse (offer.Replace("lno1", "lnr1")) |> should equal None

type ``Offers in notes``() =

    let describe (part: Content.ContentPart) =
        match part with
        | Content.TextPart text -> $"text {text}"
        | Content.OfferPart offer -> $"offer {offer.Description}"
        | Content.InvoicePart invoice -> $"invoice {invoice.AmountMillisats}"
        | other -> $"%A{other}"

    let complete = formats |> List.pick (fun (label, _, text) -> if label = "A complete string is valid" then Some text else None)

    [<Fact>]
    let ``An offer in a note is a part of its own``() =
        Content.parseContent $"Tip me: {complete}" |> List.map describe
        |> should equal [ "text Tip me: "; "offer Some(An example description)" ]

    [<Fact>]
    let ``An offer is read with lightning: before it, in upper case, or split by +``() =
        Content.parseContent $"lightning:{complete}" |> List.map describe |> should equal [ "offer Some(An example description)" ]
        Content.parseContent (complete.ToUpperInvariant()) |> List.map describe |> should equal [ "offer Some(An example description)" ]
        let split = formats |> List.pick (fun (label, _, text) -> if label = "+ can be followed by whitespace" then Some text else None)
        Content.parseContent $"{split} thanks" |> List.map describe
        |> should equal [ "offer Some(An example description)"; "text  thanks" ]

    [<Fact>]
    let ``An offer that does not read right stays text``() =
        let mixed = complete.Substring(0, 10).ToUpperInvariant() + complete.Substring 10
        Content.parseContent mixed |> List.map describe |> should equal [ $"text {mixed}" ]
