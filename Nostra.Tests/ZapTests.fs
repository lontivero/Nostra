module ZapTests

open Xunit
open FsUnit.Xunit
open Nostra

let private sender = SecretKey.createNewRandom ()
let private payee = SecretKey.createNewRandom () |> SecretKey.getPubKey
// The payee's Lightning server signs the receipts
let private server = SecretKey.createNewRandom ()

let private note = Event.createNote "worth a zap" |> Event.sign (SecretKey.createNewRandom ())

// 2,121 sats: the prefix of a note's invoice (see Bolt11Tests), its data cut short
let private invoice = "lnbc21210n1p4n9kngpp5qe6cysjzfccfx6h8nwryyttdhuwgktx0e9ga58wj4en0wz7ytrpq"

let private request (comment: string) (amountMillisats: string option) =
    Event.create Kind.ZapRequest
        [ Tag ("p", [ AuthorId.toHex payee ])
          match amountMillisats with
          | Some amount -> Tag ("amount", [ amount ])
          | None -> () ]
        comment
    |> Event.sign sender

let private receipt (tags: Tag list) =
    Event.create Kind.ZapReceipt (Tag ("p", [ AuthorId.toHex payee ]) :: tags) "" |> Event.sign server

type ``Lightning amounts read from the prefix``() =

    [<Fact>]
    let ``An invoice's amount is its prefix's, in millisats`` () =
        Bolt11.amountMillisats invoice |> should equal (Some 2_121_000L)
        Bolt11.amountMillisats "lnbc2500u1pvjluez" |> should equal (Some 250_000_000L)
        Bolt11.amountMillisats "lnbc10p1pvjluez" |> should equal (Some 1L)
        Bolt11.amountMillisats ("lightning:" + invoice.ToUpperInvariant()) |> should equal (Some 2_121_000L)

    [<Fact>]
    let ``No amount is read where the prefix names none, or is no invoice's`` () =
        for text in [ "lnbc1pvjluez"; "lnbc11p1pvjluez"; "lnbc021210n1pvjluez"; "lnsb21210n1pvjluez"; "nostr"; "" ] do
            Bolt11.amountMillisats text |> should equal (None: int64 option)

type ``Zap receipts (NIP-57)``() =

    [<Fact>]
    let ``A receipt says who paid, how much, what they wrote and for what`` () =
        let zap =
            Zap.ofReceipt (receipt [
                Tag ("e", [ EventId.toHex note.Id ])
                Tag ("bolt11", [ invoice ])
                Tag ("description", [ Event.serialize (request "Great note" (Some "2121000")) ]) ])
        zap.Sender |> Option.map AuthorId.toHex |> should equal (Some (AuthorId.toHex (SecretKey.getPubKey sender)))
        zap.AmountMillisats |> should equal (Some 2_121_000L)
        zap.Comment |> should equal "Great note"
        zap.Event |> Option.map EventId.toHex |> should equal (Some (EventId.toHex note.Id))

    [<Fact>]
    let ``Without an amount in the invoice, the one the request asked for counts`` () =
        let zap =
            Zap.ofReceipt (receipt [
                Tag ("bolt11", [ "lnbc1pvjluez" ])
                Tag ("description", [ Event.serialize (request "" (Some "5000")) ]) ])
        zap.AmountMillisats |> should equal (Some 5_000L)
        // A zap of the profile names no event
        zap.Event |> should equal (None: EventId option)

    [<Fact>]
    let ``A receipt without a request that reads has no sender nor comment`` () =
        let zap = Zap.ofReceipt (receipt [ Tag ("bolt11", [ invoice ]); Tag ("description", [ "not an event" ]) ])
        zap.Sender |> should equal (None: AuthorId option)
        zap.Comment |> should equal ""
        zap.AmountMillisats |> should equal (Some 2_121_000L)
        Zap.ofReceipt (receipt []) |> _.AmountMillisats |> should equal (None: int64 option)

    [<Fact>]
    let ``A zap of an article names it by its address, the receipt's or else its request's`` () =
        let author = SecretKey.createNewRandom ()
        let article = Event.create Kind.Article [ Tag ("d", [ "my-article" ]) ] "# Title" |> Event.sign author
        let written = $"30023:{(AuthorId.toHex (SecretKey.getPubKey author)).ToUpperInvariant()}:my-article"
        let byReceipt = Zap.ofReceipt (receipt [ Tag ("bolt11", [ invoice ]); Tag ("a", [ written ]) ])
        let requested = Event.create Kind.ZapRequest [ Tag ("p", [ AuthorId.toHex payee ]); Tag ("a", [ written ]) ] "" |> Event.sign sender
        let byRequest = Zap.ofReceipt (receipt [ Tag ("bolt11", [ invoice ]); Tag ("description", [ Event.serialize requested ]) ])
        // Read as Event.address writes it, and without an "e" tag
        byReceipt.Address |> should equal (Event.addressOf article)
        byReceipt.Event |> should equal (None: EventId option)
        byRequest.Address |> should equal (Event.addressOf article)
        Zap.ofReceipt (receipt [ Tag ("e", [ EventId.toHex note.Id ]) ]) |> _.Address |> should equal (None: string option)
