module RelayInformationTests

open Xunit
open FsUnit.Xunit
open Nostra

// A fee in msats, for any time
let private msats amount kinds : RelayInformation.Fee = { Amount = amount; Unit = "msats"; Period = None; Kinds = kinds }

let private parse (json: string) =
    match RelayInformation.parse json with
    | Ok document -> document
    | Error error -> failwith error

type ``Relay information documents (NIP-11)``() =

    // The document nos.lol sends
    [<Fact>]
    let ``Reads a relay's document`` () =
        let document =
            parse """{"description":"Generally accepts notes, except spammy ones.","icon":"https://nos.lol/favicon.ico","limitation":{"max_limit":500,"max_message_length":131072,"max_subscriptions":200},"name":"nos.lol","negentropy":1,"pubkey":"c5fadeb5d90d68baffc631455a07ca340ccf1e31110955e16d45eb5f87147cd9","software":"git+https://github.com/hoytech/strfry.git","supported_nips":[1,2,4,9,11,28,40,42,45,70,77],"terms_of_service":"https://wikifreedia.xyz/nos.lol/","version":"1.1.3-14-gae45ded"}"""
        document.Name |> should equal (Some "nos.lol")
        document.Icon |> should equal (Some "https://nos.lol/favicon.ico")
        document.Pubkey |> should equal (Some "c5fadeb5d90d68baffc631455a07ca340ccf1e31110955e16d45eb5f87147cd9")
        document.SupportedNips |> should equal [ 1; 2; 4; 9; 11; 28; 40; 42; 45; 70; 77 ]
        document.Version |> should equal (Some "1.1.3-14-gae45ded")
        document.TermsOfService |> should equal (Some "https://wikifreedia.xyz/nos.lol/")
        document.Limitation |> should equal [ "max_limit", RelayInformation.Number 500L; "max_message_length", RelayInformation.Number 131072L; "max_subscriptions", RelayInformation.Number 200L ]
        document.Contact |> should equal (None: string option)

    // From nostr.wine's
    [<Fact>]
    let ``Reads fees, flags, countries and languages`` () =
        let document =
            parse """{"fees":{"admission":[{"amount":18888000,"unit":"msats"}],"publication":[{"kinds":[4],"amount":100,"unit":"msats"}]},"language_tags":["*"],"relay_countries":["*"],"limitation":{"auth_required":false,"payment_required":true},"payments_url":"https://nostr.wine/invoices"}"""
        document.Fees |> should equal [
            "admission", [ msats 18888000L [] ]
            "publication", [ msats 100L [ 4 ] ] ]
        document.Limitation |> should equal [ "auth_required", RelayInformation.Flag false; "payment_required", RelayInformation.Flag true ]
        document.Countries |> should equal [ "*" ]
        document.Languages |> should equal [ "*" ]
        document.PaymentsUrl |> should equal (Some "https://nostr.wine/invoices")

    // As a Nostra relay sends them
    [<Fact>]
    let ``Leaves out empty text and null limits`` () =
        let document = parse """{"name":"Wasabi Relay","terms_of_service":"","limitation":{"max_filters":10,"created_at_lower_limit":null}}"""
        document.TermsOfService |> should equal (None: string option)
        document.Limitation |> should equal [ "max_filters", RelayInformation.Number 10L ]

    [<Fact>]
    let ``Leaves out what cannot be read`` () =
        let document = parse """{"name":5,"supported_nips":[1,"11","eleven",null],"limitation":"none","fees":{"admission":[{"unit":"sats"}]}}"""
        document.Name |> should equal (None: string option)
        document.SupportedNips |> should equal [ 1; 11 ]
        document.Limitation |> should be Empty
        document.Fees |> should equal [ "admission", ([]: RelayInformation.Fee list) ]

    [<Fact>]
    let ``Is not read from what is not an object`` () =
        RelayInformation.parse "<html></html>" |> Result.isError |> should equal true
        RelayInformation.parse "[1,2]" |> Result.isError |> should equal true

    [<Fact>]
    let ``A relay's document is at its address over http`` () =
        RelayInformation.documentUrl "wss://nos.lol" |> Option.map string |> should equal (Some "https://nos.lol/")
        RelayInformation.documentUrl "ws://localhost:8080/nostr" |> Option.map string |> should equal (Some "http://localhost:8080/nostr")
        RelayInformation.documentUrl "https://nos.lol" |> should equal (None: System.Uri option)
        RelayInformation.documentUrl "nos.lol" |> should equal (None: System.Uri option)

    [<Fact>]
    let ``A relay is known however its address is written`` () =
        RelayInformation.normalizeUrl "wss://Nos.lol/" |> should equal "wss://nos.lol"
        RelayInformation.normalizeUrl " wss://nos.lol " |> should equal "wss://nos.lol"
        RelayInformation.normalizeUrl "wss://relay.example.com:443/" |> should equal "wss://relay.example.com"
        RelayInformation.normalizeUrl "wss://relay.example.com:4848/inbox/" |> should equal "wss://relay.example.com:4848/inbox"

type ``Asking a relay for its document (NIP-11)``() =

    let fetch (relay: string) (answer: FakeHttp.Request -> FakeHttp.Answer) =
        let client, requests = FakeHttp.client (System.TimeSpan.FromMilliseconds 300.0) answer
        RelayInformation.fetch client relay |> Async.RunSynchronously, List.ofSeq requests

    [<Fact>]
    let ``The document comes with its JSON as the relay wrote it`` () =
        let json = """{"name":"nos.lol","supported_nips":[1,11]}"""
        let fetched, _ = fetch "wss://nos.lol" (fun _ -> FakeHttp.Respond (System.Net.HttpStatusCode.OK, json))
        fetched |> Result.map (fun (document, written) -> document.Name, written) |> should equal (Ok (Some "nos.lol", json): Result<string option * string, string>)

    // nostr.wine answered 403 to a request without a User-Agent
    [<Fact>]
    let ``The request accepts a relay document and names the app`` () =
        let _, requests = fetch "wss://nos.lol" (fun _ -> FakeHttp.Respond (System.Net.HttpStatusCode.OK, "{}"))
        requests |> List.map (fun request -> request.Url.AbsoluteUri, request.Accept, request.UserAgent)
        |> should equal [ "https://nos.lol/", "application/nostr+json", Client.userAgent ]

    [<Fact>]
    let ``What goes wrong is said`` () =
        let failure relay answer = fetch relay answer |> fst |> Result.map ignore
        failure "https://nos.lol" (fun _ -> FakeHttp.Never) |> should equal (Error "its address is not a relay's (wss:// or ws://)": Result<unit, string>)
        failure "wss://nos.lol" (fun _ -> FakeHttp.Respond (System.Net.HttpStatusCode.Forbidden, "")) |> should equal (Error "it answered 403 Forbidden": Result<unit, string>)
        failure "wss://nos.lol" (fun _ -> FakeHttp.Respond (System.Net.HttpStatusCode.OK, "<html></html>"))
        |> should equal (Error "it answered with something that is not a relay information document": Result<unit, string>)
        failure "wss://nos.lol" (fun _ -> FakeHttp.Never) |> should equal (Error "it did not answer in time": Result<unit, string>)
