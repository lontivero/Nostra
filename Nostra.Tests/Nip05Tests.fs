module Nip05Tests

open System
open System.Net
open Xunit
open FsUnit.Xunit
open Nostra
open FakeHttp

let private key = "c5fadeb5d90d68baffc631455a07ca340ccf1e31110955e16d45eb5f87147cd9"

let private bob = { Nip05.Name = "bob"; Nip05.Domain = "example.com" }

let private lookup (answer: Request -> Answer) =
    let client, requests = client (TimeSpan.FromMilliseconds 300.0) answer
    Nip05.lookup client bob |> Async.RunSynchronously, List.ofSeq requests

type ``NIP-05 addresses``() =

    [<Fact>]
    let ``An address is read in lowercase, with "@" before it or not`` () =
        Nip05.parse "Bob@Example.com" |> should equal (Some bob)
        Nip05.parse "  @bob@example.com " |> should equal (Some bob)
        Nip05.parse "_@example.com" |> should equal (Some { Nip05.Name = "_"; Nip05.Domain = "example.com" })
        Nip05.parse "bob@relay.example.com:8443" |> Option.map Nip05.text |> should equal (Some "bob@relay.example.com:8443")

    [<Fact>]
    let ``Text that is no address is not read`` () =
        for text in [ ""; "bob"; "@bob"; "bob@localhost"; "@example.com"; "bob@.com"; "bob@example."; "bob smith@example.com"
                      "bob@example.com@other.com"; "bob@example.com/path"; "bob@example.com?name=alice"; "bob@user:pass@example.com" ] do
            Nip05.parse text |> should equal (None: Nip05.Address option)

    [<Fact>]
    let ``The domain is asked at its well-known address, the name escaped`` () =
        Nip05.url bob |> string |> should equal "https://example.com/.well-known/nostr.json?name=bob"
        Nip05.url { bob with Name = "bob+nostr" } |> _.AbsoluteUri |> should equal "https://example.com/.well-known/nostr.json?name=bob%2Bnostr"

    [<Fact>]
    let ``The answer gives the name its key, regardless of case`` () =
        Nip05.keyIn bob $"""{{"names":{{"bob":"{key}"}}}}""" |> Result.map AuthorId.toHex |> should equal (Ok key: Result<string, string>)
        Nip05.keyIn bob $"""{{"names":{{"Bob":"{key.ToUpperInvariant()}"}},"relays":{{}}}}""" |> Result.map AuthorId.toHex |> should equal (Ok key: Result<string, string>)

    [<Fact>]
    let ``An answer without the name, or without a key for it, is refused`` () =
        Nip05.keyIn bob $"""{{"names":{{"alice":"{key}"}}}}""" |> should equal (Error "example.com does not know bob": Result<AuthorId, string>)
        Nip05.keyIn bob """{"names":{"bob":"not a key"}}""" |> should equal (Error "example.com gives bob something that is not a public key": Result<AuthorId, string>)
        Nip05.keyIn bob """{"names":{"bob":42}}""" |> should equal (Error "example.com gives bob something that is not a public key": Result<AuthorId, string>)
        Nip05.keyIn bob "<html>Not found</html>" |> should equal (Error "example.com answered with something that is not a NIP-05 document": Result<AuthorId, string>)

    [<Fact>]
    let ``A lookup asks the domain, with the app's User-Agent`` () =
        let found, requests = lookup (fun _ -> Respond (HttpStatusCode.OK, $"""{{"names":{{"bob":"{key}"}}}}"""))
        found |> Result.map AuthorId.toHex |> should equal (Ok key: Result<string, string>)
        requests |> List.map _.Url.AbsoluteUri |> should equal [ "https://example.com/.well-known/nostr.json?name=bob" ]
        requests |> List.map _.UserAgent |> should equal [ Client.userAgent ]

    // NIP-05: "Fetchers MUST ignore any HTTP redirects"
    [<Fact>]
    let ``A redirection is not followed`` () =
        let refusal = Error "example.com sent the request elsewhere, which NIP-05 does not follow": Result<AuthorId, string>
        let followed, _ =
            lookup (fun _ -> AnsweredFrom (Uri "https://elsewhere.com/.well-known/nostr.json?name=bob", HttpStatusCode.OK, $"""{{"names":{{"bob":"{key}"}}}}"""))
        followed |> should equal refusal
        let notFollowed, _ = lookup (fun _ -> Respond (HttpStatusCode.MovedPermanently, ""))
        notFollowed |> should equal refusal

    [<Fact>]
    let ``A domain that refuses or does not answer says so`` () =
        lookup (fun _ -> Respond (HttpStatusCode.NotFound, "")) |> fst |> should equal (Error "example.com answered 404 Not Found": Result<AuthorId, string>)
        lookup (fun _ -> Never) |> fst |> should equal (Error "example.com did not answer in time": Result<AuthorId, string>)
