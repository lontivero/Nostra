module ClientTagTests

open Xunit
open FsUnit.Xunit
open Nostra

let private app = SecretKey.getPubKey (SecretKey.createNewRandom ())

type ``Client tags (NIP-89)``() =

    [<Fact>]
    let ``An app known by its name alone writes its name, and is read without handler information`` () =
        let tag = ClientTag.create "Nostra"
        tag |> should equal (Tag ("client", [ "Nostra" ]))
        ClientTag.ofTags [ Tag ("p", [ AuthorId.toHex app ]); tag ]
        |> should equal (Some ({ Name = "Nostra"; Handler = None; Relay = None }: ClientTag.Client))

    [<Fact>]
    let ``The address of the app's handler information and its relay are read`` () =
        // NIP-89's example
        let tags = [ Tag ("client", [ "My Client"; $"31990:{AuthorId.toHex app}:app1"; "wss://relay1" ]) ]
        match ClientTag.ofTags tags with
        | Some client ->
            client.Name |> should equal "My Client"
            client.Handler |> Option.map (fun (kind, author, identifier) -> int kind, AuthorId.toHex author, identifier)
            |> should equal (Some (31990, AuthorId.toHex app, "app1"))
            client.Relay |> should equal (Some "wss://relay1")
        | None -> failwith "the client tag was not read"

    [<Fact>]
    let ``A tag without a name says nothing, and an address that is none names no handler nor relay`` () =
        ClientTag.ofTags [ Tag ("client", [ " " ]); Tag ("client", []) ] |> should equal (None: ClientTag.Client option)
        ClientTag.ofTags [ Tag ("client", [ " Damus "; "not an address"; "wss://relay1" ]) ]
        |> should equal (Some ({ Name = "Damus"; Handler = None; Relay = None }: ClientTag.Client))

    [<Fact>]
    let ``Replacing leaves the app's tag alone, last, and keeps the other tags in their order`` () =
        let tags = [ Tag ("p", [ AuthorId.toHex app ]); Tag ("client", [ "Other" ]); Tag ("t", [ "nostr" ]); Tag ("client", [ "Another" ]) ]
        ClientTag.replace (Some (ClientTag.create "Nostra")) tags
        |> should equal [ Tag ("p", [ AuthorId.toHex app ]); Tag ("t", [ "nostr" ]); Tag ("client", [ "Nostra" ]) ]

    [<Fact>]
    let ``Without a tag of its own, an event published again names no app`` () =
        let tags = [ Tag ("r", [ "wss://relay.example.com" ]); Tag ("client", [ "Other" ]) ]
        ClientTag.replace None tags |> should equal [ Tag ("r", [ "wss://relay.example.com" ]) ]
