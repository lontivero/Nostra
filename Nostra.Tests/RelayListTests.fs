module RelayListTests

open Xunit
open FsUnit.Xunit
open Nostra

type ``Relay lists (NIP-65)``() =

    [<Fact>]
    let ``Reads the relays a list names and how they are used, in order`` () =
        let tags = [
            Tag ("r", [ "wss://both.example.com" ])
            Tag ("r", [ "wss://read.example.com"; "read" ])
            Tag ("client", [ "someone" ])
            Tag ("r", [ "wss://write.example.com/"; "write" ]) ]

        RelayList.relays tags
        |> should equal [
            { RelayList.Url = "wss://both.example.com"; RelayList.Usage = ReadWrite }
            { RelayList.Url = "wss://read.example.com"; RelayList.Usage = ReadOnly }
            { RelayList.Url = "wss://write.example.com/"; RelayList.Usage = WriteOnly } ]

    [<Fact>]
    let ``Leaves out what is not a websocket address and a relay named twice`` () =
        let tags = [
            Tag ("r", [ "https://example.com" ])
            Tag ("r", [ "not an address" ])
            Tag ("r", [ "wss://relay.example.com"; "read" ])
            Tag ("r", [ "WSS://Relay.Example.com/" ]) ]

        RelayList.relays tags |> should equal [ { RelayList.Url = "wss://relay.example.com"; RelayList.Usage = ReadOnly } ]

    [<Fact>]
    let ``Changing how a relay is used changes its tag where it is and drops its other tags`` () =
        let tags = [
            Tag ("r", [ "wss://a.example.com/"; "read" ])
            Tag ("r", [ "wss://b.example.com" ])
            Tag ("r", [ "wss://A.example.com"; "write" ]) ]

        RelayList.withRelay "wss://a.example.com" ReadWrite tags
        |> should equal [ Tag ("r", [ "wss://a.example.com/" ]); Tag ("r", [ "wss://b.example.com" ]) ]

    [<Fact>]
    let ``Adding a relay puts its tag last, with its marker`` () =
        let tags = [ Tag ("r", [ "wss://a.example.com" ]) ]

        RelayList.withRelay "wss://b.example.com" WriteOnly tags
        |> should equal (tags @ [ Tag ("r", [ "wss://b.example.com"; "write" ]) ])
        RelayList.contains "wss://B.example.com/" (RelayList.withRelay "wss://b.example.com" ReadOnly tags) |> should be True

    [<Fact>]
    let ``Removing a relay removes all its tags and keeps the rest`` () =
        let tags = [
            Tag ("r", [ "wss://a.example.com" ])
            Tag ("client", [ "someone" ])
            Tag ("r", [ "wss://a.example.com/"; "read" ]) ]

        RelayList.without "wss://a.example.com" tags |> should equal [ Tag ("client", [ "someone" ]) ]

    [<Fact>]
    let ``Reads a relay's address as typed`` () =
        RelayList.parseUrl " relay.example.com " |> should equal (Some "wss://relay.example.com")
        RelayList.parseUrl "wss://Relay.Example.com/" |> should equal (Some "wss://relay.example.com")
        RelayList.parseUrl "ws://localhost:7777" |> should equal (Some "ws://localhost:7777")
        RelayList.parseUrl "wss://relay.example.com/inbox" |> should equal (Some "wss://relay.example.com/inbox")
        RelayList.parseUrl "https://relay.example.com" |> should equal None
        RelayList.parseUrl "hello" |> should equal None
        RelayList.parseUrl "" |> should equal None

type ``Search relays (NIP-51, NIP-50)``() =

    [<Fact>]
    let ``A list of search relays is kind 10007 with a relay tag for each`` () =
        let list = RelayTags.createEvent Kind.SearchRelays [ "wss://search.example.com"; "wss://nostr.example.org" ]
        list.Kind |> should equal Kind.SearchRelays
        int list.Kind |> should equal 10007
        list.Tags |> should equal [ Tag ("relay", [ "wss://search.example.com" ]); Tag ("relay", [ "wss://nostr.example.org" ]) ]

    [<Fact>]
    let ``Changing the list keeps its other tags`` () =
        let tags = [ Tag ("relay", [ "wss://search.example.com" ]); Tag ("alt", [ "Search relays" ]) ]
        let added = RelayTags.withRelay "wss://nostr.example.org" tags
        RelayTags.relays added |> should equal [ "wss://search.example.com"; "wss://nostr.example.org" ]
        RelayTags.withRelay "wss://SEARCH.example.com/" added |> should equal added
        RelayTags.without "wss://search.example.com/" added
        |> should equal [ Tag ("alt", [ "Search relays" ]); Tag ("relay", [ "wss://nostr.example.org" ]) ]

    [<Fact>]
    let ``A filter sends what it searches for in its search field`` () =
        let filter = Client.Request.Filter.all |> Client.Request.Filter.kinds [ Kind.Text ] |> Client.Request.Filter.search "best client" |> Client.Request.Filter.limit 20
        Client.Request.Filter.Encode.filter filter
        |> Thoth.Json.Net.Encode.toString 0
        |> should equal """{"search":"best client","limit":20,"kinds":[1]}"""
        Client.Request.Filter.Encode.filter Client.Request.Filter.all |> Thoth.Json.Net.Encode.toString 0 |> should equal "{}"
