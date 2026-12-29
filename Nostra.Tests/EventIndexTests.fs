module EventIndexTests

open System
open Xunit
open FsUnit.Xunit
open Nostra
open Nostra.Client
open Nostra.Client.Request
open Nostra.Ndk

let private alice = SecretKey.createNewRandom ()
let private bob = SecretKey.createNewRandom ()
let private keyOf = SecretKey.getPubKey
let private noon = DateTime(2026, 12, 29, 12, 0, 0, DateTimeKind.Utc)

let private eventAt (secret: SecretKey) (createdAt: DateTime) (kind: Kind) (tags: Tag list) (content: string) =
    { Event.create kind tags content with CreatedAt = createdAt } |> Event.sign secret

let private idsOf (events: Event list) = events |> List.map (fun event -> EventId.toHex event.Id)

type ``Matching an event against a filter (NIP-01)``() =

    let note = eventAt alice noon Kind.Text [ Tag ("e", [ "aa"; "wss://relay.example.com" ]); Tag ("t", [ "nostr" ]) ] "hello"

    [<Fact>]
    let ``A filter that names nothing matches every event`` () =
        Filter.matches Filter.all note |> should equal true

    [<Fact>]
    let ``Ids, authors and kinds each match one of theirs`` () =
        Filter.matches (Filter.all |> Filter.ids [ note.Id ]) note |> should equal true
        Filter.matches (Filter.all |> Filter.authors [ keyOf bob; keyOf alice ]) note |> should equal true
        Filter.matches (Filter.all |> Filter.authors [ keyOf bob ]) note |> should equal false
        Filter.matches (Filter.all |> Filter.kinds [ Kind.Reaction; Kind.Text ]) note |> should equal true
        Filter.matches (Filter.all |> Filter.kinds [ Kind.Reaction ]) note |> should equal false

    [<Fact>]
    let ``A tag matches by its first value, and every tag named must match`` () =
        Filter.matches (Filter.all |> Filter.tags [ Tag ("e", [ "bb"; "aa" ]) ]) note |> should equal true
        // The relay hint is not the tag's value
        Filter.matches (Filter.all |> Filter.tags [ Tag ("e", [ "wss://relay.example.com" ]) ]) note |> should equal false
        Filter.matches (Filter.all |> Filter.tags [ Tag ("e", [ "aa" ]); Tag ("t", [ "nostr" ]) ]) note |> should equal true
        Filter.matches (Filter.all |> Filter.tags [ Tag ("e", [ "aa" ]); Tag ("t", [ "bitcoin" ]) ]) note |> should equal false

    [<Fact>]
    let ``"#e" and "#p" match the event's ids and keys in hex`` () =
        let reaction = Event.createReaction note "" "+" |> Event.sign bob
        Filter.matches (Filter.all |> Filter.events [ note.Id ]) reaction |> should equal true
        Filter.matches (Filter.all |> Filter.referenceAuthor [ keyOf alice ]) reaction |> should equal true
        Filter.matches (Filter.all |> Filter.referenceAuthor [ keyOf bob ]) reaction |> should equal false

    [<Fact>]
    let ``Since and until include their second, in whole seconds as they are sent`` () =
        Filter.matches (Filter.all |> Filter.since noon |> Filter.until noon) note |> should equal true
        Filter.matches (Filter.all |> Filter.since (noon.AddMilliseconds 700.0)) note |> should equal true
        Filter.matches (Filter.all |> Filter.since (noon.AddSeconds 1.0)) note |> should equal false
        Filter.matches (Filter.all |> Filter.until (noon.AddSeconds -1.0)) note |> should equal false

type ``The events Ndk holds, found as filters ask``() =

    let first = eventAt alice (noon.AddMinutes -3.0) Kind.Text [ Tag ("t", [ "nostr" ]) ] "first"
    let second = eventAt bob (noon.AddMinutes -2.0) Kind.Text [ Tag ("p", [ AuthorId.toHex (keyOf alice) ]) ] "second"
    let reaction = eventAt bob (noon.AddMinutes -1.0) Kind.Reaction [ Tag ("e", [ EventId.toHex first.Id ]); Tag ("p", [ AuthorId.toHex (keyOf alice) ]) ] "+"
    // Its tags are not indexed
    let follows = eventAt bob noon Kind.Contacts [ Tag ("p", [ AuthorId.toHex (keyOf alice) ]) ] ""
    let index = EventIndex.ofList [ reaction; first; follows; second ]

    [<Fact>]
    let ``It holds each event once, newest first`` () =
        let index = index |> EventIndex.add second
        EventIndex.count index |> should equal 4
        EventIndex.toList index |> idsOf |> should equal (idsOf [ follows; reaction; second; first ])
        EventIndex.tryFind first.Id index |> Option.map _.Content |> should equal (Some "first")
        EventIndex.contains (eventAt alice noon Kind.Text [] "other").Id index |> should equal false

    [<Fact>]
    let ``An older event goes among the others by its date`` () =
        let older = eventAt alice (noon.AddMinutes -2.5) Kind.Text [] "older"
        EventIndex.add older index |> EventIndex.toList |> idsOf |> should equal (idsOf [ follows; reaction; second; older; first ])

    [<Fact>]
    let ``It finds events by author and kind, newest first, up to the limit`` () =
        EventIndex.query [ Filter.all |> Filter.authors [ keyOf bob ] |> Filter.kinds [ Kind.Text; Kind.Reaction ] ] index
        |> idsOf |> should equal (idsOf [ reaction; second ])
        EventIndex.query [ Filter.all |> Filter.authors [ keyOf bob ] |> Filter.limit 1 ] index
        |> idsOf |> should equal (idsOf [ follows ])
        EventIndex.query [ Filter.all |> Filter.authors [ SecretKey.getPubKey (SecretKey.createNewRandom ()) ] ] index
        |> should be Empty

    [<Fact>]
    let ``A filter by tag finds follow lists too, unless it leaves their kind out`` () =
        EventIndex.query [ Filter.all |> Filter.referenceAuthor [ keyOf alice ] ] index
        |> idsOf |> should equal (idsOf [ follows; reaction; second ])
        EventIndex.query [ Filter.all |> Filter.referenceAuthor [ keyOf alice ] |> Filter.kinds [ Kind.Text; Kind.Reaction ] ] index
        |> idsOf |> should equal (idsOf [ reaction; second ])

    [<Fact>]
    let ``Several filters give what any matches, each event once, each filter's limit its own`` () =
        EventIndex.query
            [ Filter.all |> Filter.ids [ first.Id; reaction.Id ]
              Filter.all |> Filter.events [ first.Id ]
              Filter.all |> Filter.kinds [ Kind.Text ] |> Filter.limit 1 ]
            index
        |> idsOf |> should equal (idsOf [ reaction; second; first ])

    [<Fact>]
    let ``It finds what a full look through the events finds, for every kind of filter`` () =
        let authors = [ alice; bob; SecretKey.createNewRandom () ]
        let kinds = [ Kind.Text; Kind.Reaction; Kind.Repost; Kind.Contacts; Kind.Article ]
        let values = [ "a"; "b"; "c" ]
        let random = Random 7
        let pick (list: 'a list) = list.[random.Next list.Length]
        let events =
            [ for i in 0 .. 119 ->
                let kind = pick kinds
                let tags =
                    [ for _ in 0 .. random.Next 3 -> Tag (pick [ "e"; "p"; "t"; "d"; "client" ], [ pick values ]) ]
                eventAt (pick authors) (noon.AddSeconds (float i)) kind tags (string i) ]
        let index = events |> List.sortBy (fun _ -> random.Next ()) |> List.fold (fun index event -> EventIndex.add event index) EventIndex.empty
        let filters =
            [ for _ in 0 .. 299 ->
                let mutable filter = Filter.all
                if random.Next 3 = 0 then filter <- filter |> Filter.authors [ for _ in 0 .. random.Next 2 -> keyOf (pick authors) ]
                if random.Next 2 = 0 then filter <- filter |> Filter.kinds [ for _ in 0 .. random.Next 2 -> pick kinds ]
                // Many authors, most unknown: looked up only when no other way holds fewer events
                if random.Next 6 = 0 then filter <- filter |> Filter.authors (keyOf (pick authors) :: [ for _ in 0 .. 20 -> keyOf (SecretKey.createNewRandom ()) ])
                if random.Next 2 = 0 then filter <- filter |> Filter.tags [ Tag (pick [ "e"; "p"; "t"; "d"; "client" ], [ for _ in 0 .. random.Next 2 -> pick values ]) ]
                if random.Next 4 = 0 then filter <- filter |> Filter.tags [ Tag (pick [ "e"; "t" ], [ pick values ]) ]
                if random.Next 5 = 0 then filter <- filter |> Filter.ids [ (pick events).Id; (pick events).Id ]
                if random.Next 4 = 0 then filter <- filter |> Filter.since (noon.AddSeconds (float (random.Next 120)))
                if random.Next 4 = 0 then filter <- filter |> Filter.until (noon.AddSeconds (float (random.Next 120)))
                if random.Next 3 = 0 then filter <- filter |> Filter.limit (random.Next 10)
                filter ]
        for filter in filters do
            let scanned = events |> List.rev |> List.filter (Filter.matches filter)
            let expected = match filter.Limit with Some limit -> List.truncate limit scanned | None -> scanned
            EventIndex.query [ filter ] index |> idsOf |> should equal (idsOf expected)

    [<Fact>]
    let ``The latest version is the newest, and of one second the lower id`` () =
        let profileA = eventAt alice noon Kind.Metadata [] """{"name":"a"}"""
        let profileB = eventAt alice noon Kind.Metadata [] """{"name":"b"}"""
        let older = eventAt alice (noon.AddMinutes -1.0) Kind.Metadata [] """{"name":"old"}"""
        let lower = if EventId.toHex profileA.Id < EventId.toHex profileB.Id then profileA else profileB
        let index = EventIndex.ofList [ older; profileA; profileB ]
        EventIndex.tryLatest Kind.Metadata (keyOf alice) "" index |> Option.map _.Content |> should equal (Some lower.Content)
        EventIndex.tryLatest Kind.Metadata (keyOf bob) "" index |> should equal None

    [<Fact>]
    let ``An addressable event's latest version is of its "d"`` () =
        let draft = eventAt alice (noon.AddMinutes -1.0) Kind.Article [ Tag ("d", [ "post" ]) ] "draft"
        let edited = eventAt alice noon Kind.Article [ Tag ("d", [ "post" ]) ] "edited"
        let other = eventAt alice (noon.AddMinutes 1.0) Kind.Article [ Tag ("d", [ "other" ]) ] "other"
        let index = EventIndex.ofList [ draft; edited; other ]
        EventIndex.tryLatest Kind.Article (keyOf alice) "post" index |> Option.map _.Content |> should equal (Some "edited")
        EventIndex.tryLatest Kind.Article (keyOf alice) "none" index |> should equal None
