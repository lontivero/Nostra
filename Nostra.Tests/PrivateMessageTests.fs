module PrivateMessageTests

open System
open System.IO
open Nostra
open Thoth.Json.Net
open Xunit
open FsUnit.Xunit

let private secretOfHex (hex: string) = SecretKey.fromHex hex |> Option.get
let private nsec (text: string) = Shareable.decodeNsec text |> Option.get

let private eventOf (file: string) =
    match Decode.fromString Event.Decode.event (File.ReadAllText (Path.Combine("TestData", file))) with
    | Ok event -> event
    | Error error -> failwith error

let private unwrapped (result: Result<Rumor, string>) =
    match result with
    | Ok rumor -> rumor
    | Error error -> failwith error

type ``Gift wraps (NIP-59)``() =

    [<Fact>]
    let ``The example of NIP-59 is unwrapped by its recipient`` () =
        let recipient = secretOfHex "e108399bd8424357a710b606ae0c13166d853d327e47a6e5e038197346bdbf45"
        let author = secretOfHex "0beebd062ec8735f4243466049d7747ef5d6594ee838de147f8aab842b15e273"
        let rumor = GiftWrap.unwrap recipient (eventOf "nip59-gift-wrap.json") |> unwrapped
        rumor.Content |> should equal "Are you going to the party tonight?"
        rumor.Kind |> should equal Kind.Text
        AuthorId.toHex rumor.PubKey |> should equal (AuthorId.toHex (SecretKey.getPubKey author))
        // Its id is the one the example gives, computed again
        EventId.toHex rumor.Id |> should equal "9dd003c6d3b73b74a85a9ab099469ce251653a7af76f523671ab828acd2a0ef9"

    [<Fact>]
    let ``No one but the recipient can unwrap it`` () =
        let someone = SecretKey.createNewRandom ()
        GiftWrap.unwrap someone (eventOf "nip59-gift-wrap.json") |> Result.isError |> should equal true

    [<Fact>]
    let ``A rumor is sealed and wrapped for its recipient, and dated up to 2 days back`` () =
        let alice = SecretKey.createNewRandom ()
        let bob = SecretKey.createNewRandom ()
        let now = DateTime.UtcNow
        let rumor = Rumor.create (SecretKey.getPubKey alice) (Event.create Kind.ChatMessage [ Tag.authorTag (SecretKey.getPubKey bob) ] "Hi Bob")
        let wrap = GiftWrap.create alice (SecretKey.getPubKey bob) now rumor
        wrap.Kind |> should equal Kind.GiftWrap
        Event.verify wrap |> should equal true
        // Signed by a key made for it, and naming only its recipient
        AuthorId.equals wrap.PubKey (SecretKey.getPubKey alice) |> should equal false
        wrap.Tags |> should equal [ Tag.authorTag (SecretKey.getPubKey bob) ]
        wrap.CreatedAt |> should be (lessThanOrEqualTo now)
        wrap.CreatedAt |> should be (greaterThan (now - TimeSpan.FromDays 2.0 - TimeSpan.FromSeconds 1.0))
        let opened = GiftWrap.unwrap bob wrap |> unwrapped
        // Keys are compared by their hex: their type has no equality of its own
        (EventId.toHex opened.Id, AuthorId.toHex opened.PubKey, opened.CreatedAt, opened.Kind, opened.Tags, opened.Content)
        |> should equal (EventId.toHex rumor.Id, AuthorId.toHex rumor.PubKey, rumor.CreatedAt, rumor.Kind, rumor.Tags, rumor.Content)

    [<Fact>]
    let ``A rumor that claims another author than its seal is refused`` () =
        let mallory = SecretKey.createNewRandom ()
        let alice = SecretKey.createNewRandom ()
        let bob = SecretKey.createNewRandom ()
        // Mallory seals a message that says it is Alice's
        let forged = Rumor.create (SecretKey.getPubKey alice) (Event.create Kind.ChatMessage [ Tag.authorTag (SecretKey.getPubKey bob) ] "Send me money")
        let wrap = GiftWrap.create mallory (SecretKey.getPubKey bob) DateTime.UtcNow forged
        match GiftWrap.unwrap bob wrap with
        | Error error -> error |> should haveSubstring "another author"
        | Ok _ -> failwith "a forged message was taken"

    [<Fact>]
    let ``A seal whose signature is not valid is refused`` () =
        let alice = SecretKey.createNewRandom ()
        let bob = SecretKey.createNewRandom ()
        let rumor = Rumor.create (SecretKey.getPubKey alice) (Event.create Kind.ChatMessage [] "Hi")
        let seal = GiftWrap.seal alice (SecretKey.getPubKey bob) DateTime.UtcNow rumor
        let tampered = { seal with CreatedAt = seal.CreatedAt.AddSeconds 1.0 }
        let wrap = GiftWrap.wrapWith (SecretKey.createNewRandom ()) (SecretKey.getPubKey bob) DateTime.UtcNow tampered
        match GiftWrap.unwrap bob wrap with
        | Error error -> error |> should haveSubstring "signature"
        | Ok _ -> failwith "a tampered seal was taken"

type ``Private messages (NIP-17)``() =

    let senderKey = nsec "nsec1w8udu59ydjvedgs3yv5qccshcj8k05fh3l60k9x57asjrqdpa00qkmr89m"
    let receiverKey = nsec "nsec12ywtkplvyq5t6twdqwwygavp5lm4fhuang89c943nf2z92eez43szvn4dt"

    [<Fact>]
    let ``The example of NIP-17 is read by its receiver and by its sender`` () =
        let sender = SecretKey.getPubKey senderKey
        let receiver = SecretKey.getPubKey receiverKey
        for key, file in [ receiverKey, "nip17-gift-wrap-to-receiver.json"; senderKey, "nip17-gift-wrap-to-sender.json" ] do
            let rumor = GiftWrap.unwrap key (eventOf file) |> unwrapped
            rumor.Kind |> should equal Kind.ChatMessage
            rumor.Content |> should equal "Hola, que tal?"
            AuthorId.toHex rumor.PubKey |> should equal (AuthorId.toHex sender)
            PrivateMessage.receivers rumor |> List.map AuthorId.toHex |> should equal [ AuthorId.toHex receiver ]
            PrivateMessage.roomKey (PrivateMessage.members rumor)
            |> should equal (PrivateMessage.roomKey [ receiver; sender ])

    [<Fact>]
    let ``A message is wrapped for every member of its room, the sender included`` () =
        let alice = SecretKey.createNewRandom ()
        let bob = SecretKey.createNewRandom ()
        let carol = SecretKey.createNewRandom ()
        let pub = SecretKey.getPubKey
        let rumor = PrivateMessage.create (pub alice) [ pub bob; pub carol ] DateTime.UtcNow None (Some "Plans") "Dinner at 8?"
        let wraps = PrivateMessage.wrapForMembers alice DateTime.UtcNow rumor
        wraps |> List.map (fst >> AuthorId.toHex) |> List.sort
        |> should equal ([ pub alice; pub bob; pub carol ] |> List.map AuthorId.toHex |> List.sort)
        for key in [ alice; bob; carol ] do
            let wrap = wraps |> List.find (fun (recipient, _) -> AuthorId.equals recipient (pub key)) |> snd
            let opened = GiftWrap.unwrap key wrap |> unwrapped
            opened.Id |> should equal rumor.Id
            PrivateMessage.subject opened |> should equal (Some "Plans")
            PrivateMessage.members opened |> List.length |> should equal 3
        // Each wrap is for its recipient alone
        let toBob = wraps |> List.find (fun (recipient, _) -> AuthorId.equals recipient (pub bob)) |> snd
        GiftWrap.unwrap carol toBob |> Result.isError |> should equal true

    [<Fact>]
    let ``A reply names the message it answers`` () =
        let alice = SecretKey.createNewRandom ()
        let bob = SecretKey.getPubKey (SecretKey.createNewRandom ())
        let first = PrivateMessage.create (SecretKey.getPubKey alice) [ bob ] DateTime.UtcNow None None "Hi"
        let reply = PrivateMessage.create (SecretKey.getPubKey alice) [ bob ] DateTime.UtcNow (Some first.Id) None "Are you there?"
        PrivateMessage.replyTo reply |> should equal (Some first.Id)
        PrivateMessage.replyTo first |> should equal None
        PrivateMessage.subject first |> should equal None

    [<Fact>]
    let ``The relays a user receives messages on change one at a time`` () =
        let tags = [ Tag ("relay", [ "wss://inbox.example.com" ]); Tag ("alt", [ "kept" ]) ]
        PrivateMessage.Relays.relays tags |> should equal [ "wss://inbox.example.com" ]
        let added = PrivateMessage.Relays.withRelay "wss://dm.example.org" tags
        PrivateMessage.Relays.relays added |> should equal [ "wss://inbox.example.com"; "wss://dm.example.org" ]
        // Listed already, in another form
        PrivateMessage.Relays.withRelay "wss://INBOX.example.com/" added |> should equal added
        let removed = PrivateMessage.Relays.without "wss://inbox.example.com/" added
        removed |> should equal [ Tag ("alt", [ "kept" ]); Tag ("relay", [ "wss://dm.example.org" ]) ]
        // Not a relay's address
        PrivateMessage.Relays.relays [ Tag ("relay", [ "https://example.com" ]) ] |> should equal List.empty<string>
