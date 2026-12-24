module ProofOfWorkTests

open Xunit
open FsUnit.Xunit
open Nostra

let private eventId (hex: string) =
    match EventId.parse hex with
    | Ok id -> id
    | Error error -> failwith error

let private noteWithId (hex: string) (tags: Tag list) =
    let note = Event.createNote "hello" |> Event.sign (SecretKey.createNewRandom ())
    { note with Id = eventId hex; Tags = tags }

type ``Proof of work (NIP-13)``() =

    // The example of NIP-13
    [<Fact>]
    let ``Counts the zero bits an id starts with`` () =
        Event.difficulty (eventId "000000000e9d97a1ab09fc381030b346cdd7a142ad57e6df0b46dc9bef6c7e2d") |> should equal 36

    [<Fact>]
    let ``Counts the zero bits of the first byte that is not zero`` () =
        Event.difficulty (eventId ("0001" + String.replicate 60 "f")) |> should equal 15
        Event.difficulty (eventId ("80" + String.replicate 62 "0")) |> should equal 0
        Event.difficulty (eventId (String.replicate 64 "0")) |> should equal 256

    [<Fact>]
    let ``A note with a nonce tag has the difficulty of its id`` () =
        let note = noteWithId ("000f" + String.replicate 60 "a") [ Tag ("nonce", [ "776797"; "20" ]) ]
        Event.proofOfWork note |> should equal (Some 12)

    // Any id can start with zero bits by chance
    [<Fact>]
    let ``A note without a nonce tag has no proof of work`` () =
        let note = noteWithId ("000f" + String.replicate 60 "a") []
        Event.proofOfWork note |> should equal (None: int option)

    [<Fact>]
    let ``A nonce tag without zero bits is no proof of work`` () =
        let note = noteWithId ("f" + String.replicate 63 "a") [ Tag ("nonce", [ "1"; "0" ]) ]
        Event.proofOfWork note |> should equal (None: int option)
