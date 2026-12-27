module AuthenticationTests

open System
open Xunit
open FsUnit.Xunit
open Nostra
open Nostra.Client

type ``Logins on relays (NIP-42)``() =

    [<Fact>]
    let ``A login names the relay and answers its challenge`` () =
        let secret = SecretKey.createNewRandom ()
        let login = Event.createAuthentication (Uri "wss://relay.example.com") "a challenge" |> Event.sign secret

        login.Kind |> should equal Kind.ClientAuthentication
        int login.Kind |> should equal 22242
        login.Tags |> should equal [ Tag ("relay", [ "wss://relay.example.com/" ]); Tag ("challenge", [ "a challenge" ]) ]
        login.Content |> should equal ""
        Event.verify login |> should equal true

    [<Fact>]
    let ``A login is not published but sent in an AUTH message`` () =
        let login = Event.createAuthentication (Uri "wss://relay.example.com") "c" |> Event.sign (SecretKey.createNewRandom ())

        Request.serialize (Request.CMAuth login) |> should equal $"""["AUTH",{Event.serialize login}]"""

    [<Fact>]
    let ``A relay's challenge is read from its AUTH message`` () =
        Response.deserialize """["AUTH","challenge-1234"]""" |> should equal (Ok (Response.RMAuth "challenge-1234") : Result<Response.RelayMessage, string>)
