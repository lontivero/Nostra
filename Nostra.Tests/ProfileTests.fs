module ProfileTests

open Xunit
open FsUnit.Xunit
open Thoth.Json.Net
open Nostra

let private decode (json: string) =
    match Decode.fromString Profile.Decode.profile json with
    | Ok profile -> profile
    | Error error -> failwith error

type ``Profile decoding``() =

    [<Fact>]
    let ``Decodes a profile with all common fields`` () =
        let profile = decode """{"name":"alice","about":"hi","picture":"https://example.com/a.jpg"}"""
        (profile.Name, profile.About, profile.Picture) |> should equal ("alice", "hi", "https://example.com/a.jpg")

    // NIP-01 makes every field optional: profiles without "about" were dropped
    [<Fact>]
    let ``Decodes a profile without about`` () =
        let profile = decode """{"display_name":".","name":".","picture":"https://example.com/a.jpg"}"""
        (profile.Name, profile.About, profile.Picture) |> should equal (".", "", "https://example.com/a.jpg")

    [<Fact>]
    let ``Decodes a profile without any common field`` () =
        let profile = decode """{"display_name":"bob"}"""
        (profile.Name, profile.About, profile.Picture) |> should equal ("", "", "")
        Profile.displayName profile |> should equal (Some "bob")

    [<Fact>]
    let ``Reads null fields as empty`` () =
        let profile = decode """{"name":null,"about":null,"picture":null}"""
        (profile.Name, profile.About, profile.Picture) |> should equal ("", "", "")

    [<Fact>]
    let ``Reads fields that are not strings as empty`` () =
        let profile = decode """{"name":"carol","about":42,"picture":{"url":"https://example.com/c.jpg"}}"""
        (profile.Name, profile.About, profile.Picture) |> should equal ("carol", "", "")

    [<Fact>]
    let ``Keeps the other fields`` () =
        let profile = decode """{"name":"dave","lud16":"dave@example.com","scruple_mints":[{"url":"https://mint.example.com"}]}"""
        profile.Additional |> List.map fst |> should equal [ "lud16"; "scruple_mints" ]
        Profile.lud16 profile |> should equal (Some "dave@example.com")

    // "banner" was dropped with the common fields, and never decoded as one
    [<Fact>]
    let ``Keeps the banner`` () =
        let profile = decode """{"name":"erin","banner":"https://example.com/b.jpg"}"""
        Profile.banner profile |> should equal (Some "https://example.com/b.jpg")
