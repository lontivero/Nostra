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

type ``Profile fields``() =

    [<Fact>]
    let ``Reads the fields that hold text`` () =
        let fields = Profile.Fields.read """{"name":"alice","about":null,"nip05_valid":true,"lud16":"alice@example.com"}"""
        fields |> should equal (Map [ "name", "alice"; "lud16", "alice@example.com" ])
        Profile.Fields.text "about" fields |> should equal ""

    [<Fact>]
    let ``Reads no fields from content that is not an object`` () =
        Profile.Fields.read "" |> should equal Map.empty<string, string>
        Profile.Fields.read "[1,2]" |> should equal Map.empty<string, string>
        Profile.Fields.read "{not json" |> should equal Map.empty<string, string>

    // A client's own fields must survive a profile published again from here
    [<Fact>]
    let ``Keeps the other fields and their order`` () =
        let content = """{"name":"bob","pubkey_hint":42,"about":"hi","scruple_mints":[{"url":"https://mint.example.com"}],"birthday":{"year":1990}}"""
        Profile.Fields.withChanges [ "about", "hello" ] content
        |> should equal """{"name":"bob","pubkey_hint":42,"about":"hello","scruple_mints":[{"url":"https://mint.example.com"}],"birthday":{"year":1990}}"""

    [<Fact>]
    let ``Adds a field the profile lacks at the end`` () =
        Profile.Fields.withChanges [ "banner", "https://example.com/b.jpg" ] """{"name":"carol"}"""
        |> should equal """{"name":"carol","banner":"https://example.com/b.jpg"}"""

    [<Fact>]
    let ``Takes out a field set to nothing`` () =
        Profile.Fields.withChanges [ "website", "" ] """{"name":"dave","website":"https://dave.example.com"}"""
        |> should equal """{"name":"dave"}"""

    [<Fact>]
    let ``Changes the deprecated fields along with theirs`` () =
        Profile.Fields.withChanges [ "display_name", "Erin E."; "name", "erin" ] """{"displayName":"Erin","username":"e","display_name":"Erin"}"""
        |> should equal """{"displayName":"Erin E.","username":"erin","display_name":"Erin E.","name":"erin"}"""

    [<Fact>]
    let ``Adds no deprecated field the profile lacks`` () =
        Profile.Fields.withChanges [ "display_name", "Frank" ] "{}"
        |> should equal """{"display_name":"Frank"}"""

    // Read as dates or doubles, they would be written back otherwise
    [<Fact>]
    let ``Writes dates and numbers back as they were`` () =
        let content = """{"since":"2024-01-02T03:04:05Z","ratio":1.50,"id":123456789012345678901234567890}"""
        Profile.Fields.withChanges [ "name", "gina" ] content
        |> should equal """{"since":"2024-01-02T03:04:05Z","ratio":1.50,"id":123456789012345678901234567890,"name":"gina"}"""

    [<Fact>]
    let ``Replaces content that is not an object`` () =
        Profile.Fields.withChanges [ "name", "hal" ] "not json" |> should equal """{"name":"hal"}"""

    [<Fact>]
    let ``Keeps text that is not ASCII as it is`` () =
        Profile.Fields.withChanges [ "about", "café ☕ \"quoted\"" ] "{}"
        |> should equal """{"about":"café ☕ \"quoted\""}"""
