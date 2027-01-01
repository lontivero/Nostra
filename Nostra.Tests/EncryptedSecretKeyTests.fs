module EncryptedSecretKeyTests

open Xunit
open FsUnit.Xunit
open Nostra

// NIP-49's test data (github.com/nostr-protocol/nips, 49.md)
let private specExample = "ncryptsec1qgg9947rlpvqu76pj5ecreduf9jxhselq2nae2kghhvd5g7dgjtcxfqtd67p9m0w57lspw8gsq6yphnm8623nsl8xn9j4jdzz84zm3frztj3z7s35vpzmqf6ksu8r89qk5z2zxfmu5gv8th8wclt0h4p"
let private specExampleKey = "3501454135014541350145413501453fefb02227e449e57cf4d3a3ce05378683"

let private parsed (text: string) =
    match EncryptedSecretKey.parse text with
    | Ok encrypted -> encrypted
    | Error reason -> failwith reason

let private encrypted (password: string) (logN: byte) (security: KeySecurity) (secret: SecretKey) =
    match EncryptedSecretKey.encrypt password logN security secret with
    | Ok encrypted -> encrypted
    | Error error -> failwith $"%A{error}"

// The bytes of an ncryptsec, as bech32 holds them
let private bytesOf (text: string) =
    match Bech32.decode text with
    | Some (_, bytes) -> bytes
    | None -> failwith "not bech32"

// An ncryptsec made of these bytes, whatever they say
let private ncryptsecOf (bytes: byte[]) =
    Bech32.encode EncryptedSecretKey.prefix (Array.toList bytes)

// The tests' own keys are encrypted at a low cost, so they run fast
let private cheap = 4uy

type ``Encrypting secret keys (NIP-49)``() =

    [<Fact>]
    let ``The spec's example opens with its password`` () =
        let example = parsed specExample
        example.LogN |> should equal 16uy
        match EncryptedSecretKey.decrypt "nostr" example with
        | Ok secret -> SecretKey.toHex secret |> should equal specExampleKey
        | Error error -> failwith $"%A{error}"

    [<Fact>]
    let ``An ncryptsec read is written back as it was`` () =
        specExample |> parsed |> EncryptedSecretKey.toString |> should equal specExample

    [<Fact>]
    let ``Another password does not open it`` () =
        EncryptedSecretKey.decrypt "nostr " (parsed specExample)
        |> should equal (Error KeyEncryptionError.WrongPassword : Result<SecretKey, KeyEncryptionError>)

    [<Fact>]
    let ``A key encrypted opens with its password, and says how it was handled`` () =
        let secret = SecretKey.createNewRandom ()
        for security in [ KeySecurity.Insecure; KeySecurity.NotKnownInsecure; KeySecurity.Untracked ] do
            let text = encrypted "correct horse" cheap security secret |> EncryptedSecretKey.toString
            (bytesOf text).Length |> should equal 91
            let read = parsed text
            read.KeySecurity |> should equal security
            read.LogN |> should equal cheap
            match EncryptedSecretKey.decrypt "correct horse" read with
            | Ok opened -> SecretKey.toHex opened |> should equal (SecretKey.toHex secret)
            | Error error -> failwith $"%A{error}"

    [<Fact>]
    let ``The same key and password never give the same ncryptsec`` () =
        let secret = SecretKey.createNewRandom ()
        let first = encrypted "password" cheap KeySecurity.Untracked secret
        let second = encrypted "password" cheap KeySecurity.Untracked secret
        first.Salt |> should not' (equal second.Salt)
        first.Nonce |> should not' (equal second.Nonce)
        EncryptedSecretKey.toString first |> should not' (equal (EncryptedSecretKey.toString second))

    [<Fact>]
    let ``The key security byte cannot be changed without the password failing`` () =
        let secret = SecretKey.createNewRandom ()
        let key = encrypted "password" cheap KeySecurity.Insecure secret
        EncryptedSecretKey.decrypt "password" { key with KeySecurity = KeySecurity.NotKnownInsecure }
        |> should equal (Error KeyEncryptionError.WrongPassword : Result<SecretKey, KeyEncryptionError>)

    [<Fact>]
    let ``A password is normalized as the spec's example says`` () =
        match EncryptedSecretKey.passwordBytes "ÅΩẛ̣" with
        | Ok bytes -> bytes |> should equal [| 0xC3uy; 0x85uy; 0xCEuy; 0xA9uy; 0xE1uy; 0xB9uy; 0xA9uy |]
        | Error error -> failwith $"%A{error}"

    [<Fact>]
    let ``A password opens the key however its characters were composed`` () =
        let secret = SecretKey.createNewRandom ()
        let key = encrypted "ÅΩẛ̣" cheap KeySecurity.Untracked secret
        match EncryptedSecretKey.decrypt "ÅΩṩ" key with
        | Ok opened -> SecretKey.toHex opened |> should equal (SecretKey.toHex secret)
        | Error error -> failwith $"%A{error}"

    [<Fact>]
    let ``A key that would take too much memory is not tried`` () =
        EncryptedSecretKey.decrypt "nostr" { parsed specExample with LogN = EncryptedSecretKey.maxLogN + 1uy }
        |> should equal (Error (KeyEncryptionError.TooCostly 23uy) : Result<SecretKey, KeyEncryptionError>)
        EncryptedSecretKey.encrypt "nostr" 23uy KeySecurity.Untracked (SecretKey.createNewRandom ())
        |> Result.isError |> should equal true

type ``Reading an ncryptsec``() =

    [<Fact>]
    let ``In uppercase, as a QR code holds it, or with spaces around`` () =
        parsed (specExample.ToUpperInvariant()) |> EncryptedSecretKey.toString |> should equal specExample
        parsed $"  {specExample}\n" |> EncryptedSecretKey.toString |> should equal specExample

    [<Fact>]
    let ``What is not an ncryptsec is refused`` () =
        let refused (text: string) = EncryptedSecretKey.parse text |> Result.isError
        refused "" |> should equal true
        refused "nostr" |> should equal true
        refused "ncryptsec1" |> should equal true
        refused (Shareable.encodeNsec (SecretKey.createNewRandom ())) |> should equal true
        // A letter changed: the checksum fails
        refused (specExample.Replace("qgg9947r", "qgg9948r")) |> should equal true
        // Mixed case
        refused ("N" + specExample.Substring 1) |> should equal true
        // Not 91 bytes
        refused (ncryptsecOf (bytesOf specExample)[..89]) |> should equal true

    [<Fact>]
    let ``Another version, no cost or an unknown key security byte are refused`` () =
        let changed (index: int) (value: byte) =
            let bytes = Array.copy (bytesOf specExample)
            bytes[index] <- value
            EncryptedSecretKey.parse (ncryptsecOf bytes) |> Result.isError
        changed 0 0x01uy |> should equal true
        changed 1 0uy |> should equal true
        changed 42 0x03uy |> should equal true
        changed 42 0x01uy |> should equal false
