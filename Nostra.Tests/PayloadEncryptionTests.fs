module PayloadEncryptionTests

open System.IO
open System.Security.Cryptography
open NBitcoin.Secp256k1
open Newtonsoft.Json.Linq
open Nostra
open Xunit
open Xunit.Abstractions
open FsUnit.Xunit

type ``Nip44 Payload encryption``(output:ITestOutputHelper) =

    [<Fact>]
    let ``Basic example`` () =
        let me = SecretKey.createNewRandom ()
        let you = SecretKey.createNewRandom ()
        let yourPk = you |> SecretKey.getPubKey
        let sharedKey = Event.sharedKey yourPk me
        let conversationKey = EncryptedPayload.conversationKey sharedKey
        let nonce = RandomNumberGenerator.GetBytes 32
        let payload = EncryptedPayload.encrypt conversationKey "hello world" nonce
        should equal "hello world" (EncryptedPayload.decrypt conversationKey payload)

    static let readHex (property : string) (obj : JToken) = obj.Value<string>(property) |> Utils.fromHex

    static let testVectorsJson path =
        "./TestData/nip44.vectors.json"
        |> File.ReadAllText
        |> JObject.Parse
        |> fun o -> o["v2"][path]

    static let ConversationKeys () =
        "valid"
        |> testVectorsJson
        |> fun x -> x["get_conversation_key"]
        |> Seq.map (fun x ->
            [|
               x |> readHex "sec1" |> ECPrivKey.Create |> SecretKey |> box
               x |> readHex "pub2" |> ECXOnlyPubKey.Create |> AuthorId |> box
               x |> readHex "conversation_key" |> box
            |])

    static let MessageKeys () =
        "valid"
        |> testVectorsJson
        |> fun x -> x["get_message_keys"]
        |> fun x -> (x["keys"] |> Seq.map (fun k -> k, x |> readHex "conversation_key"))
        |> Seq.map (fun (k, ck) ->
            [|
              ck |> box
              k |> readHex "nonce" |> box
              k |> readHex "chacha_key" |> box
              k |> readHex "chacha_nonce" |> box
              k |> readHex "hmac_key" |> box
            |])

    static let PadLengths () =
        "valid"
        |> testVectorsJson
        |> fun x -> x["calc_padded_len"]
        |> Seq.map (fun arr -> [| arr[0]; arr[1] |])

    static let EncryptDecrypts () =
        "valid"
        |> testVectorsJson
        |> fun x -> x["encrypt_decrypt"]
        |> Seq.map (fun x ->
            [|
              x |> readHex "sec1" |> ECPrivKey.Create |> SecretKey |> box
              x |> readHex "sec2" |> ECPrivKey.Create |> SecretKey |> box
              x |> readHex "conversation_key" |> box
              x |> readHex "nonce" |> box
              x.Value<string>("plaintext") |> box
              x.Value<string>("payload") |> box
            |])

    static let LongMessages () =
        "valid"
        |> testVectorsJson
        |> fun x -> x["encrypt_decrypt_long_msg"]
        |> Seq.map (fun x ->
            [|
              x |> readHex "conversation_key" |> box
              x |> readHex "nonce" |> box
              String.replicate (x.Value<int>("repeat")) (x.Value<string>("pattern")) |> box
              x.Value<string>("plaintext_sha256") |> box
              x.Value<string>("payload_sha256") |> box
            |])

    static let InvalidPayloads () =
        "invalid"
        |> testVectorsJson
        |> fun x -> x["decrypt"]
        |> Seq.map (fun x ->
            [|
              x |> readHex "conversation_key" |> box
              x.Value<string>("payload") |> box
              x.Value<string>("note") |> box
            |])

    static let InvalidLengths () =
        "invalid"
        |> testVectorsJson
        |> fun x -> x["encrypt_msg_lengths"]
        |> Seq.map (fun length -> [| length.Value<int>() |> box |])

    [<Theory>]
    [<MemberData(nameof(ConversationKeys))>]
    let ``Conversation Key (valid)`` (sec1: SecretKey) (pub2 : AuthorId) (expectedConversationKey : byte[]) =
        let sharedKey = Event.sharedKey pub2 sec1
        let conversationKey = EncryptedPayload.conversationKey sharedKey
        should equal expectedConversationKey conversationKey

    [<Theory>]
    [<MemberData(nameof(MessageKeys))>]
    let ``Message Key (valid)`` (conversationKey : byte[]) (nonce : byte[]) (expectedChachaKey : byte[]) (expectedChachaNonce : byte[]) (expectedAuthKey : byte[]) =
        let keys = EncryptedPayload.messageKeys conversationKey nonce
        should equal (expectedChachaKey, expectedChachaNonce , expectedAuthKey) keys

    [<Theory>]
    [<MemberData(nameof(PadLengths))>]
    let ``Message Key (valid)`` (unpaddedLen : int) (paddedLen : int) =
        should equal paddedLen (EncryptedPayload.calculatePaddedLen unpaddedLen)

    [<Theory>]
    [<MemberData(nameof(EncryptDecrypts))>]
    let ``Encryption and decryption (valid)`` (sec1 : SecretKey) (sec2 : SecretKey) (expectedConversationKey : byte[]) (nonce : byte[]) (expectedPlainText : string) (expectedPayload : string) =
        let sharedKey = Event.sharedKey (sec2 |> SecretKey.getPubKey) sec1
        let conversationKey = EncryptedPayload.conversationKey sharedKey
        should equal expectedConversationKey conversationKey
        let payload = EncryptedPayload.encrypt conversationKey expectedPlainText nonce
        should equal expectedPayload payload
        let plainText = EncryptedPayload.decrypt conversationKey expectedPayload
        should equal expectedPlainText plainText


    // The length used to be read from its first byte alone: texts of 256 bytes or more came back wrong
    [<Theory>]
    [<MemberData(nameof(LongMessages))>]
    let ``Long messages (valid)`` (conversationKey : byte[]) (nonce : byte[]) (plainText : string) (plainTextSha256 : string) (payloadSha256 : string) =
        let sha256 (text: string) = text |> System.Text.Encoding.UTF8.GetBytes |> SHA256.HashData |> Utils.toHex
        should equal plainTextSha256 (sha256 plainText)
        let payload = EncryptedPayload.encrypt conversationKey plainText nonce
        should equal payloadSha256 (sha256 payload)
        should equal plainText (EncryptedPayload.decrypt conversationKey payload)

    [<Theory>]
    [<MemberData(nameof(InvalidPayloads))>]
    let ``Decryption fails (invalid)`` (conversationKey : byte[]) (payload : string) (note : string) =
        output.WriteLine note
        (fun () -> EncryptedPayload.decrypt conversationKey payload |> ignore) |> should throw typeof<exn>

    [<Theory>]
    [<MemberData(nameof(InvalidLengths))>]
    let ``Encryption fails for texts too short or too long (invalid)`` (length : int) =
        let conversationKey = Array.create 32 1uy
        (fun () -> EncryptedPayload.encrypt conversationKey (String.replicate length "a") (Array.create 32 2uy) |> ignore) |> should throw typeof<exn>

    [<Fact>]
    let ``Texts of every size round trip`` () =
        let conversationKey = Array.create 32 3uy
        for length in [ 1; 31; 32; 33; 255; 256; 257; 300; 1000; 4096; 65535 ] do
            let text = String.replicate length "a"
            should equal text (EncryptedPayload.decrypt conversationKey (EncryptedPayload.encrypt conversationKey text (RandomNumberGenerator.GetBytes 32)))
        // Two bytes a letter in UTF-8
        let text = String.replicate 200 "é"
        should equal text (EncryptedPayload.decrypt conversationKey (EncryptedPayload.encrypt conversationKey text (RandomNumberGenerator.GetBytes 32)))
