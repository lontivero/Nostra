namespace Nostra

open System
open System.Security.Cryptography
open System.Text
open CSChaCha20

/// Encrypted payloads (NIP-44, version 2): what one key encrypts for another, as a seal and a
/// gift wrap (NIP-59) hold. Two keys share a conversation key (`conversationKey`, from their ECDH
/// secret), and each payload has a nonce of its own: ChaCha20 encrypts the text, padded to hide
/// its length, and HMAC-SHA256 authenticates it.
module EncryptedPayload =

    let expect expectation errorMsg =
        if not expectation then failwith errorMsg

    /// The longest text a payload holds, in UTF-8 bytes
    let maxPlainTextLength = 65_535

    let calculatePaddedLen (len : int) =
        let nextPower = 1 <<< int (Math.Floor(Math.Log2(float (len - 1)))) + 1
        let chunk = if nextPower <= 256 then 32 else nextPower / 8
        if len <= 32 then 32 else chunk * (int (Math.Floor(decimal (len - 1) / decimal chunk)) + 1)

    /// The text's length in 2 bytes, big-endian, the text, then zeros
    let pad (plainText : string) =
        let unpadded = Encoding.UTF8.GetBytes plainText
        expect (unpadded.Length >= 1 && unpadded.Length <= maxPlainTextLength) "Invalid plaintext length"
        Array.concat [|
            [| byte (unpadded.Length >>> 8); byte (unpadded.Length &&& 0xff) |]
            unpadded
            Array.zeroCreate ((calculatePaddedLen unpadded.Length) - unpadded.Length)
            |]

    let unpad (padded : byte[]) =
        expect (padded.Length >= 2) "Invalid padding"
        let unpaddedLen = (int padded[0] <<< 8) ||| int padded[1]
        expect (unpaddedLen > 0 && 2 + calculatePaddedLen unpaddedLen = padded.Length) "Invalid padding"
        Encoding.UTF8.GetString(padded, 2, unpaddedLen)

    let conversationKey (sharedKey : byte[]) =
        HKDF.Extract (HashAlgorithmName.SHA256, sharedKey, Encoding.UTF8.GetBytes "nip44-v2")

    /// The conversation key of a secret key and another's public key: the same both ways
    let conversationKeyOf (secret: SecretKey) (other: AuthorId) =
        conversationKey (Event.sharedKey other secret)

    let messageKeys (conversationKey : byte[]) (nonce : byte[]) =
        let keys = HKDF.Expand (HashAlgorithmName.SHA256, conversationKey, 76, nonce)
        keys[0..31], keys[32..43], keys[44..75]

    let encrypt (conversationKey : byte[]) (plainText : string) (salt : byte[]) =
        let chachaKey, chachaNonce, authKey = messageKeys conversationKey salt
        let padded = pad plainText
        let chacha20 = new ChaCha20 (chachaKey, chachaNonce, 0u)
        let cipherText = chacha20.EncryptBytes(padded)
        let mac = HMACSHA256.HashData(authKey, Array.concat [| salt;  cipherText |] )
        Array.concat [|
            [| 2uy |] // Version 2
            salt
            cipherText
            mac
        |] |> Convert.ToBase64String

    let decrypt (conversationKey : byte[]) (cipherText : string) =
        expect (cipherText.Length > 0 && cipherText[0] <> '#') "Encryption version is not yet supported"
        expect (cipherText.Length >= 132 && cipherText.Length <= 87472) "Invalid payload size"
        let decoded =
            try Convert.FromBase64String cipherText
            with :? FormatException -> failwith "Invalid base64"
        let decodedLen = decoded.Length
        expect (decodedLen >= 99 && decodedLen <= 65603) "Invalid data size"
        let version, salt, cipherText_, hmac_ = decoded[0], decoded[1..32], decoded[33..decodedLen-33], decoded[decodedLen-32..]
        expect (version = 2uy) "Encryption version is not supported"
        let chachaKey, chachaNonce, authKey = messageKeys conversationKey salt
        let hmac = HMACSHA256.HashData(authKey, Array.concat [| salt; cipherText_ |])
        expect (CryptographicOperations.FixedTimeEquals(ReadOnlySpan hmac, ReadOnlySpan hmac_)) "Authentication failed"
        let chacha20 = new ChaCha20 (chachaKey, chachaNonce, 0u)
        let padded = chacha20.DecryptBytes(cipherText_)
        unpad padded

    /// Encrypts a text from `secret`'s owner for `recipient`, with a random nonce
    let encryptFor (secret: SecretKey) (recipient: AuthorId) (plainText: string) =
        encrypt (conversationKeyOf secret recipient) plainText (RandomNumberGenerator.GetBytes 32)

    /// Decrypts a payload `sender` encrypted for `secret`'s owner. Throws when it cannot.
    let decryptFrom (secret: SecretKey) (sender: AuthorId) (payload: string) =
        decrypt (conversationKeyOf secret sender) payload
