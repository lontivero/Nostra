namespace Nostra

open System
open System.Security.Cryptography
open System.Text
open Org.BouncyCastle.Crypto
open Org.BouncyCastle.Crypto.Generators
open Org.BouncyCastle.Crypto.Modes
open Org.BouncyCastle.Crypto.Parameters

/// How a secret key was handled before it was encrypted (NIP-49's key security byte). It is
/// saved with the encrypted key, which authenticates it: whoever opens the key learns whether it
/// was exposed before.
[<RequireQualifiedAccess>]
type KeySecurity =
    /// Known to have been handled insecurely: saved or pasted unencrypted (0x00)
    | Insecure
    /// Not known to have been handled insecurely (0x01)
    | NotKnownInsecure
    /// The app that encrypted it does not track this (0x02)
    | Untracked

/// A secret key encrypted with a password (NIP-49), what an ncryptsec holds. scrypt derives a
/// key from the password and the salt, at a cost of 2^LogN; XChaCha20-Poly1305 encrypts the
/// secret key with it, and authenticates the key security byte.
type EncryptedSecretKey =
    { LogN: byte
      Salt: byte[]
      Nonce: byte[]
      KeySecurity: KeySecurity
      CipherText: byte[] }

/// Why a secret key was not encrypted or decrypted
[<RequireQualifiedAccess>]
type KeyEncryptionError =
    /// The password does not open the key, or the encrypted key was altered
    | WrongPassword
    /// Its scrypt would take more memory than `EncryptedSecretKey.maxLogN` allows (2^LogN KiB)
    | TooCostly of logN: byte
    /// A password with characters other than ASCII, where .NET cannot normalize text (its
    /// invariant globalization mode): another app would derive another key from it
    | PasswordNotNormalizable
    /// What the password opened is not a secret key
    | NotASecretKey

[<RequireQualifiedAccess>]
module EncryptedSecretKey =

    /// The bech32 prefix of an encrypted secret key
    let prefix = "ncryptsec"

    let private version = 0x02uy

    /// What the app encrypts with when the user does not choose: 64 MiB and a fraction of a
    /// second, as most apps do
    let defaultLogN = 16uy

    /// The highest cost a key is encrypted or decrypted with: 4 GiB. A key that asks for more is
    /// refused rather than tried: it could take all the memory there is.
    let maxLogN = 22uy

    let private securityByte = function
        | KeySecurity.Insecure -> 0x00uy
        | KeySecurity.NotKnownInsecure -> 0x01uy
        | KeySecurity.Untracked -> 0x02uy

    let private securityOf = function
        | 0x00uy -> Some KeySecurity.Insecure
        | 0x01uy -> Some KeySecurity.NotKnownInsecure
        | 0x02uy -> Some KeySecurity.Untracked
        | _ -> None

    // In .NET's invariant globalization mode, Normalize returns text as it is, without a word
    let private normalizes = lazy ("Å".Normalize NormalizationForm.FormKC = "Å")

    /// The bytes the key is derived from: the password's NFKC normalization in UTF-8, so that
    /// the same password, typed on another system or in another app, opens the key
    let passwordBytes (password: string) : Result<byte[], KeyEncryptionError> =
        // ASCII is normalized already
        if String.forall Char.IsAscii password then
            Ok (Encoding.UTF8.GetBytes password)
        elif normalizes.Value then
            try Ok (Encoding.UTF8.GetBytes (password.Normalize NormalizationForm.FormKC))
            // A lone surrogate
            with :? ArgumentException -> Error KeyEncryptionError.PasswordNotNormalizable
        else
            Error KeyEncryptionError.PasswordNotNormalizable

    let private symmetricKey (password: byte[]) (salt: byte[]) (logN: byte) =
        SCrypt.Generate(password, salt, 1 <<< int logN, 8, 1, 32)

    let private xChaCha20Poly1305 (encrypting: bool) (key: byte[]) (nonce: byte[]) (associatedData: byte[]) (input: byte[]) =
        let cipher = XChaCha20Poly1305()
        cipher.Init(encrypting, AeadParameters(KeyParameter key, 128, nonce, associatedData))
        let output = Array.zeroCreate (cipher.GetOutputSize input.Length)
        let written = cipher.ProcessBytes(input, 0, input.Length, output, 0)
        cipher.DoFinal(output, written) |> ignore
        output

    let private zero (bytes: byte[]) =
        CryptographicOperations.ZeroMemory(Span bytes)

    /// The secret key encrypted with the password, at a cost of 2^logN (1 to `maxLogN`), with a
    /// salt and a nonce of its own: the same key and password never give the same ncryptsec.
    /// `security`: how the key was handled until now.
    let encrypt (password: string) (logN: byte) (security: KeySecurity) (secret: SecretKey) : Result<EncryptedSecretKey, KeyEncryptionError> =
        if logN = 0uy then invalidArg (nameof logN) "scrypt's cost is 2^logN, at least 2"
        elif logN > maxLogN then Error (KeyEncryptionError.TooCostly logN)
        else
            passwordBytes password
            |> Result.map (fun password ->
                let salt = RandomNumberGenerator.GetBytes 16
                let nonce = RandomNumberGenerator.GetBytes 24
                let key = symmetricKey password salt logN
                let plainText = SecretKey.toBytes secret
                try
                    { LogN = logN
                      Salt = salt
                      Nonce = nonce
                      KeySecurity = security
                      CipherText = xChaCha20Poly1305 true key nonce [| securityByte security |] plainText }
                finally
                    zero key
                    zero plainText
                    zero password)

    /// The secret key the password opens. It takes a fraction of a second at the default cost,
    /// and twice as long for each step of `LogN` above it: not for the UI thread.
    let decrypt (password: string) (encrypted: EncryptedSecretKey) : Result<SecretKey, KeyEncryptionError> =
        if encrypted.LogN > maxLogN then
            Error (KeyEncryptionError.TooCostly encrypted.LogN)
        else
            passwordBytes password
            |> Result.bind (fun password ->
                let key = symmetricKey password encrypted.Salt encrypted.LogN
                try
                    let associatedData = [| securityByte encrypted.KeySecurity |]
                    match (try Some (xChaCha20Poly1305 false key encrypted.Nonce associatedData encrypted.CipherText)
                           with :? InvalidCipherTextException -> None) with
                    | Some plainText ->
                        try
                            match SecretKey.fromBytes plainText with
                            | Some secret -> Ok secret
                            | None -> Error KeyEncryptionError.NotASecretKey
                        finally zero plainText
                    | None -> Error KeyEncryptionError.WrongPassword
                finally
                    zero key
                    zero password)

    /// The ncryptsec: bech32 of its 91 bytes (version, LogN, salt, nonce, key security byte, then
    /// the encrypted key and its tag)
    let toString (encrypted: EncryptedSecretKey) =
        [ [| version; encrypted.LogN |]
          encrypted.Salt
          encrypted.Nonce
          [| securityByte encrypted.KeySecurity |]
          encrypted.CipherText ]
        |> Array.concat
        |> Array.toList
        |> Bech32.encode prefix

    /// Reads an ncryptsec, in lowercase or uppercase, as bech32 is one or the other
    let parse (text: string) : Result<EncryptedSecretKey, string> =
        let text = text.Trim()
        let text = if text = text.ToUpperInvariant() then text.ToLowerInvariant() else text
        // Bech32 decoding throws on some malformed input
        match (try Bech32.decode text with _ -> None) with
        | Some (hrp, bytes) when hrp = prefix ->
            if bytes.Length <> 91 then Error "That ncryptsec is not as long as one."
            elif bytes[0] <> version then Error $"That ncryptsec is of version {bytes[0]}, which the app does not know."
            elif bytes[1] = 0uy then Error "That ncryptsec has no cost (log_n 0)."
            else
                match securityOf bytes[42] with
                | Some security ->
                    Ok { LogN = bytes[1]
                         Salt = bytes[2..17]
                         Nonce = bytes[18..41]
                         KeySecurity = security
                         CipherText = bytes[43..] }
                | None -> Error $"That ncryptsec says its key security is {bytes[42]}, which NIP-49 does not define."
        | _ -> Error "That is not a valid ncryptsec."
