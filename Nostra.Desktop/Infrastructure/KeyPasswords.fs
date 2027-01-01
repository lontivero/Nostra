namespace Nostra.Desktop

open Nostra

/// Secret keys saved with a password (NIP-49): what the boxes that take a secret key submit with
/// the password boxes beside them, and the work of encrypting and opening keys. Each takes a
/// fraction of a second of scrypt: it runs off the UI thread.
[<RequireQualifiedAccess>]
module KeyPasswords =

    /// What a box that takes a secret key submits
    type Submission =
        /// An nsec without a password: saved as it is
        | Plain of SecretKey
        /// An nsec and the password to save it encrypted with
        | ToEncrypt of SecretKey * password: string
        /// An ncryptsec and the password that opens it
        | ToOpen of EncryptedSecretKey * password: string

    /// The password boxes shown beside a key box, by what is typed in it
    type Wanted =
        /// None: it is not a secret key
        | NoPassword
        /// An nsec: a password, typed twice, saves it encrypted; without one it is saved as it is
        | NewPassword
        /// An ncryptsec: the password that opens it
        | ItsPassword

    let wanted (typed: TypedKey) =
        match typed with
        | TypedKey.Secret (Some _) -> NewPassword
        | TypedKey.Encrypted (Ok _) -> ItsPassword
        | _ -> NoPassword

    /// What the key box and its password boxes submit, or why they cannot
    let submission (typed: TypedKey) (password: string) (again: string) : Result<Submission, string> =
        match typed with
        | TypedKey.Secret (Some secret) when password = "" && again = "" -> Ok (Plain secret)
        | TypedKey.Secret (Some _) when password <> again -> Error "The two passwords differ."
        | TypedKey.Secret (Some secret) -> Ok (ToEncrypt (secret, password))
        | TypedKey.Secret None -> Error "That is not a valid nsec key."
        | TypedKey.Encrypted (Ok _) when password = "" -> Error "Type the password that opens this ncryptsec."
        | TypedKey.Encrypted (Ok encrypted) -> Ok (ToOpen (encrypted, password))
        | TypedKey.Encrypted (Error reason) -> Error reason
        | TypedKey.Public _ | TypedKey.Blank | TypedKey.OtherCode | TypedKey.NotAKey ->
            Error "Enter a secret key: an nsec, or an ncryptsec and its password."

    /// A new password, typed twice, or why it is not taken
    let newPassword (password: string) (again: string) : Result<string, string> =
        if password = "" then Error "Type a password."
        elif password <> again then Error "The two passwords differ."
        else Ok password

    /// Why a key was not encrypted or opened, as the app says it
    let reason (error: KeyEncryptionError) =
        match error with
        | KeyEncryptionError.WrongPassword -> "That password does not open it."
        | KeyEncryptionError.TooCostly logN ->
            $"It was encrypted at a cost the app does not try (log_n {logN}, {(1L <<< int logN) / 1024L} MiB of memory)."
        | KeyEncryptionError.PasswordNotNormalizable ->
            "This system cannot normalize the characters of that password as NIP-49 asks (.NET runs without ICU here): use a password of ASCII characters."
        | KeyEncryptionError.NotASecretKey -> "What that password opens is not a secret key."

    /// The key encrypted with a new password. `security` says how it was handled until now: the
    /// byte of the encrypted key it had, or `Insecure` for one saved or pasted unencrypted.
    let encrypt (password: string) (security: KeySecurity) (secret: SecretKey) : Async<Result<EncryptedSecretKey, string>> = async {
        do! Async.SwitchToThreadPool()
        return
            EncryptedSecretKey.encrypt password EncryptedSecretKey.defaultLogN security secret
            |> Result.mapError reason
    }

    /// The key a submission gives, and how it is saved: encrypted (the ncryptsec typed, or the
    /// nsec encrypted with its password) or not
    let resolve (submission: Submission) : Async<Result<SecretKey * EncryptedSecretKey option, string>> = async {
        match submission with
        | Plain secret -> return Ok (secret, None)
        | ToEncrypt (secret, password) ->
            // Pasted unencrypted
            let! encrypted = encrypt password KeySecurity.Insecure secret
            return encrypted |> Result.map (fun encrypted -> secret, Some encrypted)
        | ToOpen (encrypted, password) ->
            do! Async.SwitchToThreadPool()
            return
                EncryptedSecretKey.decrypt password encrypted
                |> Result.map (fun secret -> secret, Some encrypted)
                |> Result.mapError reason
    }

    /// Opens the keys of locked accounts with a password: the key of each, or why not. A key
    /// that is another account's is refused. A few at a time: each takes 64 MiB at the default
    /// cost.
    let unlock (password: string) (locked: (AuthorId * EncryptedSecretKey) list) : Async<(AuthorId * Result<SecretKey, string>) list> = async {
        let! opened =
            locked
            |> List.map (fun (account, encrypted) -> async {
                do! Async.SwitchToThreadPool()
                let opened =
                    EncryptedSecretKey.decrypt password encrypted
                    |> Result.mapError reason
                    |> Result.bind (fun secret ->
                        if AuthorId.equals (SecretKey.getPubKey secret) account then Ok secret
                        else Error "What that password opens is another account's key.")
                return account, opened })
            |> fun work -> Async.Parallel(work, maxDegreeOfParallelism = 4)
        return List.ofArray opened
    }
