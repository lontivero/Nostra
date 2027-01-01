namespace Nostra.Desktop

open System
open System.IO
open Nostra
open Thoth.Json.Net

/// The accounts file: the keys of each account, and the account the app showed last. Names and
/// pictures are not saved: they come from the accounts' profiles, which Ndk stores.
/// A secret key is saved as nsec, without encryption, unless its account protects it with a
/// password: then it is saved as its ncryptsec (NIP-49), and its nsec is not saved at all. The
/// file is created readable and writable by its owner only.
module AccountStore =

    type Saved = {
        // In the order they were added. Only their keys are saved.
        Accounts: Account list
        Current: AuthorId option
    }

    let empty = { Accounts = []; Current = None }

    /// Next to Ndk's event store
    let defaultPath =
        Path.Combine(Environment.GetFolderPath(Environment.SpecialFolder.LocalApplicationData), "nostra", "accounts.json")

    /// What is saved, as text, so two `Saved` can be compared
    let private keysOf (saved: Saved) =
        saved.Current |> Option.map AuthorId.toHex,
        saved.Accounts
        |> List.map (fun account ->
            AuthorId.toHex account.PublicKey,
            account.SecretKey |> Option.map SecretKey.toHex,
            account.Encrypted |> Option.map EncryptedSecretKey.toString)

    /// Whether saving `next` would change the file written for `previous`
    let differ (previous: Saved) (next: Saved) =
        keysOf previous <> keysOf next

    let private encodeAccount (account: Account) =
        Encode.object [
            "publicKey", Encode.string (AuthorId.toHex account.PublicKey)
            match account.Encrypted, account.SecretKey with
            // Its nsec is not saved beside it, even while the account is unlocked
            | Some encrypted, _ -> "encryptedSecretKey", Encode.string (EncryptedSecretKey.toString encrypted)
            | None, Some secret -> "secretKey", Encode.string (Shareable.encodeNsec secret)
            | None, None -> ()
        ]

    let encode (saved: Saved) =
        Encode.object [
            "version", Encode.int 1
            "current", saved.Current |> Option.map (AuthorId.toHex >> Encode.string) |> Option.defaultValue Encode.nil
            "accounts", saved.Accounts |> List.map encodeAccount |> Encode.list
        ]
        |> Encode.toString 2

    let private publicKeyDecoder =
        Decode.string
        |> Decode.andThen (fun hex ->
            match AuthorId.parse (hex.ToLowerInvariant()) with
            | Ok publicKey -> Decode.succeed publicKey
            | Error error -> Decode.fail error)

    let private accountDecoder : Decoder<Account> =
        Decode.object (fun get ->
            get.Required.Field "publicKey" publicKeyDecoder,
            get.Optional.Field "secretKey" Decode.string,
            get.Optional.Field "encryptedSecretKey" Decode.string)
        |> Decode.andThen (fun (publicKey, nsec, ncryptsec) ->
            match ncryptsec, nsec with
            // Locked until its password is typed. An nsec beside it is left out: the next save drops it.
            | Some ncryptsec, _ ->
                match EncryptedSecretKey.parse ncryptsec with
                | Ok encrypted -> Decode.succeed (Account.locked publicKey encrypted)
                | Error reason -> Decode.fail $"the encrypted secret key of {AuthorId.toHex publicKey} does not read: {reason}"
            | None, None -> Decode.succeed (Account.create publicKey None)
            | None, Some nsec ->
                // Bech32 decoding throws on some malformed input
                match (try Shareable.decodeNsec nsec with _ -> None) with
                | Some secret when AuthorId.equals (SecretKey.getPubKey secret) publicKey ->
                    Decode.succeed (Account.create publicKey (Some secret))
                | Some _ -> Decode.fail $"the secret key of {AuthorId.toHex publicKey} is another account's"
                | None -> Decode.fail $"the secret key of {AuthorId.toHex publicKey} is not a valid nsec")

    let private savedDecoder : Decoder<Saved> =
        // Decode.object goes on after a field fails, with null for it: the fields are only read here
        Decode.object (fun get ->
            get.Required.Field "accounts" (Decode.list accountDecoder),
            get.Optional.Field "current" publicKeyDecoder)
        |> Decode.map (fun (accounts, current) ->
            let accounts = accounts |> List.distinctBy (fun account -> AuthorId.toHex account.PublicKey)
            // The account shown last, if it is still there; else the first one
            let current =
                current
                |> Option.filter (fun key -> accounts |> List.exists (fun account -> AuthorId.equals account.PublicKey key))
                |> Option.orElse (accounts |> List.tryHead |> Option.map _.PublicKey)
            { Accounts = accounts; Current = current })

    let decode (json: string) : Result<Saved, string> =
        Decode.fromString savedDecoder json

    /// The saved accounts. A missing file means none were saved yet.
    let load (path: string) : Result<Saved, string> =
        if File.Exists path then
            // Thoth explains on several lines
            try File.ReadAllText path |> decode |> Result.mapError _.ReplaceLineEndings(" ")
            with error -> Error error.Message
        else
            Ok empty

    /// Moves a file that could not be read out of the way, so the next save does not overwrite it.
    /// Returns where it went.
    let setAside (path: string) =
        let aside = $"{path}.unreadable-{DateTime.Now:yyyyMMddHHmmss}"
        File.Move(path, aside)
        aside

    /// Replaces the file with the accounts, in one step: a crash while writing leaves the
    /// previous file in place
    let save (path: string) (saved: Saved) : Result<unit, string> =
        try
            Path.GetDirectoryName path |> Option.ofObj |> Option.iter (Directory.CreateDirectory >> ignore)
            let temporary = path + ".tmp"
            File.Delete temporary
            // The mode applies to new files only, and the temporary file is always new
            let options = FileStreamOptions(Mode = FileMode.CreateNew, Access = FileAccess.Write)
            if not (OperatingSystem.IsWindows()) then
                options.UnixCreateMode <- UnixFileMode.UserRead ||| UnixFileMode.UserWrite
            do
                use writer = new StreamWriter(temporary, options)
                writer.Write(encode saved)
            File.Move(temporary, path, true)
            Ok ()
        with error ->
            Error error.Message
