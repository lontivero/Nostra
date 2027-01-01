/// Secret keys saved with a password (NIP-49): the accounts file, the boxes that take a key, the
/// unlock prompt, Settings > Account's card and what App does with them
module KeyPasswordTests

open System.IO
open Xunit
open FsUnit.Xunit
open Nostra
open Nostra.Desktop
open Fixtures

// Keys encrypted at a low cost, so the tests run fast
let private encrypt (password: string) (someone: Person) =
    match EncryptedSecretKey.encrypt password 4uy KeySecurity.Insecure someone.Secret with
    | Ok encrypted -> encrypted
    | Error error -> failwith $"%A{error}"

let private ncryptsecOf (password: string) (someone: Person) =
    encrypt password someone |> EncryptedSecretKey.toString

let private decoded (json: string) =
    match AccountStore.decode json with
    | Ok saved -> saved
    | Error reason -> failwith reason

let private saved (accounts: Account list) : AccountStore.Saved = { Accounts = accounts; Current = None }

let private await (work: Async<'a>) = Async.RunSynchronously work

type ``The accounts file``() =

    [<Fact>]
    let ``A key with a password is saved as its ncryptsec, never as its nsec, even unlocked`` () =
        let someone = person ()
        let encrypted = encrypt "password" someone
        let unlocked = { Account.create someone.Key (Some someone.Secret) with Encrypted = Some encrypted }
        let json = AccountStore.encode (saved [ unlocked ])
        json |> should haveSubstring (EncryptedSecretKey.toString encrypted)
        json |> should not' (haveSubstring (Shareable.encodeNsec someone.Secret))
        json |> should not' (haveSubstring "secretKey\"")

    [<Fact>]
    let ``An account saved with its ncryptsec starts locked`` () =
        let someone = person ()
        let ncryptsec = ncryptsecOf "password" someone
        let read = decoded $"""{{ "version": 1, "accounts": [ {{ "publicKey": "{hex someone.Key}", "encryptedSecretKey": "{ncryptsec}" }} ] }}"""
        let account = read.Accounts |> List.exactlyOne
        account.SecretKey |> should equal None
        account.Encrypted |> Option.map EncryptedSecretKey.toString |> should equal (Some ncryptsec)
        Account.signing account |> should equal Signing.Locked

    [<Fact>]
    let ``An nsec beside an ncryptsec is left out, so the next save drops it`` () =
        let someone = person ()
        let read =
            decoded $"""{{ "accounts": [ {{ "publicKey": "{hex someone.Key}", "secretKey": "{Shareable.encodeNsec someone.Secret}", "encryptedSecretKey": "{ncryptsecOf "password" someone}" }} ] }}"""
        read.Accounts |> List.exactlyOne |> Account.isLocked |> should equal true

    [<Fact>]
    let ``An ncryptsec that does not read makes the file unreadable, to be set aside`` () =
        let someone = person ()
        AccountStore.decode $"""{{ "accounts": [ {{ "publicKey": "{hex someone.Key}", "encryptedSecretKey": "ncryptsec1qqqq" }} ] }}"""
        |> Result.isError |> should equal true

    [<Fact>]
    let ``Protecting a key, or removing its password, changes what is saved`` () =
        let someone = person ()
        let plain = Account.create someone.Key (Some someone.Secret)
        let protectedAccount = { plain with Encrypted = Some (encrypt "password" someone) }
        AccountStore.differ (saved [ plain ]) (saved [ protectedAccount ]) |> should equal true
        AccountStore.differ (saved [ protectedAccount ]) (saved [ plain ]) |> should equal true
        AccountStore.differ (saved [ protectedAccount ]) (saved [ protectedAccount ]) |> should equal false

type ``Typing a key``() =

    [<Fact>]
    let ``An ncryptsec is read as an encrypted key, and hidden as it is typed`` () =
        let ncryptsec = ncryptsecOf "password" (person ())
        match TypedKey.read ncryptsec, TypedKey.read (ncryptsec.ToUpperInvariant()) with
        | TypedKey.Encrypted (Ok _), TypedKey.Encrypted (Ok _) -> ()
        | other -> failwith $"%A{other}"
        TypedKey.holdsSecret $"my key is {ncryptsec}" |> should equal true
        match TypedKey.read (ncryptsec.Substring(0, 40)) with
        | TypedKey.Encrypted (Error _) -> ()
        | other -> failwith $"%A{other}"

    [<Fact>]
    let ``An nsec saves as it is without a password, encrypted with one typed twice`` () =
        let someone = person ()
        let typed = TypedKey.read (Shareable.encodeNsec someone.Secret)
        KeyPasswords.wanted typed |> should equal KeyPasswords.NewPassword
        match KeyPasswords.submission typed "" "" with
        | Ok (KeyPasswords.Plain secret) -> SecretKey.toHex secret |> should equal (SecretKey.toHex someone.Secret)
        | other -> failwith $"%A{other}"
        KeyPasswords.submission typed "one" "another" |> should equal (Error "The two passwords differ." : Result<KeyPasswords.Submission, string>)
        match KeyPasswords.submission typed "same" "same" with
        | Ok (KeyPasswords.ToEncrypt (_, "same")) -> ()
        | other -> failwith $"%A{other}"

    [<Fact>]
    let ``An ncryptsec needs the password that opens it`` () =
        let someone = person ()
        let typed = TypedKey.read (ncryptsecOf "password" someone)
        KeyPasswords.wanted typed |> should equal KeyPasswords.ItsPassword
        KeyPasswords.submission typed "" "" |> Result.isError |> should equal true
        match KeyPasswords.submission typed "password" "" with
        | Ok (KeyPasswords.ToOpen _ as submission) ->
            match await (KeyPasswords.resolve submission) with
            | Ok (secret, Some _) -> SecretKey.toHex secret |> should equal (SecretKey.toHex someone.Secret)
            | other -> failwith $"%A{other}"
        | other -> failwith $"%A{other}"

    [<Fact>]
    let ``A box that wants someone's public key refuses an ncryptsec`` () =
        let refusal = TypedKey.secretRefusal "follow someone"
        refusal |> should haveSubstring "ncryptsec"

type ``Unlocking accounts``() =

    [<Fact>]
    let ``One password opens every account it was set for, and says why it does not open the others`` () =
        let alice, bob, carol = person (), person (), person ()
        let opened =
            KeyPasswords.unlock "shared" [ alice.Key, encrypt "shared" alice; bob.Key, encrypt "shared" bob; carol.Key, encrypt "another" carol ]
            |> await
            |> List.map (fun (account, opened) -> hex account, opened |> Result.map SecretKey.toHex)
        opened
        |> should equal [
            hex alice.Key, Ok (SecretKey.toHex alice.Secret)
            hex bob.Key, Ok (SecretKey.toHex bob.Secret)
            hex carol.Key, Error "That password does not open it." ]

    [<Fact>]
    let ``A key that is another account's is refused`` () =
        let alice, bob = person (), person ()
        match KeyPasswords.unlock "password" [ alice.Key, encrypt "password" bob ] |> await with
        | [ _, Error reason ] -> reason |> should haveSubstring "another account"
        | other -> failwith $"%A{other}"

    [<Fact>]
    let ``The prompt hands the password over once, and says what it did not open`` () =
        let model, ext = Unlock.init true |> Unlock.update (Unlock.UpdatePassword "secret") |> fst |> Unlock.update Unlock.Submit
        ext |> should equal (Unlock.UnlockWith "secret")
        model.Password |> should equal ""
        model.Trying |> should equal true
        // A second Enter while it tries does nothing
        Unlock.update Unlock.Submit model |> snd |> should equal Unlock.NoOp
        let model, _ = Unlock.update (Unlock.Tried ([ "Alice" ], [ "Carol", "That password does not open it." ])) model
        model.Shown |> should equal true
        model.Outcome |> should equal (Some "Unlocked: Alice.\nCarol: That password does not open it.")
        let model, _ = Unlock.update (Unlock.Tried ([ "Carol" ], [])) model
        model.Shown |> should equal false

    [<Fact>]
    let ``A locked account's actions say it is locked, a read-only account's that it has no key`` () =
        Common.needsSecretKey Signing.Locked "repost" |> should equal (Some (Common.lockedKey "repost"))
        Common.needsSecretKey Signing.NoKey "repost" |> should equal (Some (Common.noSecretKey "repost"))
        Common.needsSecretKey Signing.Ready "repost" |> should equal (None : string option)

type ``Adding an account with a password``() =

    let typing (text: string) (password: string) (again: string) =
        Navigation.init ()
        |> run Navigation.update [
            Navigation.ToggleAddAccount
            Navigation.UpdateNewAccountInput text
            Navigation.UpdateNewAccountPassword password
            Navigation.UpdateNewAccountPasswordAgain again ]

    [<Fact>]
    let ``An ncryptsec is opened by App, then added with it`` () =
        let someone = person ()
        let encrypted = encrypt "password" someone
        let model, ext = typing (EncryptedSecretKey.toString encrypted) "password" "" |> Navigation.update Navigation.AddAccount
        model.ResolvingKey |> should equal true
        match ext with
        | Navigation.ResolveAccountKey (KeyPasswords.ToOpen (_, "password")) -> ()
        | other -> failwith $"%A{other}"
        let model, ext = Navigation.update (Navigation.AccountKeyResolved (Ok (someone.Secret, Some encrypted))) model
        (match ext with Navigation.AccountAdded added -> hex added | other -> $"%A{other}") |> should equal (hex someone.Key)
        let added = model.Accounts |> List.exactlyOne
        Account.signing added |> should equal Signing.Ready
        added.Encrypted |> should equal (Some encrypted)
        model.NewAccountPassword |> should equal ""
        model.ShowAddAccount |> should equal false

    [<Fact>]
    let ``A wrong password keeps the ncryptsec typed, and clears the password`` () =
        let someone = person ()
        let ncryptsec = ncryptsecOf "password" someone
        let model, _ = typing ncryptsec "wrong" "" |> Navigation.update Navigation.AddAccount
        let model, ext = Navigation.update (Navigation.AccountKeyResolved (Error "That password does not open it.")) model
        ext |> should equal Navigation.NoOp
        model.Accounts |> should be Empty
        model.NewAccountInput |> should equal ncryptsec
        model.NewAccountPassword |> should equal ""
        model.NewAccountError |> should equal (Some "That password does not open it.")

    [<Fact>]
    let ``An nsec with two passwords that differ is not added`` () =
        let someone = person ()
        let model, ext = typing (Shareable.encodeNsec someone.Secret) "one" "two" |> Navigation.update Navigation.AddAccount
        ext |> should equal Navigation.NoOp
        model.Accounts |> should be Empty
        model.NewAccountError |> should equal (Some "The two passwords differ.")

    [<Fact>]
    let ``An nsec with a password is encrypted by App, without one it is added at once`` () =
        let someone = person ()
        match typing (Shareable.encodeNsec someone.Secret) "same" "same" |> Navigation.update Navigation.AddAccount with
        | _, Navigation.ResolveAccountKey (KeyPasswords.ToEncrypt (_, "same")) -> ()
        | _, other -> failwith $"%A{other}"
        let model, ext = typing (Shareable.encodeNsec someone.Secret) "" "" |> Navigation.update Navigation.AddAccount
        (match ext with Navigation.AccountAdded added -> hex added | other -> $"%A{other}") |> should equal (hex someone.Key)
        (model.Accounts |> List.exactlyOne).Encrypted |> should equal (None : EncryptedSecretKey option)

    [<Fact>]
    let ``The nsec of a locked account unlocks it, and it stays protected`` () =
        let someone = person ()
        let encrypted = encrypt "password" someone
        let model = { Navigation.init () with Accounts = [ Account.locked someone.Key encrypted ] }
        let model, _ = Navigation.addAccount (Account.create someone.Key (Some someone.Secret)) model
        let account = model.Accounts |> List.exactlyOne
        Account.signing account |> should equal Signing.Ready
        account.Encrypted |> should equal (Some encrypted)

type ``Settings > Account's secret key``() =

    let settings () =
        let noRules : SpamRulesFile.Loaded = { Text = ""; Problems = []; Failure = None; Applied = SpamRulesFile.NoRules; Rules = None }
        Settings.init PictureSettings.defaults [] [] (SpamRulesEditor.init "" None noRules)

    [<Fact>]
    let ``A new password is asked twice`` () =
        let model =
            settings ()
            |> run Settings.update [ Settings.TogglePasswordForm; Settings.UpdateKeyPassword "one"; Settings.UpdateKeyPasswordAgain "two" ]
        let model, ext = Settings.update Settings.SavePassword model
        ext |> should equal Settings.NoOp
        model.KeyRefusal |> should equal (Some "The two passwords differ.")
        model.KeyPassword |> should equal ""
        let model, ext =
            model
            |> run Settings.update [ Settings.UpdateKeyPassword "same"; Settings.UpdateKeyPasswordAgain "same" ]
            |> Settings.update Settings.SavePassword
        ext |> should equal (Settings.ProtectSecretKey "same")
        model.KeyWork |> should equal (Some "Encrypting the key…")
        model.KeyPassword |> should equal ""
        // Its answer closes the form
        let model, _ = Settings.update Settings.SecretKeyAccepted model
        model.KeyWork |> should equal (None : string option)
        model.SettingPassword |> should equal false

    [<Fact>]
    let ``A locked key is unlocked with the password typed`` () =
        let model, ext = settings () |> run Settings.update [ Settings.UpdateKeyPassword "password" ] |> Settings.update Settings.UnlockSecretKey
        ext |> should equal (Settings.UnlockSecretKeyWith "password")
        model.KeyPassword |> should equal ""
        let model, _ = Settings.update (Settings.SecretKeyRefused "That password does not open it.") model
        model.KeyWork |> should equal (None : string option)
        model.KeyRefusal |> should equal (Some "That password does not open it.")

    [<Fact>]
    let ``An ncryptsec typed for a read-only account is submitted with its password`` () =
        let ncryptsec = ncryptsecOf "password" (person ())
        let model, ext =
            settings ()
            |> run Settings.update [ Settings.UpdateSecretKeyInput ncryptsec; Settings.UpdateKeyPassword "password" ]
            |> Settings.update Settings.SubmitSecretKey
        match ext with
        | Settings.SecretKeySubmitted (KeyPasswords.ToOpen (_, "password")) -> ()
        | other -> failwith $"%A{other}"
        // Kept until its password opens it
        model.SecretKeyInput |> should equal ncryptsec
        model.KeyPassword |> should equal ""

type ``What App saves``() =

    // App with an Ndk that never connects, and its accounts file in a temp folder
    let appWith (accounts: Account list) =
        let folder = Directory.CreateTempSubdirectory("nostra-keys-").FullName
        let accountsFile = Path.Combine(folder, "accounts.json")
        match AccountStore.save accountsFile (saved accounts) with
        | Ok () -> ()
        | Error error -> failwith error
        let ndk = NdkClient.createWith NdkClient.coreConnector (Path.Combine(folder, "ndk")) (Nostra.Ndk.EventStore.createFileStore (Path.Combine(folder, "events.jsonl")))
        fst (App.initWith ndk accountsFile), accountsFile

    let update (msg: App.Msg) (model: App.Model) = AppUpdate.update msg model |> fst

    [<Fact>]
    let ``A locked account shows the prompt, and unlocking it does not write its nsec`` () =
        let someone = person ()
        let encrypted = encrypt "password" someone
        let model, accountsFile = appWith [ Account.locked someone.Key encrypted ]
        model.Unlock.Shown |> should equal true
        let model = update (App.AccountsUnlocked (None, [ someone.Key, Ok someone.Secret ])) model
        let account = model.Navigation.Accounts |> List.exactlyOne
        Account.signing account |> should equal Signing.Ready
        let text = File.ReadAllText accountsFile
        text |> should haveSubstring (EncryptedSecretKey.toString encrypted)
        text |> should not' (haveSubstring (Shareable.encodeNsec someone.Secret))

    [<Fact>]
    let ``Protecting a key rewrites the file without its nsec; removing the password puts it back`` () =
        let someone = person ()
        let model, accountsFile = appWith [ Account.create someone.Key (Some someone.Secret) ]
        model.Unlock.Shown |> should equal false
        File.ReadAllText accountsFile |> should haveSubstring (Shareable.encodeNsec someone.Secret)
        let encrypted = encrypt "password" someone
        let model = update (App.SetAccountKey (someone.Key, Some someone.Secret, Some encrypted)) model
        File.ReadAllText accountsFile |> should not' (haveSubstring (Shareable.encodeNsec someone.Secret))
        File.ReadAllText accountsFile |> should haveSubstring (EncryptedSecretKey.toString encrypted)
        update (App.SetAccountKey (someone.Key, Some someone.Secret, None)) model |> ignore
        File.ReadAllText accountsFile |> should haveSubstring (Shareable.encodeNsec someone.Secret)
