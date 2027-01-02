/// Accounts generated here and removed: the sidebar's form, Home's columns and compose box,
/// Settings > Account's card and what App saves
module AccountTests

open System.IO
open Xunit
open FsUnit.Xunit
open Nostra
open Nostra.Desktop
open Fixtures

let private alice, bob = person (), person ()

let private nameOf (key: AuthorId) =
    if hex key = hex alice.Key then "alice" elif hex key = hex bob.Key then "bob" else hex key

let private pageName (page: Home.Page) =
    match page with
    | Home.FeedPage (Follows feedOf) -> $"feed {nameOf feedOf}"
    | Home.FeedPage (Tagged (account, identifier)) -> $"tag feed {identifier} of {nameOf account}"
    | Home.ThreadPage thread -> $"thread {thread.Note.Content}"
    | Home.WelcomePage -> "welcome"
    | Home.MenuPage (account, page) -> $"{page} {nameOf account}"
    | Home.AppSettingsPage -> "app settings"
    | _ -> "another page"

/// Each column, left to right: its page and the account it acts as
let private columns (model: Home.Model) =
    model.Columns
    |> List.map (fun column ->
        let acting = column.Acting.Account |> Option.map nameOf |> Option.defaultValue "no one"
        $"{pageName column.Page} as {acting}")

let private columnShowing (name: string) (model: Home.Model) =
    model.Columns |> List.find (fun column -> pageName column.Page = name)

/// What App is asked to do, one message each
let rec private asked (msg: Home.ExternalMsg) =
    match msg with
    | Home.Batch msgs -> List.collect asked msgs
    | Home.NoOp -> []
    | msg -> [ msg ]

let private viewOf (who: Person) (signing: Signing) : Feed.AccountView =
    { Key = who.Key; Name = nameOf who.Key; Picture = None; Signing = signing; Mutes = Mutes.none
      Bookmarked = Set.empty; MuteBlocked = None; BookmarksBlocked = None; Followed = Set.empty
      Color = Avalonia.Media.Brushes.Gray }

/// Home with Alice's feed and Bob's, each acting as its account, both signing
let private home () =
    let model = Home.init () |> Home.withNewAccount alice.Key
    { model with Feed = Feed.withAccounts [ viewOf alice Signing.Ready; viewOf bob Signing.Ready ] model.Feed }
    |> run Home.update [ Home.OpenPage (bob.Key, HomePage, Home.AtEnd) ]

let private bobsNote = note bob 5.0 "hello"

let private removeBob = Home.AccountRemoved (bob.Key, [ alice.Key ])

// Keys encrypted at a low cost, so the tests run fast
let private encrypt (password: string) (secret: SecretKey) =
    match EncryptedSecretKey.encrypt password 4uy KeySecurity.Insecure secret with
    | Ok encrypted -> encrypted
    | Error error -> failwith $"%A{error}"

type ``Generating a key``() =

    let generated () =
        Navigation.init () |> run Navigation.update [ Navigation.ToggleAddAccount; Navigation.GenerateKey ]

    [<Fact>]
    let ``"Generate a new key" puts a new nsec in the box, hidden, and adds a new account from it`` () =
        let model = generated ()
        model.NewAccountInput |> should startWith "nsec1"
        TypedKey.holdsSecret model.NewAccountInput |> should equal true
        let model, ext = Navigation.update Navigation.AddAccount model
        let account = model.Accounts |> List.exactlyOne
        (match ext with Navigation.AccountCreated key -> hex key | other -> $"%A{other}") |> should equal (hex account.PublicKey)
        account.SecretKey |> Option.map (SecretKey.getPubKey >> hex) |> should equal (Some (hex account.PublicKey))
        // The form closes, and forgets the key
        model.NewAccountInput |> should equal ""
        model.Generated |> should equal (None : string option)

    [<Fact>]
    let ``Each key generated is another`` () =
        let first = (generated ()).NewAccountInput
        let second = (generated () |> Navigation.update Navigation.GenerateKey |> fst).NewAccountInput
        second |> should not' (equal first)

    [<Fact>]
    let ``A new key given a password is encrypted before its account is added, a new one still`` () =
        let model =
            generated ()
            |> run Navigation.update [ Navigation.UpdateNewAccountPassword "same"; Navigation.UpdateNewAccountPasswordAgain "same" ]
        let model, ext = Navigation.update Navigation.AddAccount model
        let secret =
            match ext with
            | Navigation.ResolveAccountKey (KeyPasswords.ToEncrypt (secret, "same")) -> secret
            | other -> failwith $"%A{other}"
        let encrypted = encrypt "same" secret
        let model, ext = Navigation.update (Navigation.AccountKeyResolved (Ok (secret, Some encrypted))) model
        (match ext with Navigation.AccountCreated key -> hex key | other -> $"%A{other}") |> should equal (hex (SecretKey.getPubKey secret))
        (model.Accounts |> List.exactlyOne).Encrypted |> should equal (Some encrypted)

    [<Fact>]
    let ``A key typed in its place is added as any other`` () =
        let model, ext =
            generated ()
            |> run Navigation.update [ Navigation.UpdateNewAccountInput (Shareable.encodeNsec alice.Secret) ]
            |> Navigation.update Navigation.AddAccount
        (match ext with Navigation.AccountAdded key -> hex key | other -> $"%A{other}") |> should equal (hex alice.Key)
        model.Generated |> should equal (None : string option)

type ``Removing an account``() =

    [<Fact>]
    let ``The sidebar drops it, and the accounts saved its secret key`` () =
        let model =
            Navigation.init ()
            |> Navigation.withSavedAccounts { Accounts = [ Account.create alice.Key (Some alice.Secret); Account.create bob.Key (Some bob.Secret) ]; Current = None }
            |> run Navigation.update [ Navigation.ToggleExpanded bob.Key ]
            |> Navigation.removeAccount bob.Key
        model.Accounts |> List.map (_.PublicKey >> nameOf) |> should equal [ "alice" ]
        model.Expanded |> should equal (Set.singleton (hex alice.Key))
        let json = AccountStore.encode (Navigation.savedAccounts None model)
        json |> should haveSubstring (Shareable.encodeNsec alice.Secret)
        json |> should not' (haveSubstring (Shareable.encodeNsec bob.Secret))

    [<Fact>]
    let ``Its columns close, and what they asked for; App settings acts as the first account left`` () =
        let bobsColumn = (columnShowing "feed bob" (home ())).Id
        let model =
            home ()
            |> run Home.update [
                Home.OpenPage (bob.Key, SettingsPage, Home.AtEnd)
                // A thread opened in Bob's column, which keeps his feed in its Back
                Home.ColumnFeedMsg (bobsColumn, Feed.ViewThread bobsNote)
                Home.OpenAppSettings (Home.RightOf bobsColumn) ]
        columns model |> should equal [ "feed alice as alice"; "thread hello as bob"; "app settings as bob"; "SettingsPage bob as bob" ]
        let model, msg = Home.update removeBob model
        columns model |> should equal [ "feed alice as alice"; "app settings as alice" ]
        asked msg |> List.exists (function Home.UnwatchThread column -> column = bobsColumn | _ -> false) |> should equal true
        Home.feedsShown model |> List.map (FeedOf.owner >> nameOf) |> should equal [ "alice" ]

    [<Fact>]
    let ``Cards set to act as it act as their column's account again`` () =
        let model = home () |> run Home.update [ Home.ColumnFeedMsg (0, Feed.ActAs (bobsNote, Some bob.Key)) ]
        (columnShowing "feed alice" model).Acting.OnBehalfOf.Count |> should equal 1
        let model, _ = Home.update removeBob model
        (columnShowing "feed alice" model).Acting.OnBehalfOf.IsEmpty |> should equal true

    [<Fact>]
    let ``A column that acts as another account is left as it was`` () =
        let model = home ()
        let before = columnShowing "feed alice" model
        let model, _ = Home.update removeBob model
        obj.ReferenceEquals(columnShowing "feed alice" model, before) |> should equal true

    [<Fact>]
    let ``Without an account left, the welcome screen shows`` () =
        let model = Home.init () |> Home.withNewAccount alice.Key
        let model, _ = Home.update (Home.AccountRemoved (alice.Key, [])) model
        columns model |> should equal [ "welcome as no one" ]

    [<Fact>]
    let ``The compose box writes what was written as it as the first account left that can publish`` () =
        let model =
            home ()
            |> run Home.update [ Home.ComposeMsg (Compose.OpenComposer bob.Key); Home.ComposeMsg (Compose.UpdateComposeText "draft") ]
        model.Compose.Account |> Option.map nameOf |> should equal (Some "bob")
        let model, _ = Home.update removeBob model
        model.Compose.Account |> Option.map nameOf |> should equal (Some "alice")
        model.Compose.Text |> should equal "draft"
        model.Compose.Open |> should equal true

    [<Fact>]
    let ``Without another account that can publish, the compose box writes as no account`` () =
        let model =
            { Compose.init () with Account = Some bob.Key; Text = "draft" }
            |> Compose.withoutAccount bob.Key None
        model.Account |> should equal (None : AuthorId option)
        model.Text |> should equal "draft"

type ``Settings > Account's Remove account``() =

    let settings () =
        let noRules : SpamRulesFile.Loaded = { Text = ""; Problems = []; Failure = None; Applied = SpamRulesFile.NoRules; Rules = None }
        Settings.init PictureSettings.defaults [] [] (SpamRulesEditor.init "" None noRules)

    [<Fact>]
    let ``It asks to confirm before it removes anything`` () =
        let model, ext = Settings.update Settings.ConfirmRemoval (settings ())
        ext |> should equal Settings.NoOp
        let model, ext = model |> run Settings.update [ Settings.ToggleRemoval ] |> Settings.update Settings.ConfirmRemoval
        ext |> should equal Settings.AccountRemovalConfirmed
        model.ConfirmingRemoval |> should equal false

    [<Fact>]
    let ``Cancel, another tab or another account forgets the confirmation`` () =
        let asking = settings () |> run Settings.update [ Settings.ToggleRemoval ]
        asking.ConfirmingRemoval |> should equal true
        (asking |> run Settings.update [ Settings.ToggleRemoval ]).ConfirmingRemoval |> should equal false
        (asking |> run Settings.update [ Settings.SwitchTab Settings.RelaysTab ]).ConfirmingRemoval |> should equal false
        (Settings.forAnotherAccount asking).ConfirmingRemoval |> should equal false

type ``What App forgets of an account removed``() =

    [<Fact>]
    let ``The accounts file loses its secret key, the settings file its proof of work`` () =
        let folder = Directory.CreateTempSubdirectory("nostra-accounts-").FullName
        let accountsFile = Path.Combine(folder, "accounts.json")
        let saved : AccountStore.Saved =
            { Accounts = [ Account.create alice.Key (Some alice.Secret); Account.create bob.Key (Some bob.Secret) ]; Current = Some bob.Key }
        match AccountStore.save accountsFile saved with
        | Ok () -> ()
        | Error error -> failwith error
        let settingsFile = SettingsStore.pathNextTo accountsFile
        match SettingsStore.save settingsFile { SettingsStore.defaults with ProofOfWork = Map.ofList [ hex alice.Key, 8; hex bob.Key, 12 ] } with
        | Ok () -> ()
        | Error error -> failwith error
        let ndk = NdkClient.createWith NdkClient.coreConnector (Path.Combine(folder, "ndk")) (Nostra.Ndk.EventStore.createFileStore (Path.Combine(folder, "events.jsonl")))
        let model = fst (App.initWith ndk accountsFile)
        let model = AppUpdate.update (App.RemoveAccount bob.Key) model |> fst
        model.Navigation.Accounts |> List.map (_.PublicKey >> nameOf) |> should equal [ "alice" ]
        let accounts = File.ReadAllText accountsFile
        accounts |> should haveSubstring (Shareable.encodeNsec alice.Secret)
        accounts |> should not' (haveSubstring (Shareable.encodeNsec bob.Secret))
        accounts |> should not' (haveSubstring (hex bob.Key))
        let settings = File.ReadAllText settingsFile
        settings |> should haveSubstring (hex alice.Key)
        settings |> should not' (haveSubstring (hex bob.Key))
