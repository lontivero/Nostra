module ZapTests

open System
open Xunit
open FsUnit.Xunit
open Nostra
open Nostra.Desktop
open Fixtures

let private alice, bob = person (), person ()

// The key Bob's Lightning server signs receipts with
let private lightningServer = (person ()).Key

let private bobsNote = note bob 5.0 "worth a zap"

// 2,121 sats (see Nostra.Tests' Bolt11Tests)
let private invoiceText = "lnbc21210n1p4n9kngpp5qe6cysjzfccfx6h8nwryyttdhuwgktx0e9ga58wj4en0wz7ytrpqsp5vkls2mn0na9c35tasmchmw6yl7awdfrccyg3ks9n5m6at5cn4xasxqyz5vqnp4qvyndeaqzman7h898jxm98dzkm0mlrsx36s93smrur7h0azyyuxc5rzjq25carzepgd4vqsyn44jrk85ezrpju92xyrk9apw4cdjh6yrwt5jgqqqqrt49lmtcqqqqqqqqqqq86qq9qrzjq24zzcghls5e84xngvfdz4ytpw5267v4hq7z39s7h8t3xswpeh50mapyqr6zgqqqq8hxk2qqae4jsqyugqcqzpudqq9qyyssqk20evs5z39ufc503f7af2nhwezr6nw257y2y2g0rsqehuwdgrccs973n5qmhk6dgtg5gm2rh9s8ywre26g7wk6hxm6tgdjuad8k6wcsq0x0lyl"
let private zapInvoice : Lnurl.ZapInvoice = { Invoice = (Bolt11.parse invoiceText).Value; Receipter = Some lightningServer }

/// A zap receipt of the note, of this invoice, signed by Bob's Lightning server, as the feed gets it
let private receipt (invoice: string) : Zap =
    { Id = (noteEvent alice 1.0 "a receipt's id").Id
      Note = Some bobsNote.Id
      Address = None
      Sender = Some alice.Key
      Sats = 2121L
      Comment = ""
      CreatedAt = DateTime.UtcNow
      Invoice = Some invoice
      Receipter = lightningServer }

let private viewOf (who: Person) (signing: Signing) : Feed.AccountView =
    { Key = who.Key; Name = "alice"; Picture = None; Signing = signing; Mutes = Mutes.none
      Bookmarked = Set.empty; MuteBlocked = None; BookmarksBlocked = None; Followed = Set.empty
      Color = Avalonia.Media.Brushes.Gray }

/// Home with Alice's feed in column 0, Alice signing there or not
let private home (signing: Signing) =
    let model = Home.init () |> Home.withNewAccount alice.Key
    { model with Feed = Feed.withAccounts [ viewOf alice signing ] model.Feed }

/// What App is asked to do, one message each
let rec private asked (msg: Home.ExternalMsg) =
    match msg with
    | Home.Batch msgs -> List.collect asked msgs
    | Home.NoOp -> []
    | msg -> [ msg ]

let private invoicesAsked (msg: Home.ExternalMsg) =
    asked msg |> List.choose (function
        | Home.AskZapInvoice zap ->
            let target = match zap.Target with ZapNote note -> note.Content | ZapProfile author -> $"profile {hex author}"
            Some (zap.Id, hex zap.Account, target, zap.Lightning, zap.Sats)
        | _ -> None)

/// The amount picker's choice on Bob's note, in Alice's feed
let private zap (sats: int64) = Home.ColumnFeedMsg (0, Feed.ZapRequested (alice.Key, ZapNote bobsNote, "bob@wallet.example.com", sats, Nostra.Zap.Public))

/// The amount picker's choice on Bob's page: his profile, privately
let private zapProfile (sats: int64) = Home.ColumnFeedMsg (0, Feed.ZapRequested (alice.Key, ZapProfile bob.Key, "bob@wallet.example.com", sats, Nostra.Zap.Private))

let private closed (msg: Home.ExternalMsg) =
    asked msg |> List.choose (function Home.ZapClosed id -> Some id | _ -> None)

let private stage (model: Home.Model) = model.Zap |> Option.map _.Stage

type ``Zapping a note``() =

    [<Fact>]
    let ``An amount chosen opens the zap dialog, and App is asked for the invoice`` () =
        let model, msg = home Signing.Ready |> Home.update (zap 21L)
        stage model |> should equal (Some ZapDialog.Asking)
        model.Zap |> Option.map _.Sats |> should equal (Some 21L)
        invoicesAsked msg |> should equal [ 0, hex alice.Key, "worth a zap", "bob@wallet.example.com", 21L ]

    [<Fact>]
    let ``An amount typed in the picker zaps too, up to the most one zap pays`` () =
        let model, msg = home Signing.Ready |> Home.update (zap 777L)
        model.Zap |> Option.map _.Sats |> should equal (Some 777L)
        invoicesAsked msg |> List.map (fun (_, _, _, _, sats) -> sats) |> should equal [ 777L ]
        for sats in [ 0L; -5L; ZapAmounts.maxSats + 1L ] do
            let model, msg = home Signing.Ready |> Home.update (zap sats)
            model.Zap |> should equal (None: ZapDialog.Model option)
            invoicesAsked msg |> should be Empty

    [<Fact>]
    let ``The picker's box takes a whole number of sats, its thousands separated or not`` () =
        [ "777"; " 2,500 "; "2 500"; "1_000_000" ] |> List.map ZapAmounts.parse |> should equal [ Some 777L; Some 2500L; Some 2500L; Some 1_000_000L ]
        [ ""; "0"; "-5"; "2.5"; "lots"; "1000001" ] |> List.choose ZapAmounts.parse |> should equal ([]: int64 list)
        ZapAmounts.refusal "" |> should equal (None: string option)
        ZapAmounts.refusal "777" |> should equal (None: string option)
        ZapAmounts.refusal "2.5" |> should equal (Some "An amount is a whole number of sats, from 1 to 1,000,000.")

    [<Fact>]
    let ``An account that cannot sign does not zap`` () =
        for signing in [ Signing.NoKey; Signing.Locked ] do
            let model, msg = home signing |> Home.update (zap 21L)
            model.Zap |> should equal (None: ZapDialog.Model option)
            invoicesAsked msg |> should be Empty

    [<Fact>]
    let ``The invoice shows when App answers, and an answer for a zap replaced does not`` () =
        let model = home Signing.Ready |> run Home.update [ zap 21L; zap 42L ]
        model.Zap |> Option.map (fun zap -> zap.Id, zap.Sats) |> should equal (Some (1, 42L))
        let late = model |> run Home.update [ Home.ZapMsg (ZapDialog.InvoiceReceived (0, Ok zapInvoice)) ]
        stage late |> should equal (Some ZapDialog.Asking)
        let answered = model |> run Home.update [ Home.ZapMsg (ZapDialog.InvoiceReceived (1, Ok zapInvoice)) ]
        stage answered |> should equal (Some (ZapDialog.Invoice zapInvoice))

    [<Fact>]
    let ``The receipt of its invoice says it was paid; another zap's does not`` () =
        let shown = home Signing.Ready |> run Home.update [ zap 2121L; Home.ZapMsg (ZapDialog.InvoiceReceived (0, Ok zapInvoice)) ]
        let other = shown |> run Home.update [ Home.FeedMsg (Feed.ZapReceived (receipt "lnbc1other")) ]
        stage other |> should equal (Some (ZapDialog.Invoice zapInvoice))
        let paid = shown |> run Home.update [ Home.FeedMsg (Feed.ZapReceived (receipt invoiceText)) ]
        stage paid |> should equal (Some (ZapDialog.Paid zapInvoice))
        // The feed counts it all the same
        (NoteInteractions.ofNote bobsNote.Id paid.Feed.Interactions).Zaps.Count |> should equal 1

    [<Fact>]
    let ``A failure is asked again, and Close closes the dialog`` () =
        let failed = home Signing.Ready |> run Home.update [ zap 21L; Home.ZapMsg (ZapDialog.InvoiceReceived (0, Error "wallet.example.com did not answer in time")) ]
        stage failed |> should equal (Some (ZapDialog.Failed "wallet.example.com did not answer in time"))
        let again, msg = failed |> Home.update (Home.ZapMsg ZapDialog.Retry)
        stage again |> should equal (Some ZapDialog.Asking)
        invoicesAsked msg |> should equal [ 0, hex alice.Key, "worth a zap", "bob@wallet.example.com", 21L ]
        let closed = again |> run Home.update [ Home.ZapMsg ZapDialog.Close ]
        closed.Zap |> should equal (None: ZapDialog.Model option)

    [<Fact>]
    let ``An invoice that expired is asked again`` () =
        let shown = home Signing.Ready |> run Home.update [ zap 2121L; Home.ZapMsg (ZapDialog.InvoiceReceived (0, Ok zapInvoice)) ]
        let again, msg = shown |> Home.update (Home.ZapMsg ZapDialog.Retry)
        stage again |> should equal (Some ZapDialog.Asking)
        invoicesAsked msg |> List.length |> should equal 1
        // Paid, it is not
        let paid = shown |> run Home.update [ Home.FeedMsg (Feed.ZapReceived (receipt invoiceText)) ]
        paid |> Home.update (Home.ZapMsg ZapDialog.Retry) |> snd |> invoicesAsked |> should be Empty

type ``The zap amounts (App settings > Zaps)``() =

    let noRules : SpamRulesFile.Loaded = { Text = ""; Problems = []; Failure = None; Applied = SpamRulesFile.NoRules; Rules = None }

    let settings () = Settings.init PictureSettings.defaults [] [] (SpamRulesEditor.init "" None noRules)

    let typed (text: string) (model: Settings.Model) = Settings.update (Settings.UpdateZapAmountInput text) model |> fst

    [<Fact>]
    let ``They start as 21, 42, 100, 500, 1000 and 2100 sats`` () =
        (settings ()).ZapAmounts |> should equal [ 21L; 42L; 100L; 500L; 1000L; 2100L ]

    [<Fact>]
    let ``An amount typed is added in its place, and saved`` () =
        let model, msg = settings () |> typed "2,500" |> Settings.update Settings.AddZapAmount
        model.ZapAmounts |> should equal [ 21L; 42L; 100L; 500L; 1000L; 2100L; 2500L ]
        model.ZapAmountInput |> should equal ""
        msg |> should equal (Settings.ZapAmountsChanged model.ZapAmounts)

    [<Fact>]
    let ``An amount that is none, or offered already, is not added, and the box says why`` () =
        let notANumber = settings () |> typed "lots"
        Settings.zapAmountRefusal notANumber |> should equal (Some "An amount is a whole number of sats, from 1 to 1,000,000.")
        Settings.update Settings.AddZapAmount notANumber |> snd |> should equal Settings.NoOp
        Settings.zapAmountRefusal (settings () |> typed "0") |> should equal (Some "An amount is a whole number of sats, from 1 to 1,000,000.")
        let offered = settings () |> typed "42"
        Settings.zapAmountRefusal offered |> should equal (Some "The zap button offers 42 sats already.")
        Settings.update Settings.AddZapAmount offered |> snd |> should equal Settings.NoOp
        // Nothing typed: the button waits, without a reason
        Settings.zapAmountRefusal (settings ()) |> should equal (None: string option)

    [<Fact>]
    let ``An amount is removed, but not the last one; the first ones come back`` () =
        let model, msg = settings () |> Settings.update (Settings.RemoveZapAmount 42L)
        model.ZapAmounts |> should equal [ 21L; 100L; 500L; 1000L; 2100L ]
        msg |> should equal (Settings.ZapAmountsChanged model.ZapAmounts)
        let one = { model with ZapAmounts = [ 21L ] }
        Settings.update (Settings.RemoveZapAmount 21L) one |> should equal (one, Settings.NoOp)
        let restored, msg = Settings.update Settings.RestoreZapAmounts one
        restored.ZapAmounts |> should equal ZapAmounts.defaults
        msg |> should equal (Settings.ZapAmountsChanged ZapAmounts.defaults)

    [<Fact>]
    let ``They are saved in settings.json, and read back`` () =
        let saved = { SettingsStore.defaults with ZapAmounts = [ 10L; 5000L ] }
        SettingsStore.encode saved |> SettingsStore.decode |> Result.map _.ZapAmounts |> should equal (Ok [ 10L; 5000L ]: Result<int64 list, string>)

    [<Fact>]
    let ``A file without them, or with none that reads, offers the first ones`` () =
        let amountsOf (json: string) = SettingsStore.decode json |> Result.map _.ZapAmounts
        amountsOf "{}" |> should equal (Ok ZapAmounts.defaults: Result<int64 list, string>)
        amountsOf """{"zapAmounts": []}""" |> should equal (Ok ZapAmounts.defaults: Result<int64 list, string>)
        amountsOf """{"zapAmounts": "lots"}""" |> should equal (Ok ZapAmounts.defaults: Result<int64 list, string>)
        // What is no amount is left out; the others are put in order, once each
        amountsOf """{"zapAmounts": [500, "x", 21, -5, 21, 99999999]}""" |> should equal (Ok [ 21L; 500L ]: Result<int64 list, string>)

type ``Zapping a profile, privately or not``() =

    [<Fact>]
    let ``An amount chosen on an author's page zaps their profile, privately when chosen`` () =
        let model, msg = home Signing.Ready |> Home.update (zapProfile 100L)
        model.Zap |> Option.map (fun zap -> zap.Target, zap.Privacy) |> should equal (Some (ZapProfile bob.Key, Nostra.Zap.Private))
        invoicesAsked msg |> should equal [ 0, hex alice.Key, $"profile {hex bob.Key}", "bob@wallet.example.com", 100L ]
        asked msg |> List.choose (function Home.AskZapInvoice zap -> Some zap.Privacy | _ -> None) |> should equal [ Nostra.Zap.Private ]

    [<Fact>]
    let ``The receipt of a profile zap says it was paid, and counts for no note`` () =
        let shown = home Signing.Ready |> run Home.update [ zapProfile 2121L; Home.ZapMsg (ZapDialog.InvoiceReceived (0, Ok zapInvoice)) ]
        let paid = shown |> run Home.update [ Home.FeedMsg (Feed.ZapReceived { receipt invoiceText with Note = None }) ]
        stage paid |> should equal (Some (ZapDialog.Paid zapInvoice))
        (NoteInteractions.ofNote bobsNote.Id paid.Feed.Interactions).Zaps.Count |> should equal 0

    [<Fact>]
    let ``A receipt that the payee's server did not sign does not say it was paid`` () =
        let shown = home Signing.Ready |> run Home.update [ zap 2121L; Home.ZapMsg (ZapDialog.InvoiceReceived (0, Ok zapInvoice)) ]
        let forged = shown |> run Home.update [ Home.FeedMsg (Feed.ZapReceived { receipt invoiceText with Receipter = bob.Key }) ]
        stage forged |> should equal (Some (ZapDialog.Invoice zapInvoice))
        // A server that publishes no receipts: none says it was paid
        let unreceipted = home Signing.Ready |> run Home.update [ zap 2121L; Home.ZapMsg (ZapDialog.InvoiceReceived (0, Ok { zapInvoice with Receipter = None })) ]
        unreceipted |> run Home.update [ Home.FeedMsg (Feed.ZapReceived (receipt invoiceText)) ] |> stage
        |> should equal (Some (ZapDialog.Invoice { zapInvoice with Receipter = None }))

    [<Fact>]
    let ``App stops waiting for a receipt when the dialog closes, or another zap replaces it`` () =
        let first, _ = home Signing.Ready |> Home.update (zap 21L)
        let second, msg = first |> Home.update (zapProfile 42L)
        closed msg |> should equal [ 0 ]
        invoicesAsked msg |> List.map (fun (id, _, _, _, _) -> id) |> should equal [ 1 ]
        let _, msg = second |> Home.update (Home.ZapMsg ZapDialog.Close)
        closed msg |> should equal [ 1 ]
