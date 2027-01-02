module TagFeedTests

open System
open System.IO
open Xunit
open FsUnit.Xunit
open Nostra
open Nostra.Desktop
open Fixtures

let private alice, bob, carol = person (), person (), person ()

let private nameOf (key: AuthorId) =
    if hex key = hex alice.Key then "alice" elif hex key = hex bob.Key then "bob" else "carol"

// ---- Settings > Feeds ----

/// Settings > Feeds once Alice's relays answered: her feeds can change
let private searched () = TagFeeds.init () |> TagFeeds.update TagFeeds.SearchEnded |> fst

let private typed (name: string) (hashtags: string) (model: TagFeeds.Model) =
    model |> run TagFeeds.update [ TagFeeds.UpdateNewName name; TagFeeds.UpdateNewTags hashtags ]

/// The tags App publishes for a message, and when
let private published (extMsg: TagFeeds.ExternalMsg) =
    match extMsg with
    | TagFeeds.SetChanged (tags, publishedAt) -> tags, publishedAt
    | other -> failwith $"nothing published: {other}"

let private hashtagsOf (model: TagFeeds.Model) =
    TagFeeds.sets model |> List.map (fun set -> set.Title, set.Hashtags)

/// One of Alice's sets, as a relay sends it
let private setEvent (minutesAgo: float) (tags: Tag list) = Event.create Kind.InterestSet tags "" |> signed alice minutesAgo

type ``Settings > Feeds``() =

    [<Fact>]
    let ``Create publishes a set named and tagged as typed, then clears the boxes`` () =
        let model, extMsg = searched () |> typed "Bitcoin & Lightning" "#Bitcoin, lightning #bitcoin" |> TagFeeds.update TagFeeds.Create
        let tags, _ = published extMsg
        tags |> should equal [ Tag ("d", [ "bitcoin-lightning" ]); Tag ("title", [ "Bitcoin & Lightning" ]); Tag ("t", [ "bitcoin" ]); Tag ("t", [ "lightning" ]) ]
        hashtagsOf model |> should equal [ "Bitcoin & Lightning", [ "bitcoin"; "lightning" ] ]
        model.NewName |> should equal ""
        model.NewTags |> should equal ""

    [<Fact>]
    let ``A feed needs a name, a hashtag, and a name of its own`` () =
        let refusal name hashtags model =
            let model, extMsg = model |> typed name hashtags |> TagFeeds.update TagFeeds.Create
            extMsg |> should equal TagFeeds.NoOp
            model.Refusal
        searched () |> refusal "" "#nostr" |> should equal (Some "Give the feed a name: Bitcoin.")
        searched () |> refusal "Nostr" "# ," |> should equal (Some "Give it a hashtag or more: #bitcoin #lightning.")
        let withNostr = searched () |> typed "Nostr" "nostr" |> TagFeeds.update TagFeeds.Create |> fst
        withNostr |> refusal "NOSTR" "#zaps" |> should equal (Some "There is a tag feed named NOSTR already.")

    [<Fact>]
    let ``Nothing is created before the account's relays answered`` () =
        let model, extMsg = TagFeeds.init () |> typed "Nostr" "nostr" |> TagFeeds.update TagFeeds.Create
        extMsg |> should equal TagFeeds.NoOp
        TagFeeds.sets model |> should be Empty

    [<Fact>]
    let ``Hashtags added or taken out publish the set again, dated after, its other tags kept`` () =
        let image = Tag ("image", [ "https://example.com/nix.png" ])
        let received = searched () |> TagFeeds.update (TagFeeds.SetReceived (setEvent 10.0 [ Tag ("d", [ "nix" ]); Tag ("title", [ "Nix" ]); image; Tag ("t", [ "nixos" ]) ])) |> fst
        let added, addedMsg = received |> run TagFeeds.update [ TagFeeds.UpdateFeedTags ("nix", "#Nix #nixos") ] |> TagFeeds.update (TagFeeds.AddTags "nix")
        let addedTags, addedAt = published addedMsg
        addedTags |> should equal [ Tag ("d", [ "nix" ]); Tag ("title", [ "Nix" ]); image; Tag ("t", [ "nixos" ]); Tag ("t", [ "nix" ]) ]
        added.Feeds["nix"].NewTags |> should equal ""
        let removed, removedMsg = added |> TagFeeds.update (TagFeeds.RemoveTag ("nix", "nixos"))
        let removedTags, removedAt = published removedMsg
        removedTags |> should equal [ Tag ("d", [ "nix" ]); Tag ("title", [ "Nix" ]); image; Tag ("t", [ "nix" ]) ]
        removedAt |> should be (greaterThan addedAt)
        hashtagsOf removed |> should equal [ "Nix", [ "nix" ] ]

    [<Fact>]
    let ``Delete asks first, then publishes the deletion; the version deleted stays deleted, a newer one shows`` () =
        let version = setEvent 10.0 [ Tag ("d", [ "nix" ]); Tag ("title", [ "Nix" ]); Tag ("t", [ "nixos" ]) ]
        let received = searched () |> TagFeeds.update (TagFeeds.SetReceived version) |> fst
        received |> TagFeeds.update (TagFeeds.ConfirmDeletion "nix") |> snd |> should equal TagFeeds.NoOp
        let asked = received |> TagFeeds.update (TagFeeds.AskDeletion "nix") |> fst
        asked |> TagFeeds.update TagFeeds.CancelDeletion |> fst |> _.Confirming |> should equal None
        let deleted, extMsg = asked |> TagFeeds.update (TagFeeds.ConfirmDeletion "nix")
        match extMsg with
        | TagFeeds.SetDeleted ("nix", versions, deletedAt) ->
            versions |> List.map EventId.toHex |> should equal [ EventId.toHex version.Id ]
            deletedAt |> should be (greaterThan version.CreatedAt)
        | other -> failwith $"no deletion: {other}"
        TagFeeds.sets deleted |> should be Empty
        // A relay that did not delete it sends it again
        deleted |> TagFeeds.update (TagFeeds.SetReceived version) |> fst |> TagFeeds.sets |> should be Empty
        let newer = { Event.create Kind.InterestSet [ Tag ("d", [ "nix" ]); Tag ("title", [ "Nix again" ]) ] "" with CreatedAt = DateTime.UtcNow.AddMinutes 5.0 } |> Event.sign alice.Secret
        deleted |> TagFeeds.update (TagFeeds.SetReceived newer) |> fst |> hashtagsOf |> should equal [ "Nix again", List.empty<string> ]

    [<Fact>]
    let ``A set made here learns the id it was signed with, which its deletion names`` () =
        let created, extMsg = searched () |> typed "Nostr" "nostr" |> TagFeeds.update TagFeeds.Create
        let tags, publishedAt = published extMsg
        // Signing adds the client tag
        let signedHere = { Event.create Kind.InterestSet (tags @ [ Tag ("client", [ "Nostra" ]) ]) "" with CreatedAt = publishedAt } |> Event.sign alice.Secret
        let model = created |> run TagFeeds.update [ TagFeeds.SetSigned signedHere; TagFeeds.AskDeletion "nostr" ]
        match model |> TagFeeds.update (TagFeeds.ConfirmDeletion "nostr") |> snd with
        | TagFeeds.SetDeleted ("nostr", versions, _) -> versions |> List.map EventId.toHex |> should equal [ EventId.toHex signedHere.Id ]
        | other -> failwith $"no deletion: {other}"

    [<Fact>]
    let ``A deletion request published elsewhere deletes the set it names`` () =
        let received =
            searched ()
            |> run TagFeeds.update
                [ TagFeeds.SetReceived (setEvent 10.0 [ Tag ("d", [ "nix" ]); Tag ("t", [ "nixos" ]) ])
                  TagFeeds.SetReceived (setEvent 10.0 [ Tag ("d", [ "zaps" ]); Tag ("t", [ "zaps" ]) ]) ]
        let deletion = Event.createAddressDeletionRequest [ InterestSet.address alice.Key "nix" ] [] "" |> signed alice 1.0
        received |> TagFeeds.update (TagFeeds.DeletionReceived deletion) |> fst |> TagFeeds.sets |> List.map _.Identifier |> should equal [ "zaps" ]

// ---- A tag feed's notes ----

let private bitcoinFeed = Tagged (alice.Key, "bitcoin")

let private tagged (author: Person) (minutesAgo: float) (hashtags: string list) (text: string) =
    Event.create Kind.Text (hashtags |> List.map (fun tag -> Tag ("t", [ tag ]))) text |> signed author minutesAgo |> shown

let private tagFeed (hashtags: string list) =
    Feed.init ()
    |> Feed.withFeeds [ bitcoinFeed ]
    |> run Feed.update [ Feed.FeedTags (bitcoinFeed, "Bitcoin", hashtags) ]

let private listed (model: Feed.Model) =
    (Feed.feedList bitcoinFeed model |> Option.get).Events |> List.map _.Content

type ``A tag feed's notes``() =

    [<Fact>]
    let ``It lists the notes tagged with its hashtags, whoever wrote them, and no replies`` () =
        let parent = noteEvent carol 20.0 "parent"
        let replyTagged = Event.createReplyEvent parent "" "a reply" |> fun reply -> { reply with Tags = reply.Tags @ [ Tag ("t", [ "bitcoin" ]) ] } |> signed bob 1.0 |> shown
        let model =
            tagFeed [ "bitcoin"; "lightning" ]
            |> run Feed.update
                [ Feed.EventReceived (tagged bob 5.0 [ "Bitcoin" ] "bob's")
                  Feed.EventReceived (tagged carol 4.0 [ "#lightning" ] "carol's")
                  Feed.EventReceived (tagged carol 3.0 [ "nostr" ] "untagged")
                  Feed.EventReceived (note alice 2.0 "alice's own")
                  Feed.EventReceived replyTagged ]
        listed model |> should equal [ "carol's"; "bob's" ]
        (Feed.feedList bitcoinFeed model |> Option.get).Title |> should equal (Some "Bitcoin")

    [<Fact>]
    let ``Its hashtags changed, the notes of those it lost go`` () =
        let model =
            tagFeed [ "bitcoin"; "lightning" ]
            |> run Feed.update
                [ Feed.EventReceived (tagged bob 5.0 [ "bitcoin" ] "bitcoin")
                  Feed.EventReceived (tagged bob 4.0 [ "lightning" ] "lightning")
                  Feed.FeedTags (bitcoinFeed, "Bitcoin", [ "bitcoin" ]) ]
        listed model |> should equal [ "bitcoin" ]

// ---- Choosing what an account's Home shows ----

let private pageName (page: Home.Page) =
    match page with
    | Home.FeedPage (Follows author) -> $"feed {nameOf author}"
    | Home.FeedPage (Tagged (account, identifier)) -> $"tag feed {identifier} of {nameOf account}"
    | Home.ThreadPage thread -> $"thread {thread.Note.Content}"
    | _ -> "another page"

let private columns (model: Home.Model) = model.Columns |> List.map (fun column -> $"{column.Id}: {pageName column.Page}")

let rec private asked (msg: Home.ExternalMsg) =
    match msg with
    | Home.Batch msgs -> List.collect asked msgs
    | Home.NoOp -> []
    | msg -> [ msg ]

/// Home once Alice is added: her feed in column 0
let private home () = Home.init () |> Home.withNewAccount alice.Key

type ``Choosing what an account's Home shows``() =

    [<Fact>]
    let ``A tag feed chosen shows in its Home's column in place of its feed, in no Back, and App saves it`` () =
        let model, msg = home () |> Home.update (Home.ChooseFeed (alice.Key, Some "bitcoin"))
        columns model |> should equal [ "0: tag feed bitcoin of alice" ]
        model.Columns.Head.Back |> should be Empty
        asked msg |> List.exists (function Home.HomeFeedChosen (account, Some "bitcoin") -> hex account = hex alice.Key | _ -> false) |> should equal true
        Home.feedsShown model |> List.map FeedOf.key |> should equal [ FeedOf.key bitcoinFeed ]
        Home.showsPage alice.Key HomePage model |> should equal true
        let back = model |> run Home.update [ Home.ChooseFeed (alice.Key, None) ]
        columns back |> should equal [ "0: feed alice" ]

    [<Fact>]
    let ``Without its Home's column, the feed chosen opens at the end, and the sidebar's Home opens it`` () =
        let closed = home () |> run Home.update [ Home.CloseColumn 0 ]
        let model = closed |> run Home.update [ Home.ChooseFeed (alice.Key, Some "bitcoin") ]
        columns model |> should equal [ "1: tag feed bitcoin of alice" ]
        let reopened = model |> run Home.update [ Home.CloseColumn 1; Home.OpenPage (alice.Key, HomePage, Home.AtEnd) ]
        columns reopened |> should equal [ "2: tag feed bitcoin of alice" ]

    [<Fact>]
    let ``A card's thread covers a tag feed, and Back shows it again`` () =
        let model = home () |> run Home.update [ Home.ChooseFeed (alice.Key, Some "bitcoin"); Home.ColumnFeedMsg (0, Feed.ViewThread (tagged bob 1.0 [ "bitcoin" ] "hello")) ]
        columns model |> should equal [ "0: thread hello" ]
        model |> run Home.update [ Home.GoBack 0 ] |> columns |> should equal [ "0: tag feed bitcoin of alice" ]

// ---- What App does with them ----

type ``What App does with tag feeds``() =

    [<Fact>]
    let ``The feed chosen is saved in settings.json; deleted, the Home shows whom the account follows`` () =
        let folder = Directory.CreateTempSubdirectory("nostra-tag-feeds-").FullName
        let accountsFile = Path.Combine(folder, "accounts.json")
        match AccountStore.save accountsFile { Accounts = [ Account.create alice.Key (Some alice.Secret) ]; Current = None } with
        | Ok () -> ()
        | Error error -> failwith error
        let ndk = NdkClient.createWith NdkClient.coreConnector (Path.Combine(folder, "ndk")) (Nostra.Ndk.EventStore.createFileStore (Path.Combine(folder, "events.jsonl")))
        let update msg model = AppUpdate.update msg model
        let toFeeds msg = App.SettingsMsg (alice.Key, Settings.TagFeedsMsg msg)
        let model =
            fst (App.initWith ndk accountsFile)
            |> run update
                [ App.StartSession
                  toFeeds (TagFeeds.SetReceived (setEvent 10.0 (InterestSet.create "bitcoin" "Bitcoin" [ "bitcoin" ])))
                  toFeeds TagFeeds.SearchEnded
                  App.HomeMsg (Home.ChooseFeed (alice.Key, Some "bitcoin")) ]
        model.Home.Columns |> List.map (_.Page >> pageName) |> should equal [ "tag feed bitcoin of alice" ]
        (Feed.feedList bitcoinFeed model.Home.Feed |> Option.get).Tags |> should equal (Set.ofList [ "bitcoin" ])
        model.TagFeeds.ContainsKey (FeedOf.key bitcoinFeed) |> should equal true
        let settingsFile = SettingsStore.pathNextTo accountsFile
        (SettingsStore.load settingsFile |> Result.toOption |> Option.get).HomeFeeds |> should equal (Map.ofList [ hex alice.Key, "bitcoin" ])
        // Deleted here: App asks Home to show her follows again, as the command App returns says
        let deleted, _ = model |> run update [ toFeeds (TagFeeds.AskDeletion "bitcoin") ] |> update (toFeeds (TagFeeds.ConfirmDeletion "bitcoin"))
        let shown = deleted |> run update [ App.HomeMsg (Home.ChooseFeed (alice.Key, None)) ]
        shown.Home.Columns |> List.map (_.Page >> pageName) |> should equal [ "feed alice" ]
        shown.TagFeeds.IsEmpty |> should equal true
        (SettingsStore.load settingsFile |> Result.toOption |> Option.get).HomeFeeds.IsEmpty |> should equal true
