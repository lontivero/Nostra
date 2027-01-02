module ColumnTests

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
    | _ -> "another page"

/// Each column, left to right: its id and its page
let private columns (model: Home.Model) = model.Columns |> List.map (fun column -> $"{column.Id}: {pageName column.Page}")

let private column (id: int) (model: Home.Model) = model.Columns |> List.find (fun column -> column.Id = id)

let private backOf (id: int) (model: Home.Model) = (column id model).Back |> List.map pageName

/// What App is asked to do, one message each
let rec private asked (msg: Home.ExternalMsg) =
    match msg with
    | Home.Batch msgs -> List.collect asked msgs
    | Home.NoOp -> []
    | msg -> [ msg ]

/// Home once Alice, who follows Bob, is added: her feed in column 0
let private home () =
    Home.init ()
    |> Home.withNewAccount alice.Key
    |> run Home.update [ Home.FeedMsg (Feed.FeedAuthors (alice.Key, [ bob.Key ])) ]

let private bobsNote = note bob 5.0 "hello"

let private openThread = Home.ColumnFeedMsg (0, Feed.ViewThread bobsNote)
let private openThreadRight = Home.ColumnFeedMsg (0, Feed.OpenRight (Feed.ViewThread bobsNote))

type ``Home's columns``() =

    [<Fact>]
    let ``The first account turns the welcome screen into its feed, acting as it`` () =
        let model = home ()
        columns model |> should equal [ "0: feed alice" ]
        (column 0 model).Acting.Account |> Option.map hex |> should equal (Some (hex alice.Key))

    [<Fact>]
    let ``A card's thread opens in its column, and Back shows the feed again`` () =
        let model, msg = home () |> Home.update openThread
        columns model |> should equal [ "0: thread hello" ]
        backOf 0 model |> should equal [ "feed alice" ]
        asked msg |> List.exists (function Home.WatchThread (0, note) -> note.Content = "hello" | _ -> false) |> should equal true
        let back, msg = model |> Home.update (Home.GoBack 0)
        columns back |> should equal [ "0: feed alice" ]
        backOf 0 back |> should be Empty
        asked msg |> List.exists (function Home.UnwatchThread 0 -> true | _ -> false) |> should equal true

    [<Fact>]
    let ``Open right puts it in a new column right of the card's, acting as that column's account`` () =
        let model = home () |> run Home.update [ openThreadRight ]
        columns model |> should equal [ "0: feed alice"; "1: thread hello" ]
        (column 1 model).Acting.Account |> Option.map hex |> should equal (Some (hex alice.Key))

    [<Fact>]
    let ``What the column right of it shows already is scrolled to, not opened again`` () =
        let once = home () |> run Home.update [ openThreadRight ]
        let twice = once |> run Home.update [ openThreadRight ]
        columns twice |> should equal [ "0: feed alice"; "1: thread hello" ]
        fst twice.Revealed |> should be (greaterThan (fst once.Revealed))

    [<Fact>]
    let ``A dragged column goes where it is dropped`` () =
        let model = home () |> run Home.update [ openThreadRight; Home.MoveColumn (1, 0) ]
        columns model |> should equal [ "1: thread hello"; "0: feed alice" ]

    [<Fact>]
    let ``Closing the column shown alone shows the others again`` () =
        let maximized = home () |> run Home.update [ openThreadRight; Home.ToggleMaximized 1 ]
        maximized.Maximized |> should equal (Some 1)
        let closed, msg = maximized |> Home.update (Home.CloseColumn 1)
        columns closed |> should equal [ "0: feed alice" ]
        closed.Maximized |> should equal (None: int option)
        asked msg |> List.exists (function Home.UnwatchThread 1 -> true | _ -> false) |> should equal true

    [<Fact>]
    let ``The feed opened in a column leaves the Back of the column that held it`` () =
        // The thread replaced the feed in column 0, whose Back keeps it; then the feed opens on the right
        let model = home () |> run Home.update [ openThread; Home.OpenPage (alice.Key, HomePage, Home.RightOf 0) ]
        columns model |> should equal [ "0: thread hello"; "1: feed alice" ]
        backOf 0 model |> should be Empty
