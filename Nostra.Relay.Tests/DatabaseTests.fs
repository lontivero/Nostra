module DatabaseTests

open System
open Fumble
open Microsoft.Data.Sqlite
open Thoth.Json.Net
open Xunit
open FsUnit.Xunit
open Nostra

/// A database in memory, which lasts while the connection is open
let private openDatabase () =
    let connection = new SqliteConnection($"Data Source=file:test{Guid.NewGuid():N}?mode=memory&cache=shared")
    connection.Open()
    connection

let private tagRows (connection: SqliteConnection) =
    Sql.existingConnection connection
    |> Sql.query "SELECT name, value FROM tags ORDER BY name, value"
    |> Sql.execute (fun read -> read.string "name", read.string "value")
    |> function Ok rows -> rows | Error error -> raise error

let private save (connection: SqliteConnection) (event: Event) =
    let serialized = Encode.toString 0 (Event.Encode.event event)
    let (EventId eventId) = event.Id
    let (AuthorId author) = event.PubKey
    Database.save (Sql.existingConnection connection) eventId (author.ToBytes()) (MessageProcessing.preprocessEvent event serialized)
    |> Async.RunSynchronously
    |> function Ok () -> () | Error error -> raise error

type ``The relay's database``() =

    [<Fact>]
    let ``Only the first value of each tag is indexed`` () =
        use connection = openDatabase ()
        Database.createTables (Sql.existingConnection connection)
        Database.migrate (Sql.existingConnection connection) |> ignore
        Event.create Kind.Text [ Tag ("e", [ "an id"; "wss://relay.example.com"; "root" ]); Tag ("t", [ "nostr" ]) ] "tagged"
        |> Event.sign (SecretKey.createNewRandom ())
        |> save connection
        tagRows connection |> should equal [ "e", "an id"; "t", "nostr" ]

    [<Fact>]
    let ``A database that indexed every value of a tag is indexed again with first values only, once`` () =
        use connection = openDatabase ()
        Database.createTables (Sql.existingConnection connection)
        Event.create Kind.Text [ Tag ("r", [ "first"; "second" ]); Tag ("t", [ "nostr" ]); Tag ("x", []) ] "tagged"
        |> Event.sign (SecretKey.createNewRandom ())
        |> save connection
        // What an earlier relay also kept: the tag's second value
        Sql.existingConnection connection
        |> Sql.query "INSERT INTO tags(event_id, name, value, created_at, kind) SELECT id, 'r', 'second', created_at, kind FROM events"
        |> Sql.executeNonQuery
        |> function Ok 1 -> () | Ok rows -> failwithf "inserted %d rows" rows | Error error -> raise error
        tagRows connection |> should equal [ "r", "first"; "r", "second"; "t", "nostr" ]

        Database.migrate (Sql.existingConnection connection) |> should equal (Some 2)
        tagRows connection |> should equal [ "r", "first"; "t", "nostr" ]
        Database.migrate (Sql.existingConnection connection) |> should equal (None: int option)
