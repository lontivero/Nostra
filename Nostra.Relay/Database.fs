module Database

open System
open FsToolkit.ErrorHandling
open Fumble
open Microsoft.Data.Sqlite
open Microsoft.FSharp.Collections
open Nostra
open Nostra.Relay

let executeWithConnection connectionFactory operation = async {
    use conn = connectionFactory()
    let sqlProps = Sql.existingConnection conn
    return! operation sqlProps
}

let createTables connection =

    connection
    |> Sql.command
        """
        PRAGMA foreign_keys = ON;

        CREATE TABLE IF NOT EXISTS events (
            id INTEGER PRIMARY KEY,
            event_hash BLOB NOT NULL,
            author BLOB NOT NULL,
            kind INTEGER NOT NULL,
            created_at INTEGER NOT NULL,
            serialized_event TEXT NOT NULL,
            deleted BOOLEAN NOT NULL,
            expires_at INTEGER NOT NULL
            );

        CREATE UNIQUE INDEX IF NOT EXISTS event_hash_index ON events(event_hash);
        CREATE INDEX IF NOT EXISTS author_index ON events(author);
        CREATE INDEX IF NOT EXISTS kind_index ON events(kind);
        CREATE INDEX IF NOT EXISTS created_at_index ON events(created_at);
        CREATE INDEX IF NOT EXISTS expires_at_index ON events(expires_at);
        CREATE INDEX IF NOT EXISTS event_composite_index ON events(kind,created_at);
        CREATE INDEX IF NOT EXISTS kind_author_index ON events(kind,author);
        CREATE INDEX IF NOT EXISTS kind_created_at_index ON events(kind,created_at);
        CREATE INDEX IF NOT EXISTS author_created_at_index ON events(author,created_at);
        CREATE INDEX IF NOT EXISTS author_kind_index ON events(author,kind);

        CREATE TABLE IF NOT EXISTS tags (
            id INTEGER PRIMARY KEY,
            event_id INTEGER NOT NULL,
            name TEXT NOT NULL,
            value TEXT NOT NULL,
            created_at INTEGER NOT NULL,
            kind INTEGER NOT NULL,
            FOREIGN KEY(event_id)
                REFERENCES events(id) ON UPDATE CASCADE ON DELETE CASCADE
            );

        CREATE INDEX IF NOT EXISTS tag_value_index ON tags(value);
        CREATE INDEX IF NOT EXISTS tag_composite_index ON tags(event_id,name,value);
        CREATE INDEX IF NOT EXISTS tag_name_eid_index ON tags(name,event_id,value);
        CREATE INDEX IF NOT EXISTS tag_covering_index ON tags(name,kind,value,created_at,event_id);
        """
    |> Sql.executeCommand
    |> (fun result ->
        match result with
        | Ok _ -> ()
        | Error exn -> raise exn)

/// Brings a database made by an earlier relay up to date, as its `user_version` says. Version 1:
/// the tags table holds only the first value of each tag (NIP-01), where earlier relays kept every
/// value; it is filled again from the events. Returns how many tags it holds when it had to.
let migrate connection : int option =
    let version =
        connection
        |> Sql.query "PRAGMA user_version"
        |> Sql.execute (fun read -> read.int "user_version")
        |> function Ok (version :: _) -> version | Ok [] -> 0 | Error error -> raise error
    if version >= 1 then None
    else
        // An event whose JSON could not be read (none should) keeps no tags, rather than
        // stopping the relay from starting
        connection
        |> Sql.command
            """
            BEGIN;
            DELETE FROM tags;
            INSERT INTO tags(event_id, name, value, created_at, kind)
                SELECT DISTINCT e.id, json_extract(t.value, '$[0]'), json_extract(t.value, '$[1]'), e.created_at, e.kind
                FROM events e,
                     json_each(CASE WHEN json_valid(e.serialized_event) THEN e.serialized_event ELSE '{}' END, '$.tags') t
                WHERE json_array_length(t.value) >= 2;
            PRAGMA user_version = 1;
            COMMIT;
            """
        |> Sql.executeCommand
        |> function Ok _ -> () | Error error -> raise error
        connection
        |> Sql.query "SELECT COUNT(*) AS tags FROM tags"
        |> Sql.execute (fun read -> read.int "tags")
        |> function Ok (count :: _) -> Some count | Ok [] -> Some 0 | Error error -> raise error

let nip16Replacement connection author kind createdAt =
    connection
    |> Sql.query "
        SELECT e.id
        FROM events e INDEXED BY author_index
        WHERE e.author=@author AND e.kind=@kind AND e.created_at > @created_at LIMIT 1;"
    |> Sql.parameters [
        "@author", Sql.bytes author
        "@kind", Sql.int kind
        "@created_at", Sql.dateTime createdAt ]
    |> Sql.executeAsync (fun read -> read.int64 "id")
    |> AsyncResult.map (fun rows -> rows |> List.isEmpty |> not)

let nip33Replacement connection author kind createdAt value =
    connection
    |> Sql.query "
        SELECT e.id
        FROM events e LEFT JOIN tags t ON e.id=t.event_id
        WHERE e.author=@author AND e.kind=@kind AND t.name='d' AND t.value=@t_value AND e.created_at > @created_at LIMIT 1;"
    |> Sql.parameters [
        "@author", Sql.bytes author
        "@kind", Sql.int kind
        "@t_value", Sql.string value
        "@created_at", Sql.dateTime createdAt ]
    |> Sql.executeAsync (fun read -> read.int64 "id")
    |> AsyncResult.map (fun rows -> rows |> List.isEmpty |> not)

let save connection eventId author preprocessedEvent = asyncResult {
    // Only the first value of each tag, which NIP-01 matches filters against (see `migrate`)
    let tags = Tag.firstValues preprocessedEvent.Event.Tags

    let! ids =
        connection
        |> Sql.query
            "INSERT OR IGNORE INTO events(event_hash, author, kind, created_at, expires_at, serialized_event, deleted)
                VALUES (@event_hash, @author, @kind, @created_at, @expires_at, @serialized_event, @deleted)
                RETURNING id"
        |> Sql.parameters [
            "@event_hash", Sql.bytes eventId
            "@author", Sql.bytes author
            "@kind", Sql.int (int preprocessedEvent.Event.Kind)
            "@created_at", Sql.dateTime preprocessedEvent.Event.CreatedAt
            "@expires_at", Sql.dateTime (preprocessedEvent.Event |> Event.expirationUnixDateTime |> Option.map Utils.fromUnixTime |> Option.defaultValue DateTime.MaxValue)
            "@serialized_event", Sql.string preprocessedEvent.Serialized
            "@deleted", Sql.bool false ]
        |> Sql.executeAsync (fun read -> read.int64 "id")

    match ids with
    | [] -> return ()  // INSERT OR IGNORE: row already exists, nothing inserted
    | id :: _ ->
        if tags.Length > 0 then
            let! _ =
                connection
                |> Sql.executeTransactionAsync [
                    "INSERT OR IGNORE INTO tags(event_id, name, value, created_at, kind)
                        VALUES (@event_id, @name, @value, @created_at, @kind)",
                    tags
                    |> List.map (fun (key, value) -> [
                        "@event_id", Sql.int64 id
                        "@name", Sql.string key
                        "@value", Sql.string value
                        "@created_at", Sql.dateTime preprocessedEvent.Event.CreatedAt
                        "@kind", Sql.int (int preprocessedEvent.Event.Kind)])]
            return ()
        return ()
}

let deleteReplacement connection author kind =
    connection
    |> Sql.query "DELETE FROM events WHERE kind=@kind AND author=@author"
    |> Sql.parameters [
        "@author", Sql.bytes author
        "@kind", Sql.int kind ]
    |> Sql.executeNonQueryAsync

let handleReplacement connection author kind createdAt =
    nip16Replacement connection author kind createdAt
    |> AsyncResult.bind(function
       | true -> AsyncResult.ok false  // newer exists, don't save
       | false -> deleteReplacement connection author kind |> AsyncResult.map (fun _ -> true))  // deleted old, proceed to save

let deleteParameterizedReplacement connection author kind dtag =
    connection
    |> Sql.query
       "DELETE FROM events
        WHERE kind=@kind
            AND author=@author
            AND id IN (
                SELECT e.id FROM events e LEFT JOIN tags t ON e.id=t.event_id
                WHERE e.kind=@kind
                    AND e.author=@author
                    AND t.name='d'
                    AND t.value=@dtag)"
    |> Sql.parameters [
        "@author", Sql.bytes author
        "@kind", Sql.int kind
        "@dtag", Sql.string dtag]
    |> Sql.executeNonQueryAsync

let handleParameterizedReplacement connection author kind createdAt dtag =
    nip33Replacement connection author kind createdAt dtag
    |> AsyncResult.bind(function
       | true -> AsyncResult.ok false  // newer exists, don't save
       | false -> deleteParameterizedReplacement connection author kind dtag |> AsyncResult.map (fun _ -> true))  // deleted old, proceed to save

let saveEvent connectionFactory (preprocessedEvent: StoredEvent) =
    executeWithConnection connectionFactory (fun connection -> asyncResult {
        let event = preprocessedEvent.Event
        let (EventId eventId) = event.Id
        let (AuthorId author) = event.PubKey
        let author = author.ToBytes()
        let kind = int event.Kind
        let createdAt = event.CreatedAt
        let dtag = Tag.findByKey "d" preprocessedEvent.Event.Tags |> List.tryHead |> Option.defaultValue ""

        let! shouldSave =
            if Event.isReplaceable event then
                handleReplacement connection author kind createdAt
            elif Event.isParameterizableReplaceable event then
                handleParameterizedReplacement connection author kind createdAt dtag
            else
                AsyncResult.ok true

        if shouldSave then
            return! save connection eventId author preprocessedEvent |> AsyncResult.ignore
    })

// Returns false only when ALL referenced events exist AND ALL are kind 5 (undeletable)
// Returns true for: unknown events, deletable events, or mix thereof
let hasDeletableEvents connectionFactory (AuthorId author) eventIds =
    if List.isEmpty eventIds then
        async { return Ok false }
    else
        executeWithConnection connectionFactory (fun connection -> asyncResult {
            let eventIdsParameters = String.Join(",", eventIds |> List.mapi (fun i _ -> $"@event_hash{i}"))
            let parameters =
                [ "@author", Sql.bytes (author.ToBytes()) ]
                @ (eventIds |> List.mapi (fun i eventId -> $"@event_hash{i}", Sql.bytes (Utils.fromHex eventId)))

            // Count total matching events (any kind, same author)
            let! totalMatching =
                connection
                |> Sql.query $"SELECT COUNT(*) as cnt FROM events WHERE author = @author AND event_hash IN ({eventIdsParameters})"
                |> Sql.parameters parameters
                |> Sql.executeAsync (fun read -> read.int "cnt")
                |> AsyncResult.map (List.tryHead >> Option.defaultValue 0)

            // Count kind 5 events (undeletable)
            let! kind5Count =
                connection
                |> Sql.query $"SELECT COUNT(*) as cnt FROM events WHERE kind = 5 AND author = @author AND event_hash IN ({eventIdsParameters})"
                |> Sql.parameters parameters
                |> Sql.executeAsync (fun read -> read.int "cnt")
                |> AsyncResult.map (List.tryHead >> Option.defaultValue 0)

            // Reject only if ALL referenced events exist AND ALL are kind 5
            let requestedCount = List.length eventIds
            return not (totalMatching = requestedCount && kind5Count = requestedCount && requestedCount > 0)
        })

let deleteEvents connectionFactory (AuthorId author) eventIds =
    executeWithConnection connectionFactory (fun connection ->
        let eventIdsParameters = String.Join(",", eventIds |> List.mapi (fun i _ -> $"@event_hash{i}"))
        connection
        |> Sql.executeTransactionAsync [
            $"UPDATE events SET deleted = TRUE WHERE kind != 5 AND author = @author AND event_hash IN ({eventIdsParameters})",
            [[ "@author", Sql.bytes (author.ToBytes()) ]
             @
             (eventIds |> List.mapi (fun i eventId -> $"@event_hash{i}", Sql.bytes (Utils.fromHex eventId)))
            ]
        ]
    )

type Column = | Column of string * string
type Limit = int option
type Query =
    | Projection of string * Expression * Limit
and MultiValue =
     | SimpleList of SqliteParameter list
     | SelectList of Query
and Expression =
    | EqualTo of Column * SqliteParameter
    | GreaterThan of Column * SqliteParameter
    | GreaterThanOrEqual of Column * SqliteParameter
    | LessThan of Column * SqliteParameter
    | LessThanOrEqual of Column * SqliteParameter
    | In of Column * MultiValue
    | And of Expression * Expression

let buildQueryForFilter (now : DateTime) (filter: Request.Filter) =

    let inConditions field sqltype values =
        match values with
        | [] -> None
        | _ ->
            let fieldValues = values |> List.map sqltype
            Some (In (field, SimpleList fieldValues))

    let notHidden = EqualTo (Column ("e", "deleted"), Sql.bool false) |> Some
    let notExpired = GreaterThan (Column ("e", "expires_at"), Sql.dateTime now) |> Some

    let authCondition =
        filter.Authors
        |> List.map Utils.fromHex
        |> inConditions (Column ("e", "author")) Sql.bytes

    let idCondition =
        filter.Ids
        |> List.map Utils.fromHex
        |> inConditions (Column ("e", "event_hash")) Sql.bytes

    let kindCondition table =
        filter.Kinds
        |> List.map int
        |> inConditions (Column (table, "kind")) Sql.int

    let sinceCondition table =
        filter.Since
        |> Option.map (fun since -> GreaterThanOrEqual (Column (table, "created_at"), Sql.dateTime since))

    let untilCondition table =
        filter.Until
        |> Option.map (fun until -> LessThanOrEqual (Column (table, "created_at"), Sql.dateTime until))

    let tagsCondition =
        let tagCondition tag values =
            values
            |> inConditions (Column ("t", "value")) Sql.string
            |> Option.map (fun x -> x :: List.choose id [kindCondition "t"; sinceCondition "t"; untilCondition "t"])
            |> Option.map (fun conditions ->
                let andExpr = List.reduce (fun acc expr -> And(acc, expr)) conditions
                let select = Projection ("SELECT t.event_id FROM tags t", And (EqualTo(Column ("t", "name"), Sql.string tag), andExpr), None)
                In (Column ("e", "id"), SelectList select))

        filter.Tags
        |> List.map (fun (Tag (tag, values)) -> tagCondition tag[1..] values)

    let conditions =
        ([notHidden; notExpired; authCondition; kindCondition "e"; idCondition; sinceCondition "e"; untilCondition "e"] @ tagsCondition)
        |> List.choose id
    match conditions with
    | [] -> failwith "No conditions specified for query"
    | head :: tail -> List.fold (fun acc expr -> And(acc, expr)) head tail
    |> fun es -> Projection("SELECT e.serialized_event, e.created_at, e.id FROM events e", es, filter.Limit)

let rec materializeExpression defaultLimit maxLimit expression scope =
    let paramName (Column(table, name)) suffix = $"@s{scope}_{table}_{name}{suffix}"
    let columnName (Column(table, name)) = $"{table}.{name}"

    match expression with
    | EqualTo (column, value) ->
        let pn = paramName column "_eq"
        $"{columnName column} = {pn}", [pn, value], scope
    | GreaterThan (column, value) ->
        let pn = paramName column "_gt"
        $"{columnName column} > {pn}", [pn, value], scope
    | GreaterThanOrEqual (column, value) ->
        let pn = paramName column "_gte"
        $"{columnName column} >= {pn}", [pn, value], scope
    | LessThan (column, value) ->
        let pn = paramName column "_lt"
        $"{columnName column} < {pn}", [pn, value], scope
    | LessThanOrEqual (column, value) ->
        let pn = paramName column "_lte"
        $"{columnName column} <= {pn}", [pn, value], scope
    | In (column, values) ->
        match values with
        | SimpleList values ->
            let parameterValues =
                values
                |> List.mapi (fun i v -> (paramName column "_in") + string i, v)
            let parameterNames = String.concat "," (parameterValues |> List.map fst)
            $"{columnName column} IN ({parameterNames})", parameterValues, scope
        | SelectList query ->
            // Don't add ORDER BY/LIMIT to IN subqueries - we want all matching IDs
            let baseSelect, _, parameterValues, scope = materializeQuery defaultLimit maxLimit query (scope + 1)
            $"{columnName column} IN ({baseSelect})", parameterValues, scope
    | And (expr1, expr2) ->
        let s1, params1, scope = materializeExpression defaultLimit maxLimit expr1 scope
        let s2, params2, scope = materializeExpression defaultLimit maxLimit expr2 scope
        $"{s1} AND {s2}", params1 @ params2, scope

and
    materializeQuery (defaultLimit : int) (maxLimit : int) (x: Query) (scope:int) =
    match x with
    | Projection(select, where, limit) ->
        let whereStr, expr, scope = materializeExpression defaultLimit maxLimit where scope
        let baseQuery = $"{select} WHERE {whereStr}"
        let effectiveLimit = limit
                             |> Option.defaultValue defaultLimit
                             |> fun l -> Int32.Min(l, maxLimit)
        let limitStr = $" ORDER BY e.created_at DESC, e.id DESC LIMIT {effectiveLimit}"
        baseQuery, limitStr, expr, scope

let buildQueryForFilters (filters: Request.Filter list) (defaultLimit : int) (maxLimit : int) (now : DateTime) =
    let needsSubquery = List.length filters > 1
    let queries =
        filters
        |> List.map (buildQueryForFilter now)
        |> List.fold (fun (i, qs) query ->
            let baseQuery, limitStr, p, j = materializeQuery defaultLimit maxLimit query i
            // When using UNION, wrap in subquery so LIMIT applies to each filter's results
            let finalQuery =
                if needsSubquery then
                    $"SELECT * FROM ({baseQuery}{limitStr})"
                else
                    baseQuery + limitStr
            (j + 1, (finalQuery, p) :: qs)) (0, [])
        |> snd
        |> List.rev
    match queries with
    | [] -> ("SELECT e.serialized_event FROM events e WHERE 1=0", [])
    | [(query, parms)] -> (query, parms)
    | head :: tail ->
        let (unionQuery, unionParms) = List.fold (fun (select1, parms1) (select2, parms2) -> ($"{select1} UNION {select2}", parms1 @ parms2)) head tail
        (unionQuery + " ORDER BY created_at DESC, id DESC", unionParms)

let fetchEvents connectionFactory defaultLimit maxLimit filters now =
    executeWithConnection connectionFactory (fun connection ->
        let query, parameters = buildQueryForFilters filters defaultLimit maxLimit now
        connection
        |> Sql.query query
        |> Sql.parameters parameters
        |> Sql.executeAsync (
            fun read -> read.string "serialized_event")
    )

let countEvents connectionFactory defaultLimit maxLimit filters now =
    executeWithConnection connectionFactory (fun connection ->
        let query, parameters = buildQueryForFilters filters defaultLimit maxLimit now
        let countQuery = $"SELECT COUNT(*) as cnt FROM ({query})"
        connection
        |> Sql.query countQuery
        |> Sql.parameters parameters
        |> Sql.executeAsync (fun read -> read.int "cnt")
        |> AsyncResult.map (List.tryHead >> Option.defaultValue 0)
    )
