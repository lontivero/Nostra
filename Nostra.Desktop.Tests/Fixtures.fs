/// People and their notes, as the app's update functions get them
module Fixtures

open System
open Nostra
open Nostra.Desktop

type Person = { Secret: SecretKey; Key: AuthorId }

let person () =
    let secret = SecretKey.createNewRandom ()
    { Secret = secret; Key = SecretKey.getPubKey secret }

/// An event signed by the person, `minutesAgo` minutes old
let signed (author: Person) (minutesAgo: float) (unsigned: Event.UnsignedEvent) =
    { unsigned with CreatedAt = DateTime.UtcNow.AddMinutes(-minutesAgo) } |> Event.sign author.Secret

/// An event as the feed gets it from a relay
let shown (event: Event) = NostrService.toFeedEvent [] event

let noteEvent (author: Person) (minutesAgo: float) (text: string) = Event.createNote text |> signed author minutesAgo

let note (author: Person) (minutesAgo: float) (text: string) = noteEvent author minutesAgo text |> shown

let reply (author: Person) (minutesAgo: float) (parent: Event) (text: string) =
    Event.createReplyEvent parent "" text |> signed author minutesAgo |> shown

/// Runs the messages through an update that also gives a message for its parent, which is dropped
let run (update: 'msg -> 'model -> 'model * 'ext) (msgs: 'msg list) (model: 'model) =
    msgs |> List.fold (fun model msg -> update msg model |> fst) model

let hex (key: AuthorId) = AuthorId.toHex key
