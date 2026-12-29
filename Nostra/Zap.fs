namespace Nostra

open System
open Thoth.Json.Net

/// Zaps (NIP-57): Lightning payments to an author, for one of their events or for their profile.
/// The payer's wallet signs a zap request (kind 9734), the payee's Lightning server is paid the
/// invoice it made for it, and that server publishes a zap receipt (kind 9735) signed with its
/// own key: who paid is the request's author, not the receipt's.
[<RequireQualifiedAccess>]
module Zap =

    /// What a zap receipt says. It is not checked against the payee's Lightning server.
    type Receipt = {
        /// Who paid: the zap request's author. None when the receipt holds no request that reads.
        Sender: AuthorId option
        /// What was paid, in millisats: the amount of the invoice paid ("bolt11"), or else the
        /// "amount" the request asked for. None when neither says.
        AmountMillisats: int64 option
        /// What the payer wrote: the request's content
        Comment: string
        /// The event zapped, its last "e" tag. None for a zap of a profile.
        Event: EventId option
        /// The address of the event zapped, when it has one (an article's): the receipt's "a" tag,
        /// else its request's, written as `Event.address` writes it. Some name the event by it alone.
        Address: string option
    }

    // The first value of a receipt's first tag with this name
    let private tagValue (name: string) (event: Event) =
        event.Tags |> List.tryPick (function Tag (key, value :: _) when key = name -> Some value | _ -> None)

    // An event's "a" tag, written as `Event.address` writes it
    let private addressOf (event: Event) =
        event.Tags
        |> List.tryPick (function Tag ("a", address :: _) -> Event.parseAddress address | _ -> None)
        |> Option.map (fun (kind, author, identifier) -> Event.address kind author identifier)

    /// What a zap receipt says: the zap request it carries in its "description" tag, the invoice
    /// paid in its "bolt11" tag, and the event it names
    let ofReceipt (receipt: Event) : Receipt =
        let request =
            tagValue "description" receipt
            |> Option.bind (fun description -> Decode.fromString Event.Decode.event description |> Result.toOption)
        let asked =
            request
            |> Option.bind (tagValue "amount")
            |> Option.bind (fun millisats ->
                match Int64.TryParse millisats with
                | true, millisats when millisats > 0L -> Some millisats
                | _ -> None)
        { Sender = request |> Option.map _.PubKey
          AmountMillisats = tagValue "bolt11" receipt |> Option.bind Bolt11.amountMillisats |> Option.orElse asked
          Comment = request |> Option.map _.Content |> Option.defaultValue ""
          Event = Tag.findEvents receipt.Tags |> List.tryLast
          Address = addressOf receipt |> Option.orElse (request |> Option.bind addressOf) }
