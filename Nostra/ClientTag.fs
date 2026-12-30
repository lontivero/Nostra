namespace Nostra

open System

/// The app an event was published with, as its "client" tag says (NIP-89):
/// ["client", name, "31990:<pubkey>:<d>", relay]. The address names the app's handler
/// information (kind 31990) and the relay where it is found; both may be left out. The author's
/// app writes the tag, so it can say anything, or nothing: NIP-89 asks apps to let their users
/// leave it out, as it tells everyone which app they use.
[<RequireQualifiedAccess>]
module ClientTag =

    /// What a "client" tag says
    type Client = {
        Name: string
        /// The kind, author and "d" tag of the app's handler information (kind 31990)
        Handler: (Kind * AuthorId * string) option
        /// A relay where the handler information is found, when the tag gives one with it
        Relay: string option
    }

    /// The tag of an app known by its name alone, without handler information
    let create (name: string) = Tag ("client", [ name ])

    /// What an event's "client" tag says: the first one with a name
    let ofTags (tags: Tag list) : Client option =
        tags
        |> List.tryPick (function
            | Tag ("client", name :: rest) when not (String.IsNullOrWhiteSpace name) ->
                let handler = rest |> List.tryHead |> Option.bind Event.parseAddress
                let relay =
                    match handler, rest with
                    | Some _, _ :: relay :: _ when not (String.IsNullOrWhiteSpace relay) -> Some relay
                    | _ -> None
                Some { Name = name.Trim(); Handler = handler; Relay = relay }
            | _ -> None)

    /// The tags with `client` as their only "client" tag, last; with None, without any. The tag
    /// names the app that published this version of an event: a list published again with its
    /// other tags kept would otherwise name the app of its previous version.
    let replace (client: Tag option) (tags: Tag list) =
        (tags |> List.filter (function Tag ("client", _) -> false | _ -> true)) @ Option.toList client
