namespace Nostra

/// A follow list (NIP-02, kind 3, once called a contact list): its "p" tags name the authors
/// its author follows, each with a relay where to find them and a petname, both optional. It is
/// replaceable: a list published replaces the whole of the previous one. So a change only adds or
/// removes "p" tags, and keeps the rest as it was: the relays and petnames of the others, the
/// tags of other kinds (followed hashtags...) and the content (where old clients put relays).
[<RequireQualifiedAccess>]
module FollowList =

    type Follow = {
        Author: AuthorId
        /// A relay where to find their events
        Relay: string option
        /// What the list's author calls them
        Petname: string option
    }

    let private keyOf (hex: string) = hex.Trim().ToLowerInvariant()

    let private nonEmpty (value: string option) =
        value |> Option.map _.Trim() |> Option.filter ((<>) "")

    /// Who the tags follow, in their order: each "p" tag with a valid public key, the first one
    /// of each author
    let follows (tags: Tag list) : Follow list =
        tags
        |> List.choose (function
            | Tag ("p", key :: rest) ->
                match AuthorId.parse (keyOf key) with
                | Ok author -> Some { Author = author; Relay = nonEmpty (List.tryItem 0 rest); Petname = nonEmpty (List.tryItem 1 rest) }
                | Error _ -> None
            | _ -> None)
        |> List.distinctBy (fun follow -> AuthorId.toHex follow.Author)

    let isFollowing (author: AuthorId) (tags: Tag list) =
        let hex = AuthorId.toHex author
        tags |> List.exists (function Tag ("p", key :: _) -> keyOf key = hex | _ -> false)

    /// The tags with `author` followed too, last, with a relay where to find them when there is
    /// one. The same tags when they are followed already.
    let follow (author: AuthorId) (relay: string option) (tags: Tag list) =
        if isFollowing author tags then tags
        else tags @ [ Tag ("p", AuthorId.toHex author :: (nonEmpty relay |> Option.toList)) ]

    /// The tags without the "p" tags of `author`
    let unfollow (author: AuthorId) (tags: Tag list) =
        let hex = AuthorId.toHex author
        tags |> List.filter (function Tag ("p", key :: _) -> keyOf key <> hex | _ -> true)
