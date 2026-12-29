namespace Nostra

/// Reactions (NIP-25), made by `Event.createReaction`: "+" likes an event, "-" dislikes it, an
/// emoji reacts with it, and a custom emoji (NIP-30) with its picture. Its last "e" tag names the
/// event, its last "p" tag the event's author; an "a" tag names the event's address when it has
/// one (an article), so the reaction counts for all its versions.
[<RequireQualifiedAccess>]
module Reaction =

    /// The event a reaction is for: its last "e" tag. Reactions copy the "e" tags of the event
    /// before it.
    let reactedEvent (reaction: Event) : EventId option =
        Tag.findEvents reaction.Tags |> List.tryLast

    /// The address of the event a reaction is for, when it names one: its "a" tag
    let reactedAddress (reaction: Event) : string option =
        reaction.Tags |> List.tryPick (function Tag ("a", address :: _) when address <> "" -> Some address | _ -> None)

    /// The author of the event a reaction is for: its last "p" tag. Reactions copy the "p" tags
    /// of the event before it, which name others.
    let reactedAuthor (reaction: Event) : AuthorId option =
        reaction.Tags
        |> List.choose (function Tag ("p", key :: _) -> Some key | _ -> None)
        |> List.tryLast
        |> Option.bind (AuthorId.parse >> Result.toOption)

    /// The picture of the custom emoji a reaction reacts with (NIP-30), when it is one
    let emojiPicture (reaction: Event) : string option =
        CustomEmoji.ofReaction reaction.Content reaction.Tags |> Option.map snd

    /// A reaction to an event with `content` (`Event.createReaction`). With a picture, a content
    /// that is a shortcode between colons is a custom emoji (NIP-30): an "emoji" tag gives the
    /// picture. `relayHint` is a relay where the event can be found, or "".
    let create (event: Event) (relayHint: string) (content: string) (emojiPicture: string option) =
        let reaction = Event.createReaction event relayHint content
        let shortcode = content.Trim().Trim ':'
        match emojiPicture with
        | Some picture when content.Trim() = $":{shortcode}:" && CustomEmoji.isShortcode shortcode ->
            { reaction with Tags = reaction.Tags @ [ CustomEmoji.tag shortcode picture ] }
        | _ -> reaction
