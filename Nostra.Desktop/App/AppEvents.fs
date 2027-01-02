namespace Nostra.Desktop

open System
open Nostra
open Nostra.Client.Request
open Nostra.Desktop.Domain
open Nostra.Desktop.Infrastructure
open Nostra.Desktop.Store

/// What Ndk hears from the relays, turned into the app's messages (`classifyEvent`)
module AppEvents =
    open NostrService
    open global.Elmish
    open App
    open AppCounts

    /// Routes Ndk's callbacks into the app and starts watching Ndk's relay state.
    /// Returns the watcher, to be disposed with the subscription.
    let initializeNostrClient (ndk: NdkClient.NdkClient) (dispatch: Msg -> unit) =
        dispatchRef <- Some dispatch
        let toFeed = Home.FeedMsg >> HomeMsg >> dispatch
        // An account's own profile goes to Settings > Account's editor too, with the whole event
        let profileReceived (author: AuthorId) (profile: Nostra.Profile) (event: Event) =
            dispatch (NostrProfileReceived (author, profile))
            if NdkClient.accounts ndk |> List.exists (AuthorId.equals author) then
                dispatch (NostrListReceived event)
        let onEvent relayUrl subscriptionId owner event =
            // Whatever subscription brought it: Ndk passes an event on once, with the first that
            // did, and a reply in the feed or a thread is a notification as well. What Search or a
            // relay's feed brought skipped the spam filter (`NdkClient.isUncurated`): it notifies
            // only if the filter accepts it, as it would from any other subscription.
            if mayNotify event then
                let notifications =
                    NdkClient.accounts ndk
                    |> List.choose (fun account -> notificationOf [ relayUrl ] account event |> Option.map (fun n -> account, n))
                if not notifications.IsEmpty
                   && (not (NdkClient.isUncurated subscriptionId) || not (NdkClient.accepted [ event ] ndk).IsEmpty) then
                    for account, notification in notifications do
                        dispatch (NotificationReceived (account, notification))
            // A private message, maybe (NIP-17): only the account it is for can tell
            if event.Kind = Kind.GiftWrap then
                for account in NdkClient.accounts ndk do
                    if isGiftWrapFor account event then
                        dispatch (GiftWrapReceived (account, event))
            // Where someone receives private messages: the account's, or a member's of a room
            if event.Kind = Kind.DirectMessageRelays then
                dispatch (MessageRelaysReceived event)
            // The account's search relays: Settings > Relays shows them, and Search uses them
            if event.Kind = Kind.SearchRelays then
                dispatch (NostrListReceived event)
            // An account's mute list and bookmarks (NIP-51): Settings > Muted and the Bookmarks page
            if (event.Kind = Kind.MuteList || event.Kind = Kind.Bookmarks)
               && NdkClient.accounts ndk |> List.exists (AuthorId.equals event.PubKey) then
                dispatch (NostrListReceived event)
            // An account's tag feeds (NIP-51 interest sets), and its deletions of them: Settings > Feeds
            if (event.Kind = Kind.InterestSet || not (InterestSet.deletedBy event).IsEmpty)
               && NdkClient.accounts ndk |> List.exists (AuthorId.equals event.PubKey) then
                dispatch (NostrListReceived event)
            match classifyEvent relayUrl event with
            // What Search looks for, whatever its kind: it opens as a thread, not in the feed
            | _ when isLookupSubscription subscriptionId -> dispatch (LookupEventReceived (subscriptionId, relayUrl, event))
            // What a search of words found is for the Search page, not the feed. A profile goes to
            // the store too, which draws it, unless Ndk holds a newer one.
            | update when isSearchSubscription subscriptionId ->
                match update with
                | NoteEvent note -> dispatch (SearchNoteFound (subscriptionId, note))
                | ProfileEvent (author, profile) ->
                    if NdkClient.isNewestOf event ndk then
                        profileReceived author profile event
                        dispatch (SearchPersonFound (subscriptionId, author, profile, event.CreatedAt))
                    else
                        // An outdated version: the page shows the newest, which Ndk holds
                        match NdkClient.tryUser author ndk with
                        | Some { Profile = Some newest; ProfileFrom = Some (Nostra.Ndk.State.Stamp (publishedAt, _)) } ->
                            dispatch (SearchPersonFound (subscriptionId, author, newest, publishedAt))
                        | _ ->
                            dispatch (SearchPersonFound (subscriptionId, author, profile, event.CreatedAt))
                | _ -> ()
            // An older profile, follow list or relay list than Ndk holds for its author: a relay
            // sent an outdated version, which must not replace the newer one
            | ProfileEvent _ | ContactsEvent _ | RelayListEvent _ when not (NdkClient.isNewestOf event ndk) -> ()
            // What tags the account went to its notifications above. Its notes are not for the
            // feed, nor its reposts, by anyone; they, its reactions and zaps count for their notes,
            // as anywhere.
            | update when isNotificationsSubscription subscriptionId ->
                match update with
                | RepostEvent (_, repost) -> toFeed (Feed.RepostReceived repost)
                | ReactionEvent reaction -> toFeed (Feed.ReactionReceived reaction)
                | ZapEvent zap -> toFeed (Feed.ZapReceived zap)
                | _ -> ()
            // The notes notifications are about and those bookmarked, for the feed's cache, which draws them
            | update when isCachedNotesSubscription subscriptionId ->
                match update with
                | NoteEvent note
                | RepostEvent (note, _) -> toFeed (Feed.ThreadNotesReceived [ note ])
                | _ -> ()
            // The receipt the zap dialog waits for, which counts for its note too, if it has one
            | update when isZapReceiptsSubscription subscriptionId ->
                match update with
                | ZapEvent zap -> toFeed (Feed.ZapReceived zap)
                | _ -> ()
            // A thread's notes are kept for it, not shown in the feed
            | update when isThreadSubscription subscriptionId -> threadFeedMsg update |> Option.iter toFeed
            // What was done with the notes on screen, which their cards count
            | update when isCountsSubscription subscriptionId -> dispatch (CountsEventReceived (owner, update))
            // A list's notes are for the page that shows them, not for the feed. An author's
            // reposts are too, and count for the note they share, as anywhere.
            | update when isNoteListSubscription subscriptionId ->
                match update with
                | NoteEvent note -> dispatch (ListedNoteReceived (subscriptionId, note))
                | RepostEvent (item, repost) ->
                    dispatch (ListedNoteReceived (subscriptionId, item))
                    toFeed (Feed.RepostReceived repost)
                | _ -> ()
            // Asked for again only to learn which relays have it
            | _ when isEventInfoSubscription subscriptionId -> ()
            // Follow lists for the web of trust: Ndk keeps them, the app shows nothing of them
            | _ when isFollowListsSubscription subscriptionId -> ()
            // The author's page reads the rest from Ndk: their follow list must not be taken
            // for the account's when the page is the account's own
            | update when isAuthorPageSubscription subscriptionId ->
                match update with
                | ProfileEvent (author, profile) -> profileReceived author profile event
                | _ -> ()
            | NoteEvent note -> dispatch (NostrEventReceived (owner, note))
            | RepostEvent (item, repost) ->
                dispatch (NostrEventReceived (owner, item))
                toFeed (Feed.RepostReceived repost)
            | ReactionEvent reaction -> toFeed (Feed.ReactionReceived reaction)
            | ZapEvent zap -> toFeed (Feed.ZapReceived zap)
            | ProfileEvent (author, profile) -> profileReceived author profile event
            | ContactsEvent (author, contacts) ->
                dispatch (NostrContactsReceived (author, contacts))
                dispatch (NostrListReceived event)
            | RelayListEvent (author, relays) ->
                dispatch (NostrRelayListReceived (author, relays))
                dispatch (NostrListReceived event)
            | MediaServersEvent _ -> dispatch (NostrListReceived event)
            | DeletionEvent (author, eventIds) -> toFeed (Feed.ReactionsDeleted (author, eventIds))
            | OtherEvent -> ()
        let onEose subscriptionId =
            if isMetadataSubscription subscriptionId then
                dispatch (MetadataEoseReceived subscriptionId)
        ndk
        |> NdkClient.attach {
            OnEvent = onEvent
            OnEose = fun _ subscriptionId -> onEose subscriptionId
            // Every relay answered with EOSE or CLOSED. Relays that answer CLOSED never send
            // EOSE, so the metadata step can also complete here.
            OnAllEose = fun subscriptionId ->
                if isOneShot subscriptionId then
                    NdkClient.unsubscribe subscriptionId ndk
                if isCountsSubscription subscriptionId then
                    dispatch (CountsAnswered subscriptionId)
                if isAuthorPageSubscription subscriptionId then
                    dispatch (AuthorSearchEnded subscriptionId)
                if isLookupSubscription subscriptionId then
                    dispatch (LookupEnded subscriptionId)
                if isSearchSubscription subscriptionId then
                    dispatch (WordsSearchEnded subscriptionId)
                if isMessageRelaysSubscription subscriptionId then
                    dispatch (MessageRelaysSearched subscriptionId)
                if isNoteListSubscription subscriptionId then
                    dispatch (NotesLoadEnded subscriptionId)
                if isAccountMetadataSubscription subscriptionId then
                    dispatch (AccountMetadataEnded subscriptionId)
                if isFeedNotesSubscription subscriptionId then
                    dispatch (FeedNotesAnswered subscriptionId)
                onEose subscriptionId
            OnNotice = fun relayUrl notice ->
                dispatch (RelayLogged (relayUrl, { At = DateTime.UtcNow; Kind = LogNotice; Message = notice }))
                dispatch (SetStatusMessage $"[{relayUrl}] Notice: {notice}")
            // A subscription the relay ended. Some relays answer CLOSE with an empty CLOSED: only
            // those with a reason are worth showing.
            OnSubscriptionClosed = fun relayUrl subscription reason ->
                if not (String.IsNullOrWhiteSpace reason) then
                    dispatch (RelayLogged (relayUrl, { At = DateTime.UtcNow; Kind = LogClosed subscription; Message = reason }))
            OnPublishResult = fun relayUrl eventId accepted reason ->
                if not accepted then
                    dispatch (RelayLogged (relayUrl, { At = DateTime.UtcNow; Kind = LogRefused eventId; Message = reason }))
                dispatch (PublishResult (relayUrl, eventId, accepted, reason))
        }
        NdkClient.watch (TimeSpan.FromSeconds 1.0) (NdkStateChanged >> dispatch) ndk
