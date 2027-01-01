namespace Nostra.Ndk

open System
open Nostra
open Nostra.Client
open Nostra.Client.Request
open Nostra.Client.Communication
open Nostra.Client.Response

// ============================================================================
// SPAM FILTER - What happens to an event a relay sends
// ============================================================================
module SpamFilter =

    type Verdict =
        /// Kept and passed on to the application
        | Accept
        /// Kept aside with the reason (see `Hidden`): neither passed on nor stored
        | Hide of reason: string
        /// Forgotten
        | Drop of reason: string

    /// What a filter knows besides the event
    type FilterContext = {
        /// The relay that sent the event
        Relay: Uri
        /// The subscription the event came on
        SubscriptionId: SubscriptionId
        Accounts: AuthorId list
        /// The authors someone follows, as the latest follow list Ndk has of them says: none when
        /// it has none. Ndk has the lists the application asked for.
        FollowsOf: AuthorId -> AuthorId list
        /// How many of the authors the accounts follow follow this author, as the follow lists
        /// Ndk has say: the second step of the accounts' web of trust. The authors whose list Ndk
        /// does not have count as following no one.
        FollowersAmongFollows: AuthorId -> int
        /// The latest profile Ndk has of an author (kind 0): none when it has none. Ndk has the
        /// profiles the application asked for, and those it stored before.
        ProfileOf: AuthorId -> Profile option
    }

    /// What happens to an event. `SpamRules` makes one of rules written in CEL.
    type SpamFilter = FilterContext -> Event -> Verdict

    /// An event a filter hid, with where it came from and why
    type HiddenEvent = {
        Relay: Uri
        SubscriptionId: SubscriptionId
        Event: Event
        Reason: string
    }

    /// How many hidden events are kept, the newest
    let hiddenLimit = 500

    let acceptAll : SpamFilter = fun _ _ -> Accept
