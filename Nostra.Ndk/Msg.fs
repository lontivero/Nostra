namespace Nostra.Ndk

open System
open Nostra
open Nostra.Client
open Nostra.Client.Request
open Nostra.Client.Communication
open Nostra.Client.Response

// ============================================================================
// MESSAGES - All possible state transitions
// ============================================================================
module Msg =
    open State

    type Msg =
        // Relays
        /// Connect a relay and keep it connected until DisconnectFromRelay. A relay that failed is
        /// tried again at once.
        | ConnectToRelay of Uri
        /// Undo ConnectToRelay. The relay stays connected while an account lists it or events wait for it.
        | DisconnectFromRelay of Uri
        | RelayConnected of Uri * RelayClient
        | RelayFailed of Uri * string
        /// The connection of a relay ended, and why: the relay closed it or it broke. Ignored
        /// when the relay no longer has that connection, as when Ndk closed it.
        | RelayDisconnected of Uri * RelayClient * string
        /// Try a failed relay again, unless it failed again since it failed this many times in a
        /// row, or it connected
        | RetryRelay of Uri * failures: int
        /// Try every failed relay that waits to be tried again at once: the network changed, as
        /// it does when a laptop wakes up
        | RetryFailedRelays
        /// A relay still has this connection `steadyAfter` after making it: its failures are forgotten
        | RelayStayedConnected of Uri * RelayClient

        // Accounts
        /// Keep the relays of an account's relay list (NIP-65) connected, following its changes
        | AddAccount of AuthorId
        /// Undo AddAccount: the account's subscriptions are closed, and relays nothing else needs too
        | RemoveAccount of AuthorId

        // Relay messages received
        | RelayMessageReceived of Uri * RelayMessage
        | EventReceived of Uri * SubscriptionId * Event
        /// An event Ndk passed on already, which a relay sent again for a subscription that searches
        /// (NIP-50, see `searches`). Passed on to that subscription only: neither stored nor
        /// recorded again.
        | EventReceivedAgain of Uri * SubscriptionId * Event

        // Subscriptions
        /// Subscribe on the relays the owner's subscriptions go to (see SubscriptionOwner), and on
        /// each one that connects later. The filters are sent as given. A subscription with the
        /// same id is replaced.
        | Subscribe of RelayPool.SubscriptionOwner * SubscriptionId * SubscriptionFilter list
        /// Like Subscribe, and also on these relays, connected for it until it is closed (see
        /// RelayReason.Named). A relay hint of a NIP-19 entity, for example.
        | SubscribeOn of RelayPool.SubscriptionOwner * SubscriptionId * Uri list * SubscriptionFilter list
        /// Like Subscribe, with options (`SubscriptionOptions`): relays it names, the outbox
        /// model, whether what it brings is stored. `seenOn` gives the relays each event its
        /// filters name by id was seen on, by the id's hex, which the outbox model routes to.
        | SubscribeWith of RelayPool.SubscriptionOwner * SubscriptionId * SubscriptionOptions * SubscriptionFilter list * seenOn: Map<string, Uri list>
        | Unsubscribe of SubscriptionId

        // Publishing
        /// Publish an event on the relays the subscriptions of its author go to: the relays the
        /// application chose, and the author's relays when the author is an account
        | Publish of Event
        /// Publish an event on the given relays, connecting the ones that are not connected
        /// until they answer. The event is kept like one received from a relay.
        | PublishTo of Uri list * Event
        /// A relay did not answer an event in time
        | PublishTimedOut of Uri * EventId

        // Spam
        /// Judge with this filter the events relays send from now on, and the hidden ones again.
        /// Events accepted already are not judged again.
        | SetSpamFilter of SpamFilter.SpamFilter

        // Pictures
        /// Download, or not, the picture of each profile relays send from now on
        | SetProfilePictureDownloads of bool

        // Logins (NIP-42)
        /// Log in as this account, with what signs for it, on the relays that refuse its
        /// subscriptions or events for want of a login; None: no longer. The application's
        /// subscriptions log in as the first account Ndk has that it can sign for. Subscriptions
        /// relays ended that way before are sent again once it logged in.
        | SetSigner of AuthorId * Signer option
        /// An account's login on a relay's connection, signed to answer this challenge
        | AuthenticationSigned of Uri * RelayClient * challenge: string * Event
        /// An account's login on a relay's connection could not be signed, and why
        | AuthenticationNotSigned of Uri * RelayClient * AuthorId * reason: string
        /// An account's login on a relay's connection took too long, if it is still where it
        /// was then: waiting for the relay's challenge, or for its answer
        | AuthenticationTimedOut of Uri * RelayClient * AuthorId * AuthStatus

        // Listeners
        | AddEventListener of ListenerId * (Uri -> SubscriptionId -> Event -> unit)
        | AddNoticeListener of ListenerId * (Uri -> string -> unit)
        | AddAckListener of ListenerId * (Uri -> EventId -> bool -> string -> unit)
        | AddEoseListener of ListenerId * (Uri -> string -> unit)
        | AddCountListener of ListenerId * (Uri -> SubscriptionId -> int -> unit)
        | RemoveEventListener of ListenerId
        | RemoveNoticeListener of ListenerId
        | RemoveAckListener of ListenerId
        | RemoveEoseListener of ListenerId
        | RemoveCountListener of ListenerId

        // Data fetching workflow
        | FetchContactProfiles of account: AuthorId  // Phase 1: After user-metadata EOSE, fetch profiles from contacts
        | FetchUnknownAuthorProfiles        // Phase 2: After user-events EOSE, fetch profiles we don't have
        | FetchRelatedEvents                // Phase 3: Fetch replies, references, reposts, reactions
