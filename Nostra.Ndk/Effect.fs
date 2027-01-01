namespace Nostra.Ndk

open System
open Nostra
open Nostra.Client
open Nostra.Client.Request
open Nostra.Client.Communication
open Nostra.Client.Response

// ============================================================================
// EFFECTS - Side effects to be executed
// ============================================================================
module Effect =
    open State

    type Effect =
        | NoEffect
        | ConnectToRelayEffect of Uri
        | DisconnectFromRelayEffect of Uri * RelayClient
        | StartListeningEffect of Uri * RelayClient
        | PublishToRelayEffect of RelayClient * Event
        | SubscribeOnRelayEffect of RelayClient * SubscriptionId * SubscriptionFilter list
        | UnsubscribeOnRelayEffect of RelayClient * SubscriptionId
        /// Sign an account's login on a relay's connection (NIP-42), answering this challenge, and
        /// dispatch AuthenticationSigned with it
        | SignAuthenticationEffect of Uri * RelayClient * challenge: string * AuthorId * Signer
        /// Send a signed login to a relay (AUTH)
        | AuthenticateOnRelayEffect of RelayClient * Event
        | NotifyEventListeners of Uri * SubscriptionId * Event * Map<ListenerId, (Uri -> SubscriptionId -> Event -> unit)>
        | NotifyNoticeListeners of Uri * string * Map<ListenerId, (Uri -> string -> unit)>
        | NotifyAckListeners of Uri * EventId * bool * string * Map<ListenerId, (Uri -> EventId -> bool -> string -> unit)>
        | NotifyEoseListeners of Uri * string * Map<ListenerId, (Uri -> string -> unit)>
        | NotifyCountListeners of Uri * SubscriptionId * int * Map<ListenerId, (Uri -> SubscriptionId -> int -> unit)>
        /// Pure effect: all relays have sent EOSE for this subscription
        | AllEoseReceived of SubscriptionId
        /// Pure effect: relay closed a subscription
        | SubscriptionClosed of Uri * SubscriptionId * string
        /// Persist event to disk cache
        | PersistEvent of Event
        /// Record an event as seen, so relays sending it are ignored
        | MarkSeen of Uri * EventId
        /// Undo the mark an event got when a relay sent it, so the next relay that sends it is heard
        | ForgetSeen of EventId
        | DispatchMsg of Msg.Msg
        | DispatchAfter of TimeSpan * Msg.Msg
        | FetchProfileImageEffect of AuthorId * string * string  // author, picture URL, profile name
        | Batch of Effect list
