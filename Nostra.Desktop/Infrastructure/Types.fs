namespace Nostra.Desktop

open System
open Nostra

// Account represents a user identity
type Account = {
    Name: string
    PublicKey: AuthorId
    SecretKey: SecretKey option
    Picture: string option
    Relays: string list
    Following: AuthorId list
}

module Account =
    let private shortNpub (publicKey: AuthorId) =
        let npub = Shareable.encodeNpub publicKey
        $"{npub[..12]}..."

    /// An account known only by its keys. Without a secret key it can read but not publish.
    /// Until its profile is known, it is named after its npub.
    let create (publicKey: AuthorId) (secretKey: SecretKey option) = {
        Name = shortNpub publicKey
        PublicKey = publicKey
        SecretKey = secretKey
        Picture = None
        Relays = []
        Following = []
    }

    /// The name and picture of the account's profile; an account without a name keeps its npub
    let withProfile (name: string option) (picture: string option) (account: Account) =
        { account with
            Name = name |> Option.defaultValue (shortNpub account.PublicKey)
            Picture = picture }

    /// The keys of an account, from an nsec, an npub or a public key in hex. Keys copied as
    /// NIP-21 links (nostr:npub1...) are taken too.
    let parseKey (text: string) : Result<AuthorId * SecretKey option, string> =
        let text =
            let text = text.Trim()
            if text.StartsWith "nostr:" then text.Substring "nostr:".Length else text
        // Bech32 decoding throws on some malformed input
        let decodeWith decode = try decode text with _ -> None
        if text.StartsWith "nsec" then
            match decodeWith Shareable.decodeNsec with
            | Some secret -> Ok (SecretKey.getPubKey secret, Some secret)
            | None -> Error "That is not a valid nsec key."
        elif text.StartsWith "npub" then
            match decodeWith Shareable.decodeNpub with
            | Some publicKey -> Ok (publicKey, None)
            | None -> Error "That is not a valid npub key."
        else
            match AuthorId.parse (text.ToLowerInvariant()) with
            | Ok publicKey -> Ok (publicKey, None)
            | Error _ -> Error "Enter an nsec, an npub or a public key in hex (64 characters)."

// Navigation
type AppPage =
    | HomePage
    | NotificationsPage
    | BookmarksPage
    | SearchPage
    | SettingsPage

// Pure domain type - profile data from Nostr (no UI state like IsFollowed)
type UserProfile = {
    AuthorId: AuthorId
    Name: string option
    DisplayName: string option
    About: string option
    Picture: string option
    PictureData: byte[] option  // Cached image data
    Nip05: string option
}

module UserProfile =
    let empty authorId = {
        AuthorId = authorId
        Name = None
        DisplayName = None
        About = None
        Picture = None
        PictureData = None
        Nip05 = None
    }

// Feed events
type FeedEvent = {
    Id: EventId
    Author: AuthorId
    AuthorName: string option
    Content: string
    CreatedAt: DateTime
    Kind: Kind
    ReplyTo: EventId option
    Relays: string list
    RawJson: string
}

// Search
type SearchResult =
    | NotSearched
    | Searching
    | Found of UserProfile * IsFollowed: bool
    | NotFound of string

// Connection status (for NostrService compatibility)
type ConnectionStatus =
    | Disconnected
    | Connecting
    | Connected

// Relay connection
type RelayStatus =
    | RelayDisconnected
    | RelayConnecting
    | RelayConnected
    | RelayError of string

type RelayError = {
    Timestamp: DateTime
    Message: string
}

type RelayConfig = {
    Url: string
    Status: RelayStatus
    Enabled: bool
    Errors: RelayError list
}

// Stats for status panel
type ConnectionStats = {
    EventsReceived: int
    EventsStored: int
    RelaysConnected: int
    ActiveSubscriptions: int
}