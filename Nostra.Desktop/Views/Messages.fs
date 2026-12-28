namespace Nostra.Desktop

open System
open Avalonia
open Avalonia.Controls
open Avalonia.Controls.Primitives
open Avalonia.FuncUI
open Avalonia.FuncUI.DSL
open Avalonia.FuncUI.Types
open Avalonia.Input
open Avalonia.Input.Platform
open Avalonia.Interactivity
open Avalonia.Layout
open Avalonia.Media
open Nostra
open Nostra.Desktop.Store
open Styles

/// The account's private messages (NIP-17): its rooms, each the set of people a message is for,
/// and their messages. Each message came in a gift wrap for the account, which App opened with its
/// secret key: no one else can read them, nor tell who wrote to whom. Rooms with people the
/// account follows, or that it wrote in, are its chats; the others are requests, where strangers'
/// messages and spam go.
module Messages =

    /// How many of a room's messages are drawn at first, the newest: "Show earlier" draws more
    let pageSize = 200

    /// The most people a room is made for here: NIP-17 advises another way for larger groups
    let maxRoomSize = 10

    type Tab =
        /// Rooms with people the account follows, or that it wrote in or opened
        | Chats
        /// The others
        | Requests

    /// What became of a message sent from here, for one member of its room
    type Delivery =
        /// Sent, and no relay has answered yet
        | Sending
        /// A relay took it
        | Delivered
        /// No relay took it, and why
        | NotDelivered of reason: string

    /// Someone typed for a new room
    type Member =
        /// Their public key: an npub, an nprofile or hex
        | Key of AuthorId
        /// Their NIP-05 address (name@domain), which names their key once looked up
        | Address of string

    /// The new room, while the NIP-05 addresses typed for it are looked up
    type Lookup = {
        /// The people typed by their keys
        Keys: AuthorId list
        /// Each address, and the key it names once found
        Addresses: Map<string, AuthorId option>
    }

    type Model = {
        /// The account whose messages they are
        Account: AuthorId option
        /// The account's rooms, by key: their members
        Rooms: Map<string, AuthorId list>
        /// Each room's messages, oldest first
        Messages: Map<string, ChatMessage list>
        /// The messages held, by id (hex): each member's gift wrap holds the same message
        Known: Set<string>
        /// The rooms opened here, which count as chats before a message is written in them
        Started: Set<string>
        /// The room shown
        Open: string option
        Tab: Tab
        /// What is typed in each room
        Drafts: Map<string, string>
        /// The people a new room is for, as typed: npubs, nprofiles, hex keys or NIP-05 addresses,
        /// or a name, to find among the people the app knows
        NewRoom: string
        NewRoomRefusal: string option
        /// The NIP-05 addresses typed for the new room, being looked up
        Lookup: Lookup option
        /// The people picked for the new room in the list of those the app knows
        Picked: AuthorId list
        /// Which of the people listed for the name typed is chosen, as the arrows move it (taken
        /// modulo how many are listed)
        Suggested: int
        /// What the account read. None until App gives it.
        Read: MessagesRead option
        /// Whether the page is shown: the room shown is read as its messages come
        IsShown: bool
        /// Gift wraps for the account that it could not open: without its secret key here, or
        /// not messages
        Unopened: int
        /// Whether the gift wraps Ndk stored are being opened
        Loading: bool
        /// The relays each member of a room receives messages on (kind 10050), by key (hex). Empty:
        /// the relays were asked and have no list. Absent: not known yet.
        Relays: Map<string, string list>
        /// What became of the messages sent from here, by message id (hex), for each member (hex)
        Deliveries: Map<string, Map<string, Delivery>>
        /// How many of each room's messages are drawn, beyond `pageSize`
        Earlier: Map<string, int>
    }

    type Msg =
        /// From the app: messages opened from gift wraps, Ndk's or a relay's
        | Received of ChatMessage list
        /// From the app: gift wraps that could not be opened
        | NotOpened of int
        /// From the app: Ndk's gift wraps were opened
        | Loaded
        /// From the app: the page is shown, or left
        | PageShown
        | PageLeft
        /// From the app: the room of the account and these people is wanted (an author's page's
        /// Message)
        | OpenWith of AuthorId list
        /// From the app: a message sent from here, before any relay has it
        | Sent of ChatMessage
        /// From the app: what became of a message (id, hex) for a member (hex)
        | DeliveryChanged of messageId: string * memberKey: string * Delivery
        /// From the app: the relays these people receive messages on, as far as the app knows
        | RelaysFound of (AuthorId * string list) list
        | OpenRoom of string
        /// The chat's Back, or Messages chosen in the sidebar: the list of chats
        | CloseRoom
        | SelectTab of Tab
        | UpdateDraft of string
        | Send
        | UpdateNewRoom of string
        | StartRoom
        /// From the app: what a NIP-05 address typed for the new room names, or why it names none
        | AddressResolved of address: string * Result<AuthorId, string>
        /// One of the people the app knows, found by what was typed last
        | PickSuggestion of AuthorId
        | Unpick of AuthorId
        /// The arrows, in the list of people for the name typed
        | MoveSuggestion of int
        | ShowEarlier
        | ShowAuthor of AuthorId
        | SetUpRelays

    type ExternalMsg =
        /// A message to the members of a room: App seals it for each, sends it, and answers `Sent`
        | SendMessage of members: AuthorId list * content: string
        /// The account read more: App saves it
        | ReadChanged of MessagesRead
        /// The relays these people receive messages on are wanted, to write to them
        | RelaysWanted of AuthorId list
        /// The profiles of these people are wanted, for their names and pictures
        | ProfilesWanted of AuthorId list
        /// What these NIP-05 addresses name is wanted (NIP-05): App answers `AddressResolved`
        | ResolveAddresses of string list
        | OpenAuthor of AuthorId
        /// Settings > Relays, where the account's message relays are set
        | OpenRelaySettings

    /// The messages of `account`, which read them as `read` says
    let init (account: AuthorId option) (read: MessagesRead option) = {
        Account = account
        Rooms = Map.empty
        Messages = Map.empty
        Known = Set.empty
        Started = Set.empty
        Open = None
        Tab = Chats
        Drafts = Map.empty
        NewRoom = ""
        NewRoomRefusal = None
        Lookup = None
        Picked = []
        Suggested = 0
        Read = read
        IsShown = false
        Unopened = 0
        Loading = account.IsSome
        Relays = Map.empty
        Deliveries = Map.empty
        Earlier = Map.empty
    }

    let private hex (eventId: EventId) = EventId.toHex eventId

    let private messagesOf (room: string) (model: Model) =
        model.Messages |> Map.tryFind room |> Option.defaultValue []

    /// The members of a room other than the account: none in a room of the account alone
    let othersIn (room: string) (model: Model) =
        let members = model.Rooms |> Map.tryFind room |> Option.defaultValue []
        match model.Account with
        | Some account -> ChatMessage.othersFor account members
        | None -> members

    /// Whether a message is unread: someone else's, sent after the account last read its room
    let isUnread (model: Model) (message: ChatMessage) =
        match model.Read, model.Account with
        | Some read, Some account when not (AuthorId.equals message.From account) ->
            message.CreatedAt > read.Since
            && read.Rooms |> Map.tryFind message.Room |> Option.forall (fun at -> message.CreatedAt > at)
        | _ -> false

    /// Whether a room is one of the account's chats: it wrote in it or opened it, it is alone in
    /// it, or it follows someone in it (`follows`)
    let isChat (follows: AuthorId -> bool) (room: string) (model: Model) =
        let others = othersIn room model
        model.Started.Contains room
        || others.IsEmpty
        || others |> List.exists follows
        || (match model.Account with
            | Some account -> messagesOf room model |> List.exists (fun message -> AuthorId.equals message.From account)
            | None -> false)

    /// How many messages of the account's chats are unread: the sidebar counts them. Requests are
    /// not counted, as strangers' messages would be.
    let unread (follows: AuthorId -> bool) (model: Model) =
        model.Messages
        |> Seq.filter (fun (KeyValue (room, _)) -> isChat follows room model)
        |> Seq.sumBy (fun (KeyValue (_, messages)) -> messages |> List.filter (isUnread model) |> List.length)

    // The room shown is read up to its newest message, while the page is shown. A message that
    // comes later dated before that, as relays deliver late, stays read: it would not show where
    // the account looks.
    let private markRead (model: Model) =
        match model.Open, model.Read with
        | Some room, Some read when model.IsShown ->
            match messagesOf room model with
            | [] -> model, []
            | messages ->
                let newest = messages |> List.map _.CreatedAt |> List.max
                if read.Rooms |> Map.tryFind room |> Option.exists (fun at -> at >= newest) then model, []
                else
                    let read = { read with Rooms = Map.add room newest read.Rooms }
                    { model with Read = Some read }, [ ReadChanged read ]
        | _ -> model, []

    // The rooms' members whose message relays are not known yet
    let private relaysWanted (members: AuthorId list) (model: Model) =
        let wanted = members |> List.filter (fun author -> not (model.Relays.ContainsKey (AuthorId.toHex author)))
        if wanted.IsEmpty then [] else [ RelaysWanted wanted ]

    // Their names and pictures, and the relays they receive messages on
    let private openRoom (room: string) (model: Model) =
        let shown, read = markRead { model with Open = Some room; NewRoomRefusal = None }
        let members = model.Rooms |> Map.tryFind room |> Option.defaultValue []
        let others = match model.Account with Some account -> ChatMessage.othersFor account members | None -> members
        shown, read @ relaysWanted members model @ (if others.IsEmpty then [] else [ ProfilesWanted others ])

    let private separators = [| ' '; ','; '\n'; '\t' |]

    /// Someone typed for a new room: an npub, an nprofile or a hex key; or a NIP-05 address
    /// (name@domain, lowercase, or a domain's "_@domain"), with "nostr:" or "@" before it or not
    let parseMember (word: string) : Result<Member, string> =
        let notSomeone = $"{word} is not someone's key nor a NIP-05 address: type an npub, an nprofile, a hex public key or name@domain, or pick someone in the list."
        let word = if word.StartsWith "nostr:" then word.Substring 6 else word
        match Shareable.decode word with
        | Some (NPub author) | Some (NProfile (author, _)) -> Ok (Key author)
        | Some (NSec _) -> Error "That is a secret key (nsec): never share it. Type their public key (npub) instead."
        | Some _ -> Error notSomeone
        | None ->
            match AuthorId.parse word with
            | Ok author -> Ok (Key author)
            | Error _ ->
                match NostrService.tryNip05Address word with
                | Some address -> Ok (Address address)
                | None -> Error notSomeone

    /// The people typed for a new room, apart by spaces or commas
    let parseMembers (text: string) : Result<Member list, string> =
        let words = text.Split(separators, StringSplitOptions.RemoveEmptyEntries) |> List.ofArray
        let parsed = words |> List.map parseMember
        match parsed |> List.tryPick (function Error error -> Some error | Ok _ -> None) with
        | Some error -> Error error
        | None ->
            let members =
                parsed
                |> List.choose Result.toOption
                |> List.distinctBy (function Key author -> AuthorId.toHex author | Address address -> address)
            if members.IsEmpty then Error "Type their public key or NIP-05 address, or a name to find them."
            elif members.Length > maxRoomSize then Error $"A room is for {maxRoomSize} people at most: NIP-17 advises another way for larger groups."
            else Ok members

    /// What is typed last in the box of the new room, to find among the people the app knows by
    /// their names or NIP-05 address: none after a space, or once it is a key or a whole NIP-05
    /// address. An address is looked up, not taken from the profiles that claim it: anyone can
    /// write any address in their profile.
    let typedName (text: string) =
        match text.Split(separators) |> Array.last with
        | "" -> None
        | word when parseMember word |> Result.isOk -> None
        | word -> Some (word.TrimStart '@')

    let private withRoom (members: AuthorId list) (model: Model) =
        let members = members |> List.distinctBy AuthorId.toHex |> List.sortBy AuthorId.toHex
        let room = PrivateMessage.roomKey members
        room,
        { model with
            Rooms = if model.Rooms.ContainsKey room then model.Rooms else Map.add room members model.Rooms
            Started = Set.add room model.Started
            Tab = Chats }

    let rec update (msg: Msg) (model: Model) : Model * ExternalMsg list =
        match msg with
        | Received messages ->
            let added =
                messages
                |> List.distinctBy (_.Id >> hex)
                |> List.filter (fun message -> not (model.Known.Contains (hex message.Id)))
            if added.IsEmpty then model, []
            else
                let rooms = added |> List.fold (fun rooms message -> if Map.containsKey message.Room rooms then rooms else Map.add message.Room message.Members rooms) model.Rooms
                let messages =
                    added
                    |> List.groupBy _.Room
                    |> List.fold (fun all (room, more) ->
                        // Stable: messages of the same second keep the order they came in
                        Map.add room (messagesOf room model @ more |> List.sortBy _.CreatedAt) all) model.Messages
                let known = added |> List.fold (fun known message -> Set.add (hex message.Id) known) model.Known
                markRead { model with Rooms = rooms; Messages = messages; Known = known }

        | NotOpened count -> { model with Unopened = model.Unopened + count }, []

        | Loaded -> { model with Loading = false }, []

        | PageShown -> markRead { model with IsShown = true }

        | PageLeft -> { model with IsShown = false }, []

        | OpenWith others ->
            match model.Account with
            | Some account ->
                let room, withIt = withRoom (account :: others) model
                openRoom room withIt
            | None -> model, []

        | Sent message ->
            let pending =
                message.Members |> List.map (fun recipient -> AuthorId.toHex recipient, Sending) |> Map.ofList
            let received, external = update (Received [ message ]) { model with Deliveries = Map.add (hex message.Id) pending model.Deliveries }
            received, external

        | DeliveryChanged (messageId, memberKey, delivery) ->
            match model.Deliveries |> Map.tryFind messageId with
            | Some deliveries ->
                let changed =
                    match deliveries |> Map.tryFind memberKey, delivery with
                    // Once a relay took it, it is delivered, whatever the others say
                    | Some Delivered, _ -> deliveries
                    | _ -> Map.add memberKey delivery deliveries
                { model with Deliveries = Map.add messageId changed model.Deliveries }, []
            | None -> model, []

        | RelaysFound found ->
            { model with Relays = found |> List.fold (fun relays (author, urls) -> Map.add (AuthorId.toHex author) urls relays) model.Relays }, []

        | OpenRoom room -> openRoom room model

        | CloseRoom -> { model with Open = None }, []

        | SelectTab tab -> { model with Tab = tab }, []

        | UpdateDraft text ->
            match model.Open with
            | Some room when Map.tryFind room model.Drafts |> Option.defaultValue "" <> text ->
                { model with Drafts = Map.add room text model.Drafts }, []
            | _ -> model, []

        | Send ->
            match model.Open with
            | Some room ->
                let text = model.Drafts |> Map.tryFind room |> Option.defaultValue ""
                if String.IsNullOrWhiteSpace text then model, []
                else
                    let members = model.Rooms |> Map.tryFind room |> Option.defaultValue []
                    { model with Drafts = Map.remove room model.Drafts }, [ SendMessage (members, text.Trim()) ]
            | None -> model, []

        | UpdateNewRoom text when text = model.NewRoom -> model, []
        // Typing again forgets a lookup: what it finds is no longer what is typed
        | UpdateNewRoom text -> { model with NewRoom = text; NewRoomRefusal = None; Lookup = None; Suggested = 0 }, []

        | MoveSuggestion step -> { model with Suggested = model.Suggested + step }, []

        | PickSuggestion author ->
            // In place of the name typed
            let typed = model.NewRoom.Split(separators) |> Array.last
            { model with
                Picked = model.Picked @ [ author ] |> List.distinctBy AuthorId.toHex
                NewRoom = model.NewRoom.Substring(0, model.NewRoom.Length - typed.Length)
                NewRoomRefusal = None
                Lookup = None
                Suggested = 0 }, []

        | Unpick author ->
            { model with Picked = model.Picked |> List.filter (AuthorId.equals author >> not); NewRoomRefusal = None }, []

        | StartRoom when model.Lookup.IsSome -> model, []

        | StartRoom ->
            let typed = if model.NewRoom.Trim() = "" then Ok [] else parseMembers model.NewRoom
            match model.Account, typed with
            | _, Error refusal -> { model with NewRoomRefusal = Some refusal }, []
            | Some account, Ok typed ->
                let keys = model.Picked @ (typed |> List.choose (function Key author -> Some author | Address _ -> None)) |> List.distinctBy AuthorId.toHex
                let addresses = typed |> List.choose (function Address address -> Some address | Key _ -> None)
                if keys.IsEmpty && addresses.IsEmpty then model, []
                elif keys.Length + addresses.Length > maxRoomSize then
                    { model with NewRoomRefusal = Some $"A room is for {maxRoomSize} people at most: NIP-17 advises another way for larger groups." }, []
                elif addresses.IsEmpty then
                    let room, withIt = withRoom (account :: keys) model
                    openRoom room { withIt with NewRoom = ""; Picked = [] }
                else
                    { model with Lookup = Some { Keys = keys; Addresses = addresses |> List.map (fun address -> address, None) |> Map.ofList } },
                    [ ResolveAddresses addresses ]
            | None, _ -> model, []

        | AddressResolved (address, found) ->
            match model.Lookup, model.Account with
            | Some lookup, Some account when lookup.Addresses.ContainsKey address ->
                match found with
                | Error reason ->
                    { model with Lookup = None; NewRoomRefusal = Some $"{address}: {reason.TrimEnd '.'}." }, []
                | Ok author ->
                    let addresses = Map.add address (Some author) lookup.Addresses
                    match addresses |> Map.toList |> List.map snd |> List.choose id with
                    | resolved when resolved.Length = addresses.Count ->
                        let room, withIt = withRoom (account :: lookup.Keys @ resolved) model
                        openRoom room { withIt with NewRoom = ""; Picked = []; Lookup = None }
                    | _ -> { model with Lookup = Some { lookup with Addresses = addresses } }, []
            // Typed again meanwhile
            | _ -> model, []

        | ShowEarlier ->
            match model.Open with
            | Some room ->
                let earlier = model.Earlier |> Map.tryFind room |> Option.defaultValue 0
                { model with Earlier = Map.add room (earlier + pageSize) model.Earlier }, []
            | None -> model, []

        | ShowAuthor author -> model, [ OpenAuthor author ]

        | SetUpRelays -> model, [ OpenRelaySettings ]

    // ---- View ----

    /// What stops the account from sending, as App sees it: no secret key here, or no relays of
    /// its own to receive messages on
    type Blocked = string option

    let private nameOf (store: DomainStore) (feed: Feed.Model) (author: AuthorId) =
        Feed.profileOf store feed author
        |> Option.bind (fun profile -> profile.DisplayName |> Option.orElse profile.Name)
        |> Option.filter (String.IsNullOrWhiteSpace >> not)
        |> Option.defaultWith (fun () -> (NostrService.formatAuthorId author)[..15] + "…")

    let private roomName (store: DomainStore) (feed: Feed.Model) (room: string) (model: Model) =
        match othersIn room model with
        | [] -> "Notes to yourself"
        | others -> others |> List.map (nameOf store feed) |> String.concat ", "

    /// The room's subject: the newest a message gave it
    let private subjectOf (room: string) (model: Model) =
        messagesOf room model |> List.rev |> List.tryPick _.Subject

    // A line of text, hidden when there is none: the children keep their places
    let private note (color: IBrush) (text: string option) : IView =
        TextBlock.create (Attrs.wrappedText @ [
            TextBlock.fontSize FontSizes.small
            TextBlock.foreground color
            TextBlock.text (text |> Option.defaultValue "")
            TextBlock.isVisible text.IsSome
        ])

    /// The pictures of a room's people: the first one's, and a count of the others
    let private roomPicture (size: float) (store: DomainStore) (feed: Feed.Model) (others: AuthorId list) (account: AuthorId option) : IView =
        let first = others |> List.tryHead |> Option.orElse account
        Panel.create [
            Panel.width size
            Panel.height size
            Panel.verticalAlignment VerticalAlignment.Center
            Panel.children [
                match first with
                | Some author -> EventLists.avatar (Feed.follows feed author) size author (Feed.profileOf store feed author)
                | None -> ()
                if others.Length > 1 then
                    Border.create [
                        Border.horizontalAlignment HorizontalAlignment.Right
                        Border.verticalAlignment VerticalAlignment.Bottom
                        Border.minWidth 20.0
                        Border.height 20.0
                        Border.padding (Thickness(4.0, 0.0))
                        Border.cornerRadius (CornerRadius 10.0)
                        Border.background Colors.primaryButton
                        Border.borderBrush Colors.contentBackground
                        Border.borderThickness 2.0
                        ToolTip.tip $"And {others.Length - 1} more"
                        Border.child (
                            TextBlock.create [
                                TextBlock.text $"+{others.Length - 1}"
                                TextBlock.fontSize FontSizes.tiny
                                TextBlock.fontWeight FontWeight.Bold
                                TextBlock.foreground Colors.buttonText
                                TextBlock.horizontalAlignment HorizontalAlignment.Center
                                TextBlock.verticalAlignment VerticalAlignment.Center
                            ])
                    ]
            ]
        ]

    let private countBadge (count: int) (tip: string) : IView =
        Border.create [
            Border.minWidth 20.0
            Border.height 18.0
            Border.padding (Thickness(6.0, 0.0))
            Border.margin (Thickness(6.0, 0.0, 0.0, 0.0))
            Border.cornerRadius (CornerRadius 9.0)
            Border.verticalAlignment VerticalAlignment.Center
            Border.background Colors.notificationBadge
            Border.isVisible (count > 0)
            ToolTip.tip tip
            Border.child (
                TextBlock.create [
                    TextBlock.text (if count > 99 then "99+" else string count)
                    TextBlock.fontSize FontSizes.tiny
                    TextBlock.fontWeight FontWeight.Bold
                    TextBlock.foreground Brushes.White
                    TextBlock.horizontalAlignment HorizontalAlignment.Center
                    TextBlock.verticalAlignment VerticalAlignment.Center
                ])
        ]

    /// A chat in the list, as a card: its people's picture, their names, how many of its messages
    /// are unread and how old the newest is; under them, the newest message and how many there are.
    /// A click opens it.
    let private chatCard (store: DomainStore) (feed: Feed.Model) (room: string) (model: Model) dispatch : IView =
        let messages = messagesOf room model
        let last = messages |> List.tryLast
        let unreadCount = messages |> List.filter (isUnread model) |> List.length
        let excerpt =
            match last with
            | Some message ->
                let text = if message.IsFile then "A file" else Feed.plainText store feed message.Content
                let yours = model.Account |> Option.exists (AuthorId.equals message.From)
                (if yours then "You: " else "") + text
            | None -> "No message yet"
        Button.create [
            Button.horizontalAlignment HorizontalAlignment.Stretch
            Button.horizontalContentAlignment HorizontalAlignment.Stretch
            Button.padding (Thickness(14.0, 12.0))
            Button.margin (Thickness(0.0, 0.0, 0.0, 8.0))
            Button.cornerRadius Radius.large
            Button.background Colors.cardBackground
            ToolTip.tip (subjectOf room model |> Option.map (fun subject -> $"Subject: {subject}") |> Option.toObj)
            Button.onClick ((fun _ -> dispatch (OpenRoom room)), SubPatchOptions.OnChangeOf room)
            Button.content (
                Grid.create [
                    Grid.columnDefinitions "Auto,*,Auto"
                    Grid.rowDefinitions "Auto,Auto"
                    Grid.children [
                        Border.create [
                            Grid.rowSpan 2
                            Border.margin (Thickness(0.0, 0.0, 16.0, 0.0))
                            Border.verticalAlignment VerticalAlignment.Center
                            Border.child (roomPicture 52.0 store feed (othersIn room model) model.Account)
                        ]
                        TextBlock.create (Attrs.ellipsisText @ [
                            Grid.column 1
                            TextBlock.verticalAlignment VerticalAlignment.Center
                            TextBlock.fontSize FontSizes.large
                            TextBlock.fontWeight (if unreadCount > 0 then FontWeight.Bold else FontWeight.SemiBold)
                            TextBlock.foreground Colors.link
                            TextBlock.text (roomName store feed room model)
                        ])
                        StackPanel.create [
                            Grid.column 2
                            StackPanel.orientation Orientation.Horizontal
                            StackPanel.verticalAlignment VerticalAlignment.Center
                            StackPanel.margin (Thickness(12.0, 0.0, 0.0, 0.0))
                            StackPanel.children [
                                TextBlock.create [
                                    TextBlock.fontSize FontSizes.small
                                    TextBlock.fontWeight (if unreadCount > 0 then FontWeight.Bold else FontWeight.Normal)
                                    TextBlock.foreground (if unreadCount > 0 then Colors.link else Colors.muted)
                                    TextBlock.text $"{unreadCount} unread"
                                ]
                                match last with
                                | Some message ->
                                    TextBlock.create [
                                        TextBlock.fontSize FontSizes.small
                                        TextBlock.foreground Colors.muted
                                        TextBlock.text "  ·  "
                                    ]
                                    TextBlock.create [
                                        TextBlock.fontSize FontSizes.small
                                        TextBlock.foreground Colors.normalText
                                        Common.ageText message.CreatedAt
                                        ToolTip.tip (Common.fullDate message.CreatedAt)
                                    ]
                                | None -> ()
                            ]
                        ]
                        TextBlock.create (Attrs.ellipsisText @ [
                            Grid.row 1
                            Grid.column 1
                            TextBlock.margin (Thickness(0.0, 6.0, 0.0, 0.0))
                            TextBlock.foreground (if unreadCount > 0 then Colors.selectedText else Colors.normalText)
                            TextBlock.text excerpt
                        ])
                        TextBlock.create [
                            Grid.row 1
                            Grid.column 2
                            TextBlock.margin (Thickness(12.0, 6.0, 0.0, 0.0))
                            TextBlock.horizontalAlignment HorizontalAlignment.Right
                            TextBlock.fontSize FontSizes.small
                            TextBlock.foreground Colors.muted
                            TextBlock.text (if messages.Length = 1 then "1 message" else $"{messages.Length} messages")
                        ]
                    ]
                ])
        ]

    /// What became of a message sent from here, in a few words, and the details for its tip
    let private deliveryText (store: DomainStore) (feed: Feed.Model) (model: Model) (message: ChatMessage) =
        match model.Deliveries |> Map.tryFind (hex message.Id), model.Account with
        | Some deliveries, Some account ->
            let isYou (key: string) = key = AuthorId.toHex account
            let who (key: string) =
                if isYou key then "your other clients"
                else
                    match AuthorId.parse key with
                    | Ok author -> nameOf store feed author
                    | Error _ -> key
            let failed = deliveries |> Map.toList |> List.choose (fun (key, delivery) -> match delivery with NotDelivered reason -> Some (key, reason) | _ -> None)
            let sending = deliveries |> Map.exists (fun _ delivery -> delivery = Sending)
            let details = failed |> List.map (fun (key, reason) -> $"Not delivered to {who key}: {reason}") |> String.concat "\n"
            match failed, sending with
            | [], true -> Some ("Sending…", None)
            | [], false -> Some ("Sent", None)
            | failed, _ when failed.Length = deliveries.Count -> Some ("Not sent", Some details)
            | failed, _ when failed |> List.forall (fst >> isYou) -> Some ((if sending then "Sending…" else "Sent") + ", not kept for your other clients", Some details)
            | failed, _ -> Some ($"""Not delivered to {failed |> List.filter (fst >> isYou >> not) |> List.map (fst >> who) |> String.concat ", "}""", Some details)
        | _ -> None

    // The account's own messages: a deep blue, dark enough for links and mentions, drawn in the
    // link color as in notes, to read on it
    let private ownBubble = SolidColorBrush(Color.FromRgb(46uy, 54uy, 104uy)) :> IBrush

    // A failure, on the account's own messages: the warning color is too dark there
    let private failedOnOwn = SolidColorBrush(Color.FromRgb(255uy, 221uy, 150uy)) :> IBrush

    // The time and delivery of the account's own messages
    let private detailOnOwn = SolidColorBrush(Color.FromArgb(190uy, 255uy, 255uy, 255uy)) :> IBrush

    /// Right-click on a message: its text drawn as a note's cannot be selected
    let private messageMenu (message: ChatMessage) : IView<ContextMenu> =
        ContextMenu.create [
            ContextMenu.viewItems [
                MenuItem.create [
                    MenuItem.header "Copy text"
                    MenuItem.onClick (
                        (fun e ->
                            // The window's clipboard, through the message the menu opened on
                            let clipboard =
                                match e.Source with
                                | :? MenuItem as item ->
                                    let onMessage =
                                        match item.Parent with
                                        | :? ContextMenu as menu -> menu.PlacementTarget |> Option.ofObj |> Option.map (fun target -> target :> Visual)
                                        | _ -> None
                                    onMessage
                                    |> Option.defaultValue (item :> Visual)
                                    |> TopLevel.GetTopLevel
                                    |> Option.ofObj
                                    |> Option.bind (_.Clipboard >> Option.ofObj)
                                | _ -> None
                            clipboard |> Option.iter (fun clipboard -> clipboard.SetTextAsync message.Content |> ignore)),
                        SubPatchOptions.OnChangeOf (EventId.toHex message.Id))
                ]
            ]
        ]

    /// A message as a bubble, the account's on the right. Its content is drawn as a note's
    /// (`Feed.contentView`): Markdown, mentions, hashtags, links, pictures, quoted notes.
    let private bubble (store: DomainStore) (feed: Feed.Model) (isGroup: bool) (model: Model) (message: ChatMessage) dispatch feedDispatch : IView =
        let yours = model.Account |> Option.exists (AuthorId.equals message.From)
        let delivery = if yours then deliveryText store feed model message else None
        DockPanel.create [
            DockPanel.horizontalAlignment (if yours then HorizontalAlignment.Right else HorizontalAlignment.Left)
            DockPanel.margin (Thickness(0.0, 2.0))
            DockPanel.children [
                // Whose it is, in a room of more than two
                if isGroup && not yours then
                    Border.create (Common.opensOnClick (AuthorId.toHex message.From) (fun () -> dispatch (ShowAuthor message.From)) @ [
                        Border.dock Dock.Left
                        Border.verticalAlignment VerticalAlignment.Bottom
                        Border.margin (Thickness(0.0, 0.0, 6.0, 0.0))
                        ToolTip.tip (nameOf store feed message.From)
                        Border.child (EventLists.avatar (Feed.follows feed message.From) 28.0 message.From (Feed.profileOf store feed message.From))
                    ])
                Border.create [
                    Border.maxWidth 560.0
                    Border.padding (Thickness(12.0, 7.0))
                    Border.cornerRadius (CornerRadius 12.0)
                    Border.background (if yours then ownBubble else Colors.cardBackground)
                    Border.contextMenu (messageMenu message)
                    Border.child (
                        StackPanel.create [
                            StackPanel.spacing 3.0
                            StackPanel.children [
                                if isGroup && not yours then
                                    TextBlock.create [
                                        TextBlock.fontSize FontSizes.small
                                        TextBlock.fontWeight FontWeight.SemiBold
                                        TextBlock.foreground Colors.link
                                        TextBlock.text (nameOf store feed message.From)
                                    ]
                                match message.Subject with
                                | Some subject ->
                                    TextBlock.create [
                                        TextBlock.fontSize FontSizes.small
                                        TextBlock.fontStyle FontStyle.Italic
                                        TextBlock.foreground (if yours then detailOnOwn else Colors.muted)
                                        TextBlock.text $"Subject: {subject}"
                                    ]
                                | None -> ()
                                if message.IsFile then
                                    TextBlock.create [
                                        TextBlock.textWrapping TextWrapping.Wrap
                                        TextBlock.fontStyle FontStyle.Italic
                                        TextBlock.text "A file, which Nostra does not open yet."
                                    ]
                                else
                                    Feed.contentView store feed message.Id message.From message.Content message.Emoji feedDispatch
                                StackPanel.create [
                                    StackPanel.orientation Orientation.Horizontal
                                    StackPanel.horizontalAlignment HorizontalAlignment.Right
                                    StackPanel.spacing 6.0
                                    StackPanel.children [
                                        match delivery with
                                        | Some (text, details) ->
                                            TextBlock.create [
                                                TextBlock.fontSize FontSizes.tiny
                                                TextBlock.foreground (if details.IsSome then failedOnOwn else detailOnOwn)
                                                TextBlock.text text
                                                match details with
                                                | Some details -> ToolTip.tip details
                                                | None -> ()
                                            ]
                                        | None -> ()
                                        TextBlock.create [
                                            TextBlock.fontSize FontSizes.tiny
                                            TextBlock.foreground (if yours then detailOnOwn else Colors.muted)
                                            TextBlock.text (message.CreatedAt.ToLocalTime().ToString("HH:mm"))
                                            ToolTip.tip (Common.fullDate message.CreatedAt)
                                        ]
                                    ]
                                ]
                            ]
                        ])
                ]
            ]
        ]

    // A day's first message is under its date
    let private dayLine (day: DateTime) : IView =
        let today = DateTime.Now.Date
        TextBlock.create (Attrs.caption @ [
            TextBlock.horizontalAlignment HorizontalAlignment.Center
            TextBlock.margin (Thickness(0.0, 10.0, 0.0, 4.0))
            TextBlock.text (
                if day = today then "Today"
                elif day = today.AddDays -1.0 then "Yesterday"
                elif day.Year = today.Year then day.ToString("dddd, MMMM d")
                else day.ToString("MMMM d, yyyy"))
        ])

    /// The messages of a room, newest at the bottom. The list stays at its bottom as messages
    /// come, unless the account scrolled up.
    let private messageList (store: DomainStore) (feed: Feed.Model) (room: string) (model: Model) dispatch feedDispatch =
        let messages = messagesOf room model
        let isGroup = (othersIn room model).Length > 1
        let shown = pageSize + (model.Earlier |> Map.tryFind room |> Option.defaultValue 0)
        let hidden = max 0 (messages.Length - shown)
        let drawn = messages |> List.skip hidden
        ScrollViewer.create [
            ScrollViewer.verticalScrollBarVisibility ScrollBarVisibility.Auto
            ScrollViewer.horizontalScrollBarVisibility ScrollBarVisibility.Disabled
            ScrollViewer.init (fun viewer ->
                // Down to the newest at first, and as messages come while it is at the bottom
                viewer.ScrollChanged.Add(fun e ->
                    if e.ExtentDelta.Y > 0.0 then
                        let bottomBefore = viewer.Extent.Height - e.ExtentDelta.Y
                        if viewer.Offset.Y + viewer.Viewport.Height >= bottomBefore - 60.0 then
                            viewer.ScrollToEnd()))
            ScrollViewer.content (
                StackPanel.create [
                    StackPanel.margin (Thickness(0.0, 0.0, 14.0, 6.0))
                    StackPanel.children [
                        if hidden > 0 then
                            Button.create [
                                Button.horizontalAlignment HorizontalAlignment.Center
                                Button.margin (Thickness(0.0, 4.0))
                                Button.content $"Show earlier messages ({hidden})"
                                Button.onClick (fun _ -> dispatch ShowEarlier)
                            ]
                        for index, message in List.indexed drawn do
                            let day = message.CreatedAt.ToLocalTime().Date
                            if index = 0 || drawn[index - 1].CreatedAt.ToLocalTime().Date <> day then
                                dayLine day
                            bubble store feed isGroup model message dispatch feedDispatch
                    ]
                ])
        ]
        // Each room's list starts at its bottom
        |> View.withKey room

    /// What the account shown cannot send to in a room: the members without message relays
    let private unreachable (store: DomainStore) (feed: Feed.Model) (room: string) (model: Model) =
        othersIn room model
        |> List.filter (fun author -> model.Relays |> Map.tryFind (AuthorId.toHex author) |> Option.exists List.isEmpty)
        |> List.map (nameOf store feed)

    let private conversation (store: DomainStore) (feed: Feed.Model) (blocked: Blocked) (room: string) (model: Model) dispatch feedDispatch : IView =
        let others = othersIn room model
        let draft = model.Drafts |> Map.tryFind room |> Option.defaultValue ""
        let unreachable = unreachable store feed room model
        let cannotSend =
            match blocked with
            | Some reason -> Some reason
            | None when not others.IsEmpty && unreachable.Length = others.Length ->
                Some $"""{String.concat ", " unreachable} {(if others.Length = 1 then "has" else "have")} no relays for private messages (kind 10050): they cannot receive any yet."""
            | None -> None
        DockPanel.create [
            DockPanel.children [
                // Back to the chats, and who it is with: each name opens their page
                Border.create [
                    Border.dock Dock.Top
                    Border.padding (Thickness(0.0, 0.0, 0.0, 8.0))
                    Border.borderThickness (Thickness(0.0, 0.0, 0.0, 1.0))
                    Border.borderBrush Colors.borderColor
                    Border.child (
                        DockPanel.create [
                            DockPanel.children [
                                Common.backButton (fun () -> dispatch CloseRoom)
                                StackPanel.create [
                                    StackPanel.verticalAlignment VerticalAlignment.Center
                                    StackPanel.spacing 4.0
                                    StackPanel.children [
                                        WrapPanel.create [
                                            WrapPanel.children [
                                                if others.IsEmpty then
                                                    TextBlock.create (Attrs.subheading @ [ TextBlock.text "Notes to yourself" ])
                                                for author in others do
                                                    Border.create (Common.opensOnClick (AuthorId.toHex author) (fun () -> dispatch (ShowAuthor author)) @ [
                                                        Border.margin (Thickness(0.0, 0.0, 12.0, 4.0))
                                                        Border.background Brushes.Transparent
                                                        ToolTip.tip "Their page"
                                                        Border.child (
                                                            StackPanel.create [
                                                                StackPanel.orientation Orientation.Horizontal
                                                                StackPanel.spacing 8.0
                                                                StackPanel.children [
                                                                    EventLists.avatar (Feed.follows feed author) 32.0 author (Feed.profileOf store feed author)
                                                                    TextBlock.create [
                                                                        TextBlock.verticalAlignment VerticalAlignment.Center
                                                                        TextBlock.fontSize FontSizes.medium
                                                                        TextBlock.fontWeight FontWeight.SemiBold
                                                                        TextBlock.text (nameOf store feed author)
                                                                    ]
                                                                ]
                                                            ])
                                                    ])
                                            ]
                                        ]
                                        note Colors.muted (subjectOf room model |> Option.map (fun subject -> $"Subject: {subject}"))
                                    ]
                                ]
                            ]
                        ])
                ]
                // What is typed, at the bottom
                DockPanel.create [
                    DockPanel.dock Dock.Bottom
                    DockPanel.margin (Thickness(0.0, 8.0, 0.0, 0.0))
                    DockPanel.children [
                        StackPanel.create [
                            StackPanel.dock Dock.Top
                            StackPanel.spacing 4.0
                            StackPanel.margin (Thickness(0.0, 0.0, 0.0, 6.0))
                            StackPanel.children [
                                note Colors.warning cannotSend
                                note Colors.warning (
                                    if cannotSend.IsNone && not unreachable.IsEmpty then
                                        Some $"""{String.concat ", " unreachable} {(if unreachable.Length = 1 then "has" else "have")} no relays for private messages (kind 10050), and will not get what you send."""
                                    else None)
                            ]
                        ]
                        Button.create (Attrs.primaryButton @ [
                            Button.dock Dock.Right
                            Button.verticalAlignment VerticalAlignment.Bottom
                            Button.margin (Thickness(8.0, 0.0, 0.0, 0.0))
                            Button.padding (Thickness(16.0, 8.0))
                            Button.content "Send"
                            yield! Common.blockedUntil cannotSend (not (String.IsNullOrWhiteSpace draft)) "Seal it and send it to their relays for private messages, and to yours"
                            Button.onClick (fun _ -> dispatch Send)
                        ])
                        TextBox.create [
                            TextBox.acceptsReturn true
                            TextBox.textWrapping TextWrapping.Wrap
                            TextBox.minHeight 40.0
                            TextBox.maxHeight 160.0
                            TextBox.placeHolderText (if cannotSend.IsSome then "" else "Write a message. Enter sends it, Shift+Enter starts a new line.")
                            TextBox.isEnabled cannotSend.IsNone
                            TextBox.text draft
                            TextBox.onTextChanged (UpdateDraft >> dispatch)
                            TextBox.init (fun box ->
                                // Before the box adds a line: Enter sends, Shift+Enter is a new line
                                box.AddHandler(
                                    InputElement.KeyDownEvent,
                                    EventHandler<KeyEventArgs>(fun _ e ->
                                        if e.Key = Key.Enter && not (e.KeyModifiers.HasFlag KeyModifiers.Shift) then
                                            e.Handled <- true
                                            dispatch Send),
                                    RoutingStrategies.Tunnel))
                        ]
                        |> View.withKey $"compose-{room}"
                    ]
                ]
                messageList store feed room model dispatch feedDispatch
            ]
        ]

    let private emptyView (text: string) (caption: string) (action: (string * (unit -> unit)) option) : IView =
        StackPanel.create [
            StackPanel.verticalAlignment VerticalAlignment.Center
            StackPanel.horizontalAlignment HorizontalAlignment.Center
            StackPanel.maxWidth 440.0
            StackPanel.spacing 8.0
            StackPanel.children [
                TextBlock.create [
                    TextBlock.text text
                    TextBlock.fontSize FontSizes.medium
                    TextBlock.foreground Colors.normalText
                    TextBlock.horizontalAlignment HorizontalAlignment.Center
                ]
                TextBlock.create (Attrs.caption @ Attrs.wrappedText @ [
                    TextBlock.textAlignment TextAlignment.Center
                    TextBlock.text caption
                ])
                match action with
                | Some (label, act) ->
                    Button.create (Attrs.primaryButton @ [
                        Button.horizontalAlignment HorizontalAlignment.Center
                        Button.content label
                        Button.onClick (fun _ -> act ())
                    ])
                | None -> ()
            ]
        ]

    let private tabButton (current: Tab) (tab: Tab) (label: string) (count: int) dispatch : IView =
        Button.create [
            Button.background (if current = tab then Colors.selectedBackground else Brushes.Transparent)
            Button.padding (Thickness(12.0, 5.0))
            Button.margin (Thickness(0.0, 0.0, 6.0, 0.0))
            Button.onClick (fun _ -> dispatch (SelectTab tab))
            Button.content (
                StackPanel.create [
                    StackPanel.orientation Orientation.Horizontal
                    StackPanel.children [
                        TextBlock.create [
                            TextBlock.text label
                            TextBlock.foreground (if current = tab then Colors.selectedText else Colors.normalText)
                        ]
                        countBadge count $"{count} unread"
                    ]
                ])
        ]

    /// How many of the people the app knows are listed for a name typed in the new room's box
    let maxSuggested = 6

    /// The people the app knows whose names or NIP-05 address match what is typed last in the new
    /// room's box (`typedName`), the best first, as mentions find them: not those picked already,
    /// nor the account
    let suggestionsFor (store: DomainStore) (feed: Feed.Model) (follows: AuthorId -> bool) (model: Model) : UserProfile list =
        match typedName model.NewRoom with
        | None -> []
        | Some query ->
            let left = model.Picked @ Option.toList model.Account |> List.map AuthorId.toBytes
            Feed.knownProfiles store feed
            |> Seq.filter (fun profile -> left |> List.forall (fun key -> key <> AuthorId.toBytes profile.AuthorId))
            |> Mentions.suggestions follows query
            |> List.truncate maxSuggested

    // The people listed for the name typed, and the one the arrows chose: the box keeps them in its
    // Tag, as its keys are handled by a handler set when it was created
    type private Choices = { Authors: AuthorId list; Chosen: int }

    // Someone listed for the name typed: picture, name and NIP-05 address (or @name)
    let private suggestionView (store: DomainStore) (feed: Feed.Model) (isChosen: bool) (profile: UserProfile) dispatch : IView =
        let shown = Feed.profileOf store feed profile.AuthorId |> Option.defaultValue profile
        let name = Mentions.nameOf shown |> Option.defaultValue ""
        let detail =
            shown.Nip05
            |> Option.filter (String.IsNullOrWhiteSpace >> not)
            |> Option.map (fun address -> if address.StartsWith "_@" then address.Substring 2 else address)
            |> Option.orElse (shown.Name |> Option.filter (fun handle -> not (String.IsNullOrWhiteSpace handle) && handle <> name) |> Option.map ((+) "@"))
        Button.create [
            // The box keeps the focus
            Button.focusable false
            Button.clickMode ClickMode.Press
            Button.horizontalAlignment HorizontalAlignment.Stretch
            Button.horizontalContentAlignment HorizontalAlignment.Stretch
            Button.padding (Thickness(8.0, 5.0))
            Button.cornerRadius Radius.small
            Button.background (if isChosen then Colors.selectedBackground else Brushes.Transparent)
            Button.onClick (fun _ -> dispatch (PickSuggestion profile.AuthorId))
            Button.content (
                DockPanel.create [
                    DockPanel.children [
                        Border.create [
                            Border.dock Dock.Left
                            Border.margin (Thickness(0.0, 0.0, 10.0, 0.0))
                            Border.verticalAlignment VerticalAlignment.Center
                            Border.child (EventLists.avatar (Feed.follows feed profile.AuthorId) 28.0 profile.AuthorId (Some shown))
                        ]
                        StackPanel.create [
                            StackPanel.verticalAlignment VerticalAlignment.Center
                            StackPanel.children [
                                TextBlock.create (Attrs.ellipsisText @ [
                                    TextBlock.fontWeight FontWeight.SemiBold
                                    TextBlock.text name
                                ])
                                TextBlock.create (Attrs.caption @ Attrs.ellipsisText @ [
                                    TextBlock.text (detail |> Option.defaultValue "")
                                    TextBlock.isVisible detail.IsSome
                                ])
                            ]
                        ]
                    ]
                ])
        ]
        // A new control for another person: its click picks them, its picture loads when made
        |> View.withKey $"suggested:{AuthorId.toHex profile.AuthorId}:{shown.PictureData.IsSome}:{shown.Picture}"
        :> IView

    // Someone picked for the new room, with an × that takes them out
    let private pickedView (store: DomainStore) (feed: Feed.Model) (author: AuthorId) dispatch : IView =
        let profile = Feed.profileOf store feed author
        let name =
            profile
            |> Option.bind Mentions.nameOf
            |> Option.defaultValue (Shareable.encodeNpub author |> fun npub -> npub.Substring(0, 12) + "…")
        Border.create [
            Border.background Colors.selectedBackground
            Border.cornerRadius (CornerRadius 14.0)
            Border.padding (Thickness(3.0, 3.0, 4.0, 3.0))
            Border.margin (Thickness(0.0, 0.0, 6.0, 6.0))
            Border.child (
                StackPanel.create [
                    StackPanel.orientation Orientation.Horizontal
                    StackPanel.spacing 6.0
                    StackPanel.children [
                        EventLists.avatar (Feed.follows feed author) 22.0 author profile
                        TextBlock.create [
                            TextBlock.verticalAlignment VerticalAlignment.Center
                            TextBlock.maxWidth 180.0
                            TextBlock.textTrimming TextTrimming.CharacterEllipsis
                            TextBlock.text name
                        ]
                        Button.create [
                            Button.content "✕"
                            Button.fontSize FontSizes.small
                            Button.padding (Thickness(5.0, 1.0))
                            Button.background Brushes.Transparent
                            Button.verticalAlignment VerticalAlignment.Center
                            ToolTip.tip "Take them out"
                            Button.onClick (fun _ -> dispatch (Unpick author))
                        ]
                    ]
                ])
        ]
        |> View.withKey $"picked:{AuthorId.toHex author}:{profile |> Option.exists _.PictureData.IsSome}"
        :> IView

    // The box that starts a room: the people picked, the box, the addresses being looked up and
    // the people listed for the name typed. Disabled, with the reason, without the account's
    // secret key: what is written in a room is sealed and signed with it.
    let private newRoomView (store: DomainStore) (feed: Feed.Model) (follows: AuthorId -> bool) (model: Model) dispatch : IView =
        let suggested = suggestionsFor store feed follows model
        let chosen = if suggested.IsEmpty then 0 else ((model.Suggested % suggested.Length) + suggested.Length) % suggested.Length
        let choices = { Authors = suggested |> List.map _.AuthorId; Chosen = chosen }
        let blocked = Common.needsSecretKey feed.CanPublish "send private messages"
        StackPanel.create [
            StackPanel.spacing 4.0
            StackPanel.children [
                WrapPanel.create [
                    WrapPanel.isVisible (not model.Picked.IsEmpty)
                    WrapPanel.children [ for author in model.Picked -> pickedView store feed author dispatch ]
                ]
                DockPanel.create [
                    DockPanel.children [
                        Button.create [
                            Button.dock Dock.Right
                            Button.margin (Thickness(6.0, 0.0, 0.0, 0.0))
                            Button.content "Start"
                            yield! Common.blockedUntil blocked
                                ((model.NewRoom.Trim() <> "" || not model.Picked.IsEmpty) && model.Lookup.IsNone)
                                "Open the room with the people typed or picked"
                            Button.onClick (fun _ -> dispatch StartRoom)
                        ]
                        TextBox.create [
                            TextBox.placeHolderText (if model.Picked.IsEmpty then "Name, name@domain or npub" else "Add someone, or Start")
                            TextBox.text model.NewRoom
                            TextBox.tag choices
                            yield! Common.blockedBy blocked "Who it is with: a name, to pick among the people the app knows; a NIP-05 address (name@domain), looked up as you start; an npub, nprofile or hex public key. Several, apart by spaces, for a group."
                            TextBox.onTextChanged (UpdateNewRoom >> dispatch)
                            TextBox.init (fun box ->
                                // Before the box moves its caret: the arrows go through the people
                                // listed, Enter or Tab picks the one chosen, else Enter starts
                                box.AddHandler(
                                    InputElement.KeyDownEvent,
                                    EventHandler<KeyEventArgs>(fun _ e ->
                                        let choices = match box.Tag with :? Choices as choices -> choices | _ -> { Authors = []; Chosen = 0 }
                                        match e.Key, choices.Authors with
                                        | Key.Down, _ :: _ -> e.Handled <- true; dispatch (MoveSuggestion 1)
                                        | Key.Up, _ :: _ -> e.Handled <- true; dispatch (MoveSuggestion -1)
                                        | (Key.Enter | Key.Tab), authors when not authors.IsEmpty ->
                                            e.Handled <- true
                                            dispatch (PickSuggestion authors[min choices.Chosen (authors.Length - 1)])
                                        | Key.Enter, [] -> e.Handled <- true; dispatch StartRoom
                                        | _ -> ()),
                                    RoutingStrategies.Tunnel))
                        ]
                    ]
                ]
                note Colors.muted (
                    model.Lookup
                    |> Option.map (fun lookup ->
                        let waiting = lookup.Addresses |> Map.filter (fun _ found -> found.IsNone) |> Map.keys |> String.concat ", "
                        $"Looking up {waiting}…"))
                StackPanel.create [
                    StackPanel.isVisible (not suggested.IsEmpty)
                    StackPanel.children [
                        for index, profile in List.indexed suggested ->
                            suggestionView store feed (index = chosen) profile dispatch
                    ]
                ]
            ]
        ]

    /// The page, for `model.Account`. `follows` says whom the account follows. `blocked`: why it
    /// cannot send, if it cannot. `relaysMissing`: the account has no message relays of its own.
    /// `feedDispatch` takes what a message's content opens, as a note's would: a picture, a mention...
    let view (store: DomainStore) (feed: Feed.Model) (follows: AuthorId -> bool) (blocked: Blocked) (relaysMissing: bool) (model: Model) (onBack: unit -> unit) (feedDispatch: Feed.Msg -> unit) dispatch : IView =
        // The newest first
        let rooms =
            model.Rooms
            |> Map.keys
            |> Seq.map (fun room -> room, messagesOf room model |> List.tryLast |> Option.map _.CreatedAt |> Option.defaultValue DateTime.MaxValue)
            |> Seq.sortByDescending snd
            |> Seq.map fst
            |> List.ofSeq
        let chats, requests = rooms |> List.partition (fun room -> isChat follows room model)
        // A request from people the account muted, all of them, is hidden: strangers' spam
        let requests =
            if feed.Mutes.Authors.IsEmpty then requests
            else requests |> List.filter (fun room -> not (othersIn room model |> List.forall (fun author -> Mutes.hidesAuthor author feed.Mutes)))
        let unreadIn (rooms: string list) =
            rooms |> List.sumBy (fun room -> messagesOf room model |> List.filter (isUnread model) |> List.length)
        let listed = match model.Tab with Chats -> chats | Requests -> requests
        // The list of chats, kept under the chat open so that its scroll position stays
        let chatList : IView =
            DockPanel.create [
                DockPanel.isVisible model.Open.IsNone
                DockPanel.children [
                    DockPanel.create [
                        DockPanel.dock Dock.Top
                        DockPanel.margin (Spacing.bottom 10.0)
                        DockPanel.children [
                            Common.backButton onBack
                            StackPanel.create [
                                StackPanel.verticalAlignment VerticalAlignment.Center
                                StackPanel.spacing 2.0
                                StackPanel.children [
                                    TextBlock.create (Attrs.heading @ [ TextBlock.text "Messages" ])
                                    TextBlock.create (Attrs.caption @ [
                                        TextBlock.text "Private messages (NIP-17): only the people of a room can read them, and no one else can tell who wrote to whom."
                                    ])
                                ]
                            ]
                        ]
                    ]
                    StackPanel.create [
                        StackPanel.dock Dock.Top
                        StackPanel.spacing 6.0
                        // The cards' right edge, short of the scroll bar
                        StackPanel.margin (Thickness(0.0, 0.0, 12.0, 10.0))
                        StackPanel.children [
                            // The tabs, and the box that starts a chat
                            DockPanel.create [
                                DockPanel.children [
                                    StackPanel.create [
                                        StackPanel.dock Dock.Left
                                        StackPanel.orientation Orientation.Horizontal
                                        StackPanel.verticalAlignment VerticalAlignment.Top
                                        StackPanel.margin (Thickness(0.0, 0.0, 16.0, 0.0))
                                        StackPanel.children [
                                            tabButton model.Tab Chats "Chats" (unreadIn chats) dispatch
                                            tabButton model.Tab Requests "Requests" (unreadIn requests) dispatch
                                        ]
                                    ]
                                    StackPanel.create [
                                        StackPanel.dock Dock.Right
                                        StackPanel.width 420.0
                                        StackPanel.spacing 4.0
                                        StackPanel.children [
                                            newRoomView store feed follows model dispatch
                                            note Colors.error model.NewRoomRefusal
                                        ]
                                    ]
                                    Panel.create []
                                ]
                            ]
                            note Colors.muted (
                                match model.Tab with
                                | Requests -> Some "Messages from people you do not follow, in rooms you have not written in. Answer one to make it a chat."
                                | Chats -> None)
                            note Colors.muted (
                                if model.Loading then Some "Opening your stored messages…"
                                elif model.Unopened > 0 then
                                    Some (
                                        if blocked.IsSome then $"{model.Unopened} sealed messages for you could not be opened: {blocked.Value}"
                                        else $"{model.Unopened} sealed events for you were not messages, or could not be opened.")
                                else None)
                            // No one can write to the account yet
                            Border.create (Attrs.card @ [
                                Border.isVisible relaysMissing
                                Border.child (
                                    DockPanel.create [
                                        DockPanel.children [
                                            Button.create (Attrs.primaryButton @ [
                                                Button.dock Dock.Right
                                                Button.verticalAlignment VerticalAlignment.Center
                                                Button.margin (Thickness(12.0, 0.0, 0.0, 0.0))
                                                Button.content "Set up message relays"
                                                // Settings cannot change the list without the key
                                                yield! Common.blockedBy (Common.needsSecretKey feed.CanPublish "change its message relays") "Add them in Settings > Relays"
                                                Button.onClick (fun _ -> dispatch SetUpRelays)
                                            ])
                                            TextBlock.create (Attrs.wrappedText @ [
                                                TextBlock.verticalAlignment VerticalAlignment.Center
                                                TextBlock.foreground Colors.warning
                                                TextBlock.text "No one can send you private messages yet: you have no relays to receive them on (kind 10050). Add one to three in Settings > Relays, preferably relays that serve messages only to whom they are for, after a login."
                                            ])
                                        ]
                                    ])
                            ])
                        ]
                    ]
                    match listed with
                    | [] ->
                        TextBlock.create (Attrs.caption @ Attrs.wrappedText @ [
                            TextBlock.margin (Thickness(4.0, 12.0))
                            TextBlock.text (
                                match model.Tab with
                                | Chats -> "No chats yet. Start one above, or with Message on someone's page."
                                | Requests -> "No requests.")
                        ])
                    | listed ->
                        ScrollViewer.create [
                            ScrollViewer.verticalScrollBarVisibility ScrollBarVisibility.Auto
                            ScrollViewer.content (
                                StackPanel.create [
                                    StackPanel.margin (Thickness(0.0, 0.0, 12.0, 0.0))
                                    StackPanel.children [ for room in listed -> chatCard store feed room model dispatch ]
                                ])
                        ]
                ]
            ]
        Panel.create [
            Panel.margin Spacing.medium
            Panel.children [
                match model.Account with
                | None ->
                    DockPanel.create [
                        DockPanel.children [
                            Common.headerWithBack "Messages" onBack
                            emptyView "No account" "Add an account to see its private messages." None
                        ]
                    ]
                | Some _ ->
                    chatList
                    // The chat open, over the list: last, so that the list keeps its controls
                    match model.Open with
                    | Some room -> conversation store feed blocked room model dispatch feedDispatch
                    | None -> ()
            ]
        ]
        :> IView
