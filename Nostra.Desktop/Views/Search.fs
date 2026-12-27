namespace Nostra.Desktop

open System
open System.Text.RegularExpressions
open Avalonia
open Avalonia.Controls
open Avalonia.Controls.Primitives
open Avalonia.FuncUI
open Avalonia.FuncUI.DSL
open Avalonia.FuncUI.Types
open Avalonia.Layout
open Avalonia.Media
open Nostra
open Nostra.Desktop.Common
open Nostra.Desktop.Store
open Styles

/// Finds what a pasted code names: a profile (npub, nprofile, hex public key or NIP-05 address)
/// or a note (note, nevent, naddr). App looks for it and opens its page in Home: the author's
/// page, or the note's thread. Other words are searched for in what notes and profiles say
/// (NIP-50), on the account's search relays: the page lists what they found.
module Search =

    /// What a search names
    type Target =
        /// A profile, by npub, nprofile or hex public key, with relays where it may be found
        | Profile of AuthorId * relays: string list
        /// A NIP-05 address (name@domain), which names a public key
        | Nip05 of string
        /// A note, by note or nevent: its id, relays where it may be found, and its author when known
        | Note of EventId * relays: string list * author: AuthorId option
        /// An addressable or replaceable event, by naddr: its kind, author, "d" tag and relays
        | Address of Kind * AuthorId * identifier: string * relays: string list
        /// Words to find in what notes and profiles say (NIP-50), on the search relays
        | Words of string

    type Status =
        | Idle
        /// What is being looked for
        | Looking of string
        | NotFound of string
        /// What was found, and opened in Home
        | Opened of string

    /// Which of what a search of words found is shown
    type ResultsTab =
        | NotesTab
        | PeopleTab

    /// A note a search of words found
    type FoundNote = {
        Note: FeedEvent
        /// What it says, as `sameText` reads it: notes that say the same are one result
        Says: string
    }

    /// Someone whose profile a search of words found
    type FoundPerson = {
        Author: AuthorId
        /// When the newest of their profiles found was published
        Date: DateTime
        /// What that profile says, as `sameText` reads it: people whose profiles say the same are
        /// one result
        Says: string
    }

    /// What a search of words found
    type Found = {
        /// What was searched for
        Text: string
        /// The relays asked
        Relays: string list
        /// Every note found, by the hex of its id: several relays may send it
        Notes: Map<string, FoundNote>
        /// Everyone whose profile was found, by the hex of their key
        People: Map<string, FoundPerson>
        /// Every relay answered, or the search took too long
        Ended: bool
    }

    type Model = {
        Query: string
        Status: Status
        /// What the last search of words found, until something else is searched for
        Found: Found option
        Tab: ResultsTab
    }

    type Msg =
        | UpdateQuery of string
        | Search
        /// A NIP-05 address names this public key
        | Nip05Resolved of string * AuthorId
        | SearchFailed of string
        /// What was found was opened in Home
        | Shown of string
        /// From the app: the search of words went to these relays
        | WordsSearched of text: string * relays: string list
        /// From the app: a note a relay found
        | NoteFound of FeedEvent
        /// From the app: someone whose profile a relay found, with the newest of their profiles
        /// the app has and when it was published
        | PersonFound of AuthorId * Nostra.Profile * publishedAt: DateTime
        /// From the app: every relay answered, or the search took too long
        | WordsSearchEnded
        | ShowTab of ResultsTab
        | OpenPerson of AuthorId
        /// "Choose your search relays": Settings > Relays
        | ChooseRelays

    type ExternalMsg =
        | NoOp
        /// Look for it, and open its page; or search for the words
        | Find of Target
        /// Someone found was clicked: their page is wanted, in Home
        | OpenAuthor of AuthorId
        /// Settings > Relays, where the account's search relays are
        | OpenRelaySettings

    let init () = {
        Query = ""
        Status = Idle
        Found = None
        Tab = NotesTab
    }

    // A NIP-19 code, alone or in a nostr: URI or a link (https://njump.me/nevent1...)
    let private codePattern =
        Regex(@"\b(?:npub|nprofile|note|nevent|naddr|nsec|nrelay)1[023456789acdefghjklmnpqrstuvwxyz]+\b",
              RegexOptions.IgnoreCase ||| RegexOptions.Compiled)

    let private hexKeyPattern = Regex(@"^[0-9a-fA-F]{64}$", RegexOptions.Compiled)

    /// Whether the text holds a secret key (nsec), which must never be searched for
    let containsSecretKey (text: string) =
        Regex.IsMatch(text, @"\bnsec1", RegexOptions.IgnoreCase)

    let private accepted =
        "Type words to find the notes and people that say them, or paste an npub, nprofile, note, nevent or naddr, a NIP-05 address (name@domain) or a hex public key."

    /// What the text names. A code is found anywhere in it, so a nostr: URI or a link to a web
    /// client works too. Text that is no code is words to search for.
    let parse (text: string) : Result<Target, string> =
        let text = text.Trim()
        let code = codePattern.Match text
        if code.Success then
            // Bech32 is either all lowercase or all uppercase, as in QR codes
            match Shareable.decode (code.Value.ToLowerInvariant()) with
            | Some (NPub author) -> Ok (Profile (author, []))
            | Some (NProfile (author, relays)) -> Ok (Profile (author, relays))
            | Some (ShareableEntity.Note eventId) -> Ok (Note (eventId, [], None))
            | Some (NEvent (eventId, relays, author, _)) -> Ok (Note (eventId, relays, author))
            | Some (NAddr (kind, author, identifier, relays)) -> Ok (Address (kind, author, identifier, relays))
            | Some (NSec _) -> Error "That is a secret key (nsec)."
            | Some (NRelay _) -> Error "An nrelay names a relay, not a profile or a note: add relays in Settings > Relays."
            | None -> Error $"{code.Value.Substring(0, min 12 code.Value.Length)}... is not a valid code: part of it may be missing."
        elif hexKeyPattern.IsMatch text then
            match AuthorId.parse text with
            | Ok author -> Ok (Profile (author, []))
            | Error _ -> Error "That hex text is not a public key."
        elif NostrService.isNip05Identifier text then
            Ok (Nip05 text)
        elif text = "" then
            Error accepted
        else
            Ok (Words text)

    /// What is being looked for, as the status says it
    let private describe = function
        | Profile _ -> "the profile"
        | Nip05 identifier -> identifier
        | Note _ -> "the note"
        | Address _ -> "the event"
        | Words text -> $"“{text}”"

    /// A text as it reads, for finding copies: spaces, line breaks and case aside. Bots post the
    /// same text again and again, as new notes or from new keys (64 of the 147 notes three relays
    /// found for "nostr client" were one bot's text, its spaces changed now and then).
    let sameText (text: string) =
        match text with
        | null -> ""
        | text -> Regex.Replace(text, @"\s+", " ").Trim().ToLowerInvariant()

    /// What a profile says, for finding copies: its names, about, picture and NIP-05 address.
    /// None when it says nothing: such people show their keys, and are no copies of each other.
    let profileSays (profile: Nostra.Profile) =
        let fields =
            [ profile.Name
              Nostra.Profile.displayName profile |> Option.defaultValue ""
              profile.About
              profile.Picture
              Nostra.Profile.nip05 profile |> Option.defaultValue "" ]
            |> List.map sameText
        if fields |> List.forall ((=) "") then None else Some (String.Join("\n", fields))

    /// Results that say the same are one, the newest of them; the newest first
    let private newestOfEach (says: 'a -> string) (dateOf: 'a -> DateTime) (results: 'a seq) =
        results
        |> Seq.groupBy says
        |> Seq.map (snd >> Seq.maxBy dateOf)
        |> Seq.sortByDescending dateOf
        |> List.ofSeq

    /// The notes the page shows: the newest first, and of those that say the same, the newest
    let notesShown (found: Found) =
        found.Notes.Values |> newestOfEach _.Says _.Note.CreatedAt |> List.map _.Note

    /// The people the page shows: the newest profiles first, and of those that say the same, the
    /// newest
    let peopleShown (found: Found) =
        found.People.Values |> newestOfEach _.Says _.Date |> List.map _.Author

    /// The notes shown that the account's mute list does not hide
    let private unmutedNotes (feed: Feed.Model) (found: Found) =
        notesShown found |> List.filter (Feed.isMuted feed >> not)

    /// The people shown that the account's mute list does not hide
    let private unmutedPeople (feed: Feed.Model) (found: Found) =
        peopleShown found |> List.filter (fun author -> not (Mutes.hidesAuthor author feed.Mutes))

    let update (msg: Msg) (model: Model) : Model * ExternalMsg =
        match msg with
        | UpdateQuery query ->
            { model with Query = query }, NoOp

        | Search ->
            let query = model.Query.Trim()
            if query = "" then
                model, NoOp
            elif containsSecretKey query then
                // Not kept in the box, where it could be shown or searched for later
                { model with
                    Query = ""
                    Found = None
                    Status = NotFound "That is a secret key (nsec): it was not searched for, and was cleared from the box. Paste it only where you mean to log in." },
                NoOp
            else
                match parse query with
                | Ok target -> { model with Status = Looking (describe target); Found = None }, Find target
                | Error reason -> { model with Status = NotFound reason; Found = None }, NoOp

        | Nip05Resolved (identifier, author) when model.Status = Looking identifier ->
            model, Find (Profile (author, []))
        | Nip05Resolved _ ->
            model, NoOp

        | SearchFailed reason ->
            { model with Status = NotFound reason }, NoOp

        | Shown what ->
            { model with Status = Opened what }, NoOp

        | WordsSearched (text, relays) ->
            { model with
                Status = Idle
                Tab = NotesTab
                Found = Some { Text = text; Relays = relays; Notes = Map.empty; People = Map.empty; Ended = false } },
            NoOp

        | NoteFound note ->
            match model.Found with
            | Some found ->
                let id = EventId.toHex note.Id
                // A note that says nothing (its files in its tags) is no copy of another
                let says = match sameText note.Content with "" -> id | text -> text
                let result : FoundNote = { Note = note; Says = says }
                { model with Found = Some { found with Notes = found.Notes |> Map.add id result } }, NoOp
            | None -> model, NoOp

        | PersonFound (author, profile, publishedAt) ->
            match model.Found with
            | Some found ->
                let key = AuthorId.toHex author
                match found.People |> Map.tryFind key with
                | Some known when known.Date >= publishedAt -> model, NoOp
                | _ ->
                    let person : FoundPerson = { Author = author; Date = publishedAt; Says = profileSays profile |> Option.defaultValue key }
                    { model with Found = Some { found with People = found.People |> Map.add key person } }, NoOp
            | None -> model, NoOp

        | WordsSearchEnded ->
            match model.Found with
            | Some found ->
                // Some relays send no note and the people only: those are what was found then
                let tab = if found.Notes.IsEmpty && not found.People.IsEmpty then PeopleTab else model.Tab
                { model with Found = Some { found with Ended = true }; Tab = tab }, NoOp
            | None -> model, NoOp

        | ShowTab tab -> { model with Tab = tab }, NoOp

        | OpenPerson author -> model, OpenAuthor author

        | ChooseRelays -> model, OpenRelaySettings

    // ---- View ----

    let private searchInputView (model: Model) (isConnected: bool) dispatch =
        DockPanel.create [
            DockPanel.dock Dock.Top
            DockPanel.margin Spacing.small
            DockPanel.children [
                Button.create (Attrs.primaryButton @ [
                    Button.dock Dock.Right
                    Button.margin (Spacing.horizontal 10.0)
                    Button.padding (Thickness(14.0, 6.0))
                    Button.content "Search"
                    Button.isEnabled (isConnected && model.Query.Trim().Length > 0)
                    Button.onClick (fun _ -> dispatch Search)
                ])
                TextBox.create [
                    TextBox.placeHolderText "Words, or an npub, nprofile, note, nevent, naddr, name@domain or hex public key"
                    TextBox.text model.Query
                    TextBox.onTextChanged (UpdateQuery >> dispatch)
                    TextBox.onKeyDown (fun e ->
                        if e.Key = Avalonia.Input.Key.Enter then
                            e.Handled <- true
                            dispatch Search)
                ]
            ]
        ]

    let private hostsOf (relays: string list) =
        String.Join(", ", relays |> List.map relayHost)

    /// What the line under the box says, and in which color
    let private statusOf (feed: Feed.Model) (model: Model) =
        match model.Found with
        | Some found ->
            let asked = hostsOf found.Relays
            let notes, people = (notesShown found).Length, (peopleShown found).Length
            let muted = notes - (unmutedNotes feed found).Length + people - (unmutedPeople feed found).Length
            // What relays sent again with a new id or key, which shows once
            let copies =
                match found.Notes.Count - notes + found.People.Count - people with
                | 0 -> ""
                | 1 -> " Notes and profiles that say the same as another show once: 1 repeat left out."
                | n -> $" Notes and profiles that say the same as another show once: {n} repeats left out."
            let mutedText =
                match muted with
                | 0 -> ""
                | 1 -> " 1 is hidden by your mute list."
                | n -> $" {n} are hidden by your mute list."
            let count = $"{(unmutedNotes feed found).Length} notes and {(unmutedPeople feed found).Length} people"
            if not found.Ended then
                $"Searching {asked} for “{found.Text}”… {count} so far.", Colors.connecting
            elif found.Notes.IsEmpty && found.People.IsEmpty then
                $"Nothing says “{found.Text}” on {asked}. A relay that does not support search (NIP-50) finds nothing.", Colors.muted
            else
                $"Found {count} on {asked}.{copies}{mutedText}", Colors.muted
        | None ->
            match model.Status with
            | Idle -> $"{accepted} A profile opens its page, and a note its thread.", Colors.muted
            | Looking what -> $"Looking for {what}...", Colors.connecting
            | NotFound reason -> reason, Colors.error
            | Opened what -> $"Opened {what}.", Colors.muted

    let private statusView (feed: Feed.Model) (model: Model) dispatch : IView =
        let text, color = statusOf feed model
        DockPanel.create [
            DockPanel.dock Dock.Top
            DockPanel.margin Spacing.small
            DockPanel.children [
                // Always there, shown or not: FuncUI matches children by position
                Button.create (Attrs.secondaryButton @ [
                    Button.dock Dock.Right
                    Button.verticalAlignment VerticalAlignment.Top
                    Button.margin (Thickness(10.0, 0.0, 0.0, 0.0))
                    Button.content "Search relays…"
                    ToolTip.tip "Settings > Relays: the relays Search looks on for words"
                    Button.isVisible model.Found.IsSome
                    Button.onClick (fun _ -> dispatch ChooseRelays)
                ])
                TextBlock.create (Attrs.wrappedText @ [
                    TextBlock.verticalAlignment VerticalAlignment.Center
                    TextBlock.foreground color
                    TextBlock.text text
                ])
            ]
        ]

    let private tabButton (current: ResultsTab) (tab: ResultsTab) (label: string) dispatch : IView =
        Button.create [
            Button.background (if current = tab then Colors.selectedBackground else Brushes.Transparent)
            Button.foreground (if current = tab then Colors.selectedText else Colors.normalText)
            Button.padding (Thickness(12.0, 5.0))
            Button.margin (Thickness(0.0, 0.0, 6.0, 0.0))
            Button.content label
            Button.onClick (fun _ -> dispatch (ShowTab tab))
        ]

    let private tabsView (feed: Feed.Model) (model: Model) (found: Found) dispatch : IView =
        StackPanel.create [
            StackPanel.dock Dock.Top
            StackPanel.orientation Orientation.Horizontal
            StackPanel.margin (Thickness(4.0, 6.0, 0.0, 10.0))
            StackPanel.children [
                tabButton model.Tab NotesTab $"Notes ({(unmutedNotes feed found).Length})" dispatch
                tabButton model.Tab PeopleTab $"People ({(unmutedPeople feed found).Length})" dispatch
            ]
        ]

    // The notes found, drawn with the feed's cards: the cached copy has every relay it came from
    let private notesView (store: DomainStore) (feed: Feed.Model) (found: Found) feedDispatch : IView =
        let cached (note: FeedEvent) = feed.EventCache |> Map.tryFind (EventId.toBytes note.Id) |> Option.defaultValue note
        let rows = unmutedNotes feed found |> List.map (cached >> Feed.feedRow store feed)
        VirtualList.create (fun (row: Feed.FeedRow) -> row.Key) Feed.sameRow (Feed.feedRowView feedDispatch) rows :> IView

    // The people found, drawn as the rows of a follow list, the newest first: the rows reverse it
    let private peopleView (store: DomainStore) (feed: Feed.Model) (found: Found) (followed: AuthorId -> bool) dispatch : IView =
        let follows = unmutedPeople feed found |> List.rev |> List.map (fun author -> ({ Author = author; Relay = None; Petname = None } : FollowList.Follow))
        EventLists.followRows follows (Feed.profileOf store feed) "" false followed (Feed.follows feed)
        |> EventLists.followRowsView (OpenPerson >> dispatch) ignore
        :> IView

    /// The page. `followed` says whether the account shown follows an author. The notes' cards
    /// send the feed's messages through `feedDispatch`: what they open is one of Home's pages.
    let view (store: DomainStore) (feed: Feed.Model) (followed: AuthorId -> bool) (model: Model) (isConnected: bool) (onBack: unit -> unit) feedDispatch dispatch =
        DockPanel.create [
            DockPanel.margin Spacing.medium
            DockPanel.children [
                headerWithBack "Search" onBack
                searchInputView model isConnected dispatch
                statusView feed model dispatch
                match model.Found with
                | Some found ->
                    tabsView feed model found dispatch
                    ScrollViewer.create [
                        ScrollViewer.verticalScrollBarVisibility ScrollBarVisibility.Auto
                        ScrollViewer.content (
                            match model.Tab with
                            | NotesTab -> notesView store feed found feedDispatch
                            | PeopleTab -> peopleView store feed found followed dispatch)
                    ]
                    // A new list for each search and tab, which starts at the top
                    |> View.withKey $"{found.Text}|{model.Tab}"
                | None -> ()
            ]
        ]
