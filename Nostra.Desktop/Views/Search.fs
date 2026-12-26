namespace Nostra.Desktop

open System
open System.Text.RegularExpressions
open Avalonia
open Avalonia.Controls
open Avalonia.FuncUI.DSL
open Avalonia.FuncUI.Types
open Avalonia.Layout
open Avalonia.Media
open Nostra
open Nostra.Desktop.Common
open Styles

/// Finds what a pasted code names: a profile (npub, nprofile, hex public key or NIP-05 address)
/// or a note (note, nevent, naddr). App looks for it and opens its page in Home: the author's
/// page, or the note's thread.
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

    type Status =
        | Idle
        /// What is being looked for
        | Looking of string
        | NotFound of string
        /// What was found, and opened in Home
        | Opened of string

    type Model = {
        Query: string
        Status: Status
    }

    type Msg =
        | UpdateQuery of string
        | Search
        /// A NIP-05 address names this public key
        | Nip05Resolved of string * AuthorId
        | SearchFailed of string
        /// What was found was opened in Home
        | Shown of string

    type ExternalMsg =
        | NoOp
        /// Look for it, and open its page
        | Find of Target

    let init () = {
        Query = ""
        Status = Idle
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
        "Paste an npub, nprofile, note, nevent or naddr, a NIP-05 address (name@domain) or a hex public key."

    /// What the text names. A code is found anywhere in it, so a nostr: URI or a link to a web
    /// client works too.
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
        else
            Error accepted

    /// What is being looked for, as the status says it
    let private describe = function
        | Profile _ -> "the profile"
        | Nip05 identifier -> identifier
        | Note _ -> "the note"
        | Address _ -> "the event"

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
                    Status = NotFound "That is a secret key (nsec): it was not searched for, and was cleared from the box. Paste it only where you mean to log in." },
                NoOp
            else
                match parse query with
                | Ok target -> { model with Status = Looking (describe target) }, Find target
                | Error reason -> { model with Status = NotFound reason }, NoOp

        | Nip05Resolved (identifier, author) when model.Status = Looking identifier ->
            model, Find (Profile (author, []))
        | Nip05Resolved _ ->
            model, NoOp

        | SearchFailed reason ->
            { model with Status = NotFound reason }, NoOp

        | Shown what ->
            { model with Status = Opened what }, NoOp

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
                    TextBox.placeHolderText "npub, nprofile, note, nevent, naddr, name@domain or hex public key"
                    TextBox.fontFamily monospace
                    TextBox.text model.Query
                    TextBox.onTextChanged (UpdateQuery >> dispatch)
                    TextBox.onKeyDown (fun e ->
                        if e.Key = Avalonia.Input.Key.Enter then
                            e.Handled <- true
                            dispatch Search)
                ]
            ]
        ]

    let private statusView (model: Model) =
        let text, color =
            match model.Status with
            | Idle -> $"{accepted} A profile opens its page, and a note its thread.", Colors.muted
            | Looking what -> $"Looking for {what}...", Colors.connecting
            | NotFound reason -> reason, Colors.error
            | Opened what -> $"Opened {what}.", Colors.muted
        TextBlock.create (Attrs.wrappedText @ [
            TextBlock.margin Spacing.small
            TextBlock.foreground color
            TextBlock.text text
        ])

    let view (model: Model) (isConnected: bool) (onBack: unit -> unit) dispatch =
        DockPanel.create [
            DockPanel.margin Spacing.medium
            DockPanel.children [
                headerWithBack "Search" onBack
                StackPanel.create [
                    StackPanel.dock Dock.Top
                    StackPanel.children [
                        searchInputView model isConnected dispatch
                        statusView model
                    ]
                ]
            ]
        ]
