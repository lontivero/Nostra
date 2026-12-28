namespace Nostra.Desktop

open Avalonia
open Avalonia.Controls
open Avalonia.Controls.Primitives
open Avalonia.FuncUI
open Avalonia.FuncUI.DSL
open Avalonia.FuncUI.Types
open Avalonia.Layout
open Avalonia.Media
open Nostra
open Nostra.Desktop.Store
open Styles

/// Event Info: the details of the event the feed's `EventInfo` holds, shown in place of the feed
/// or the page it was opened from until Back. A note is drawn as the feed draws it, another
/// event as what it says, except a list: Settings and its own page (ListPage.fs) show what it
/// says, and their Info opens this page for the event itself. Then cards of what can be copied:
/// its ids, its author, the relays it came from and the event itself.
module EventInfo =

    // The events a note card draws: Event Info shows the others' contents in words
    let private drawnAsNote (kind: Kind) =
        kind = Kind.Text || NostrService.isRepost kind || kind = Kind.Comment || kind = Kind.Highlight || kind = Kind.Article

    // A FeedEvent keeps its event as JSON only. Read once for each, as the view is drawn again and again.
    let private signedEvents = System.Runtime.CompilerServices.ConditionalWeakTable<string, Event option>()

    /// The event a FeedEvent holds as JSON, read once (pages read it each time they are drawn)
    let signedEvent (event: FeedEvent) =
        signedEvents.GetValue(event.RawJson, fun json ->
            Thoth.Json.Net.Decode.fromString Event.Decode.event json |> Result.toOption)

    /// The app an event was published with, as its "client" tag says (NIP-89): its name, and the
    /// address of the app's handler information (kind 31990) as an naddr, when the tag gives one.
    /// The author's app writes the tag, so it can say anything, or nothing.
    let private clientOf (event: FeedEvent) =
        // ["client", name, "31990:<pubkey>:<d>", relay]
        let handler (rest: string list) =
            match rest with
            | address :: hints ->
                match address.Split(':', 3) with
                | [| kind; pubkey; identifier |] ->
                    match System.Int32.TryParse kind, AuthorId.parse pubkey with
                    | (true, kind), Ok author ->
                        let relays = hints |> List.filter (System.String.IsNullOrWhiteSpace >> not) |> List.truncate 1
                        Some (Shareable.encodeNaddr (enum<Kind> kind, author, identifier, relays))
                    | _ -> None
                | _ -> None
            | [] -> None
        signedEvent event
        |> Option.bind (fun signed ->
            signed.Tags
            |> List.tryPick (function
                | Tag ("client", name :: rest) when not (System.String.IsNullOrWhiteSpace name) -> Some (name.Trim(), handler rest)
                | _ -> None))

    // A line of a card: what, in bold, then its value, which can be selected
    let private infoRow (label: string) (value: string) : IView =
        DockPanel.create [
            DockPanel.children [
                TextBlock.create [
                    TextBlock.dock Dock.Left
                    TextBlock.width 120.0
                    TextBlock.fontWeight FontWeight.SemiBold
                    TextBlock.textTrimming TextTrimming.CharacterEllipsis
                    TextBlock.text label
                    ToolTip.tip label
                ]
                SelectableTextBlock.create [
                    SelectableTextBlock.textWrapping TextWrapping.Wrap
                    SelectableTextBlock.text value
                ]
            ]
        ]

    /// What an event that is not a note nor a list says, in words: the fields of a profile, what a
    /// reaction or a zap is for, what a deletion deletes... An event of another kind says what it
    /// is only.
    let private relaysCount (relays: string list) =
        if relays.Length = 1 then "1 relay" else $"{relays.Length} relays"

    let private contentsCard (event: FeedEvent) : IView =
        let name = Feed.kindName event.Kind
        let signed = signedEvent event
        let tags = signed |> Option.map _.Tags |> Option.defaultValue []
        let tagValues key = tags |> List.choose (function Tag (k, value :: _) when k = key -> Some value | _ -> None)
        // The note a reaction or a zap is for: the last "e" tag (NIP-25)
        let noteOf () =
            tagValues "e" |> List.tryLast |> Option.bind (EventId.parse >> Result.toOption)
        let noteRows () =
            match noteOf () with
            | Some note -> [ Common.copyableField "For the note" (Shareable.encodeNote note) false ]
            | None -> []
        match event.Kind with
        | Kind.Metadata ->
            let fields =
                match Thoth.Json.Net.Decode.fromString Profile.Decode.profile event.Content with
                | Ok profile ->
                    [ "name", profile.Name; "about", profile.About; "picture", profile.Picture ]
                    @ (profile.Additional |> List.map (fun (key, value) -> key, value.ToString()))
                    |> List.filter (snd >> System.String.IsNullOrWhiteSpace >> not)
                | Error _ -> []
            Common.infoCard name []
                (if fields.IsEmpty then "Its content is not a profile the app can read: see its JSON below."
                 else "The fields of the profile, as its content writes them (NIP-01, NIP-24). A newer profile replaces it.")
                [ for key, value in fields -> infoRow key value ]
        | Kind.Reaction ->
            let reaction = match event.Content.Trim() with "" | "+" -> "👍 (a like)" | "-" -> "👎 (a dislike)" | content -> content
            Common.infoCard name [] "A reaction to a note (NIP-25): \"+\" is a like, \"-\" a dislike, and anything else an emoji."
                (infoRow "Reaction" reaction :: noteRows ())
        | Kind.ZapReceipt ->
            let zap = signed |> Option.bind NostrService.zapOf
            Common.infoCard name []
                "A zap receipt (NIP-57): the recipient's Lightning wallet service signs it once the invoice is paid. Who paid is the author of the zap request it carries."
                [ match zap with
                  | Some zap ->
                      infoRow "Amount" $"""{zap.Sats.ToString("N0")} sats"""
                      match zap.Sender with
                      | Some sender -> Common.copyableField "Paid by" (NostrService.formatAuthorId sender) false
                      | None -> ()
                      if not (System.String.IsNullOrWhiteSpace zap.Comment) then infoRow "Comment" zap.Comment
                  | None -> ()
                  yield! noteRows () ]
        | Kind.Delete ->
            let deleted = tagValues "e"
            Common.infoCard name [] $"Its author asks relays to delete events of theirs (NIP-09): {deleted.Length}." [
                for id in deleted -> infoRow "Event" id
            ]
        | Kind.DirectMessageRelays ->
            let relays = tagValues "relay"
            Common.infoCard name []
                $"The relays its author receives private messages on (NIP-17): others send them messages there and nowhere else. {relaysCount relays}."
                [ for relay in relays -> Common.copyableBox relay false ]
        | Kind.SearchRelays ->
            let relays = tagValues "relay"
            Common.infoCard name []
                $"The relays its author searches on (NIP-50): where their clients look for what notes and profiles say. {relaysCount relays}."
                [ for relay in relays -> Common.copyableBox relay false ]
        // Its public items only: the private ones are encrypted for its author alone
        | Kind.MuteList | Kind.Bookmarks ->
            let what =
                if event.Kind = Kind.MuteList then "What its author does not want to see (NIP-51): people, hashtags, words and threads."
                else "The notes and articles its author saved (NIP-51)."
            let items =
                if event.Kind = Kind.MuteList then MuteList.itemsOf tags |> List.length
                else tags |> List.filter (function Tag (("e" | "a"), _) -> true | _ -> false) |> List.length
            let privately =
                if System.String.IsNullOrWhiteSpace event.Content then "It holds no private items."
                else "It holds private items too, in its content, encrypted so that only its author can read them."
            Common.infoCard name [] $"{what} {items} public, in its tags: anyone can read them. {privately}" []
        | Kind.GiftWrap ->
            Common.infoCard name []
                "A sealed private message (NIP-59, NIP-17), signed by a key made for it alone: only the account it names can open it, and only that account can tell who wrote it." []
        | kind ->
            Common.infoCard name [] $"An event of kind {int kind}, which the app does not show otherwise. What it says is in its JSON below." []

    /// The page, for the feed's `EventInfo`. A list (`EventLists.isList`) has no card of what it
    /// says: the page it was opened from shows it as it reads, Settings or ListPage.fs.
    let view (store: DomainStore) (model: Feed.Model) dispatch : IView option =
        model.EventInfo
        |> Option.map (fun event ->
            let field label value = Common.copyableField label value false
            let kindText = Feed.kindName event.Kind
            let isNote = drawnAsNote event.Kind
            let createdAt = event.CreatedAt.ToString("yyyy-MM-dd HH:mm:ss 'UTC'")
            // With a few of the relays only, so it stays short enough to share and its QR code readable
            let nevent = Shareable.encodeNevent (event.Id, List.truncate 3 event.Relays, Some event.Author, Some event.Kind)
            // A replaceable or addressable event (NIP-01) is also named by its address: its kind, its
            // author and its "d" tag (empty for a replaceable one), whatever version is the newest
            let naddr =
                signedEvent event
                |> Option.bind Event.addressOf
                |> Option.bind Event.parseAddress
                |> Option.map (fun (kind, author, identifier) -> Shareable.encodeNaddr (kind, author, identifier, List.truncate 3 event.Relays))
            let row = lazy (Feed.feedRow store model event)

            let header =
                DockPanel.create [
                    DockPanel.dock Dock.Top
                    DockPanel.margin (Spacing.bottom 6.0)
                    DockPanel.children [
                        Button.create [
                            Button.dock Dock.Left
                            Button.content "← Back"
                            Button.margin (Thickness(0.0, 0.0, 12.0, 0.0))
                            Button.onClick (fun _ -> dispatch Feed.CloseEventInfo)
                        ]
                        TextBlock.create (Attrs.subheading @ [
                            TextBlock.verticalAlignment VerticalAlignment.Center
                            TextBlock.text "Event Info"
                        ])
                    ]
                ]

            let client = clientOf event

            // Under the note, in place of its buttons
            let summary =
                let via = client |> Option.map (fun (name, _) -> $"  ·  via {name}") |> Option.defaultValue ""
                TextBlock.create (Attrs.tinyText @ [
                    TextBlock.margin (Spacing.top 4.0)
                    TextBlock.text $"Kind {int event.Kind} ({kindText})  ·  {createdAt}{via}"
                ])

            let ids =
                let names =
                    if event.Relays.IsEmpty then "its author and its kind"
                    else "its author, its kind and up to 3 of the relays it was seen on"
                let clientText =
                    match client with
                    | Some _ -> " The client is the app it was published with, as the app wrote in it (NIP-89)."
                    | None -> " It does not say what app it was published with."
                let workText =
                    match event.ProofOfWork with
                    | Some _ -> " Its proof of work (NIP-13) is how many zero bits its id starts with."
                    | None -> ""
                let pointers =
                    match naddr with
                    | Some _ ->
                        $"Its id; its address (naddr), its kind, author and \"d\" tag, which name whichever version is the newest, as each replaces the one before; and a pointer to this version (nevent) that also names {names}."
                    | None -> $"Its id, and a pointer to it (nevent) that also names {names}."
                Common.infoCard (if isNote then "Note" else "Event") []
                    $"{pointers}{workText}{clientText}"
                    // The QR code is of what other apps open it by: its address when it has one
                    [ Common.withQrCode (naddr |> Option.defaultValue nevent) [
                          match naddr with
                          | Some naddr -> field "naddr (bech32)" naddr
                          | None -> ()
                          field "nevent (bech32)" nevent
                          if isNote then field "note (bech32)" (Shareable.encodeNote event.Id)
                          field "Hex" (EventId.toHex event.Id)
                          Common.sideBySide
                              (field $"Kind ({kindText})" (string (int event.Kind)))
                              (field "Created at" createdAt)
                          // Only for an event with a "nonce" tag: without one it claims no work
                          match event.ProofOfWork with
                          | Some bits -> field "Proof of work (bits)" (string bits)
                          | None -> ()
                      ]
                      match client with
                      | Some (name, handler) ->
                          field "Client" name
                          // The app's own event (kind 31990): what it is, and the kinds it shows
                          match handler with
                          | Some naddr -> field "Client's handler information (naddr)" naddr
                          | None -> ()
                      | None -> () ]

            let author =
                let name =
                    Feed.profileOf store model event.Author
                    |> Option.bind (fun p -> p.DisplayName |> Option.orElse p.Name)
                    |> Option.orElse event.AuthorName
                Common.infoCard "Author"
                    [ Button.create [
                          Button.content "View author"
                          Button.onClick (fun _ -> dispatch (Feed.ViewAuthor event.Author))
                      ] ]
                    (match name with
                     | Some name -> $"The public key of {name}, who signed it."
                     | None -> "The public key of who signed it.")
                    [ field "npub (bech32)" (NostrService.formatAuthorId event.Author)
                      field "Hex" (AuthorId.toHex event.Author) ]

            let relays =
                Common.infoCard $"Seen on relays ({event.Relays.Length})" []
                    (if event.Relays.IsEmpty then
                        "No relay has sent it yet: it was loaded from this computer. The relays are being asked for it."
                     else
                        "The relays that sent it. They are asked for it again while this page is open, so more can show up. A click on one shows its page.")
                    [ for relay in event.Relays do
                          Common.relayRow relay (DomainStore.relayDocument relay store) (fun () -> dispatch (Feed.ViewRelay relay)) [ Common.copyButton relay ] ]

            let raw =
                // A repost's FeedEvent holds a link to the note it reposts in place of its content
                let content = signedEvent event |> Option.map _.Content |> Option.defaultValue event.Content
                let what = if isNote then "note" else kindText.ToLowerInvariant()
                Common.infoCard "Signed event" []
                    (if content = "" then $"The {what} as its author signed it: the whole event in JSON (NIP-01). Its content is empty."
                     else $"The {what} as its author signed it: its content, and the whole event in JSON (NIP-01).")
                    [ if content <> "" then field "Content" content
                      field "JSON" event.RawJson ]

            let page =
                ScrollViewer.create [
                    ScrollViewer.verticalScrollBarVisibility ScrollBarVisibility.Auto
                    ScrollViewer.content (
                        StackPanel.create [
                            StackPanel.orientation Orientation.Vertical
                            StackPanel.spacing 12.0
                            // Room for the scroll bar
                            StackPanel.margin (Thickness(0.0, 0.0, 16.0, 12.0))
                            // "Open with" opens the event with Settings > Content's applications,
                            // from anywhere on the page that has no menu of its own
                            StackPanel.background Brushes.Transparent
                            StackPanel.contextMenu (Feed.openWithMenu model.Applications (NostrService.codeOf event))
                            StackPanel.children [
                                if isNote then
                                    Feed.noteCard dispatch row.Value 0 row.Value.Author (Some summary) event
                                elif not (EventLists.isList event.Kind) then
                                    contentsCard event
                                ids
                                author
                                relays
                                raw
                            ]
                        ]
                    )
                ]
                // A new page for each note, which starts at the top
                |> View.withKey (EventId.toHex event.Id)

            DockPanel.create [
                DockPanel.children [ header; page ]
            ]
            :> IView)
