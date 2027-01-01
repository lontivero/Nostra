namespace Nostra.Desktop

open System
open Avalonia
open Avalonia.Controls
open Avalonia.FuncUI.DSL
open Avalonia.FuncUI.Types
open Avalonia.Layout
open Avalonia.Media
open Nostra
open Nostra.Desktop.Store
open Styles

/// What a subscription asks of a relay, in words, and what the relay did with it: drawn the same
/// on a relay's page and in the relay traffic panel
module SubscriptionViews =

    /// A line of a card: what, in bold, then its value
    let row (label: string) (value: IView) : IView =
        DockPanel.create [
            DockPanel.children [
                TextBlock.create [
                    TextBlock.dock Dock.Left
                    TextBlock.fontWeight FontWeight.SemiBold
                    TextBlock.margin (Thickness(0.0, 0.0, 10.0, 0.0))
                    TextBlock.text $"{label}:"
                ]
                value
            ]
        ]

    /// An account by its name, or the start of its npub
    let authorName (store: DomainStore) (author: AuthorId) =
        DomainStore.getCachedProfile author store
        |> Option.bind (fun cached -> Domain.Profile.displayName cached.Profile)
        |> Option.defaultWith (fun () -> (NostrService.formatAuthorId author)[..15] + "…")

    let countOf (count: int) (one: string) (many: string) =
        if count = 1 then $"1 {one}" else $"{count:N0} {many}"

    // A few named, or how many
    let fewOrCount (names: string list) (one: string) (many: string) =
        if names.Length <= 3 then String.concat ", " names else countOf names.Length one many

    // What a filter asks for, a row for each of its fields
    let filterRows (store: DomainStore) (filter: Client.SubscriptionFilter) : IView list =
        let text (value: string) : IView = TextBlock.create (Attrs.wrappedText @ [ TextBlock.text value ])
        let accounts (keys: AuthorId list) = fewOrCount (keys |> List.map (authorName store)) "account" "accounts"
        let date (at: DateTime) = DateTime.SpecifyKind(at, DateTimeKind.Utc).ToLocalTime().ToString "MMM d, yyyy, HH:mm:ss"
        let rows = [
            match filter.Search with Some words -> row "Search" (text $"\"{words}\" (NIP-50)") | None -> ()
            if not filter.Ids.IsEmpty then row "Ids" (text (countOf filter.Ids.Length "event" "events"))
            if not filter.Kinds.IsEmpty then
                row "Kinds" (text (filter.Kinds |> List.map (fun kind -> $"{int kind} ({NoteContent.kindName kind})") |> String.concat ", "))
            if not filter.Authors.IsEmpty then row "Authors" (text (accounts filter.Authors))
            if not filter.PubKeys.IsEmpty then row "Tagging (#p)" (text (accounts filter.PubKeys))
            if not filter.Events.IsEmpty then row "Tagging (#e)" (text (countOf filter.Events.Length "event" "events"))
            for Tag (name, values) in filter.Tags do
                let short = values.Length <= 3 && values |> List.forall (fun value -> value.Length <= 32)
                row $"#{name}" (text (if short then String.concat ", " values else countOf values.Length "value" "values"))
            match filter.Since with Some since -> row "Since" (text (date since)) | None -> ()
            match filter.Until with Some until -> row "Until" (text (date until)) | None -> ()
            match filter.Limit with Some limit -> row "Limit" (text (countOf limit "event" "events")) | None -> ()
        ]
        if rows.IsEmpty then [ text "Every event" ] else rows

    let progressBadge (progress: Nostra.Ndk.State.SubscriptionProgress) : IView =
        let label, color, tip =
            match progress with
            | Nostra.Ndk.State.Sending ->
                "Sending", Colors.link, "The relay is sending the events it holds: it has not said it sent them all (EOSE)"
            | Nostra.Ndk.State.Live ->
                "Live", Colors.success, "The relay sent the events it held (EOSE), and sends the new ones as they come"
            | Nostra.Ndk.State.AwaitingAuthentication ->
                "Logging in", Colors.link, "The relay wants the app to log in (NIP-42) first: the subscription is sent again once it has"
            | Nostra.Ndk.State.Closed _ ->
                "Closed", Colors.warning, "The relay ended the subscription (CLOSED)"
        Border.create [
            Border.dock Dock.Left
            Border.width 64.0
            Border.margin (Thickness(0.0, 0.0, 10.0, 0.0))
            Border.padding (Thickness(0.0, 1.0))
            Border.verticalAlignment VerticalAlignment.Top
            Border.cornerRadius Radius.small
            Border.borderBrush color
            Border.borderThickness 1.0
            ToolTip.tip tip
            Border.child (
                TextBlock.create [
                    TextBlock.horizontalAlignment HorizontalAlignment.Center
                    TextBlock.fontSize FontSizes.tiny
                    TextBlock.foreground color
                    TextBlock.text label
                ])
        ]

    // Whom a subscription is for, and why the relay gets it
    let ownerText (store: DomainStore) (subscription: Nostra.Ndk.State.RelaySubscription) =
        match subscription.Subscription.Owner with
        | Nostra.Ndk.RelayPool.NamedRelaysOnly -> "For this relay alone"
        | owner ->
            let forWhom =
                match owner with
                | Nostra.Ndk.RelayPool.Account account -> $"For {authorName store account}"
                | _ -> "For the app"
            // The outbox model sends a relay only its part of the filters
            let routed = not (obj.ReferenceEquals (subscription.Filters, subscription.Subscription.Filters))
            if not subscription.Named then forWhom
            elif routed then $"{forWhom}, sent here as a relay the authors it asks about use (NIP-65)"
            else $"{forWhom}, sent here as a relay it names"


    /// A subscription's request (REQ), or another message to a relay, as JSON, with a copy button.
    /// A follow list's authors make a long request: it scrolls.
    let jsonBox (json: string) : IView =
        DockPanel.create [
            DockPanel.children [
                Border.create [
                    Border.dock Dock.Right
                    Border.margin (Thickness(6.0, 0.0, 0.0, 0.0))
                    Border.verticalAlignment VerticalAlignment.Top
                    Border.child (Common.copyButton json)
                ]
                TextBox.create [
                    TextBox.text json
                    TextBox.isReadOnly true
                    TextBox.maxHeight 220.0
                    TextBox.fontFamily Common.monospace
                    TextBox.fontSize FontSizes.small
                    TextBox.textWrapping TextWrapping.Wrap
                ]
            ]
        ]
