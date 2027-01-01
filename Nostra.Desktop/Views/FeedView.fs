namespace Nostra.Desktop

open Avalonia
open Avalonia.Controls
open Avalonia.Controls.Primitives
open Avalonia.FuncUI
open Avalonia.FuncUI.DSL
open Avalonia.Input
open Avalonia.Layout
open Nostra
open Nostra.Desktop.Infrastructure
open Nostra.Desktop.Store
open Styles

/// A feed's column: its notes as cards, and the banner of the new notes held above its top
module FeedView =
    open Feed
    open FeedRows
    open NoteCard

    // Below this offset the feed counts as being at the top
    let private topMargin = 4.0

    // Scrolls the feed to the top whenever `request` changes
    let private scrollToTopOn (request: int) : Types.IAttr<ScrollViewer> =
        Builder.AttrBuilder<ScrollViewer>.CreateProperty<int>(
            "Feed.scrollToTop",
            request,
            ValueNone,
            ValueSome (fun (scroller: ScrollViewer, _) -> scroller.ScrollToHome()),
            ValueNone,
            fun () -> 0)

    /// The notes a feed holds back while scrolled down that Show puts above the note at its top
    /// (`showHeldNotes`): those not older than it. Held notes are not all new: a relay that
    /// answers late sends its newest notes since the feed asked, mostly older than the top, and
    /// Counts brings the reposts of the notes coming on screen. Show puts those below the top,
    /// among the notes shown, where they are no new notes to scroll up to.
    let private newNotes (model: Model) (list: FeedList) =
        let held = list.HeldEvents |> List.filter (isMuted model >> not)
        match list.Events |> List.tryFind (isMuted model >> not) with
        | Some top -> held |> List.filter (fun note -> note.CreatedAt >= top.CreatedAt)
        | None -> held

    let private newNotesBanner (feedOf: AuthorId) (count: int) dispatch =
        Button.create (Attrs.primaryButton @ [
            Button.horizontalAlignment HorizontalAlignment.Center
            Button.verticalAlignment VerticalAlignment.Top
            Button.margin (Thickness(0.0, 8.0, 0.0, 0.0))
            Button.padding (Thickness(14.0, 6.0))
            Button.cornerRadius (CornerRadius 16.0)
            Button.content (if count = 1 then "↑ 1 new note" else $"↑ {count} new notes")
            Button.onClick ((fun _ -> dispatch (ShowNewNotes feedOf)), SubPatchOptions.OnChangeOf (AuthorId.toHex feedOf))
        ])

    /// The feed of `feedOf`: the notes of the authors it follows, newest first, its cards acting
    /// as the account the model acts as (`actingAs`), whose mute list hides some
    let view (store: DomainStore) (model: Model) (feedOf: AuthorId) dispatch =
        let list = feedList feedOf model |> Option.defaultWith (fun () -> FeedList.empty feedOf)
        let rows =
            list.Events |> List.filter (isMuted model >> not) |> List.map (feedRow store model)

        let feedContent =
            ScrollViewer.create [
                ScrollViewer.verticalScrollBarVisibility ScrollBarVisibility.Auto
                // Re-subscribed when IsAtTop changes, so it only reports a change
                ScrollViewer.onScrollChanged (
                    (fun args ->
                        match args.Source with
                        | :? ScrollViewer as scroller ->
                            let atTop = scroller.Offset.Y < topMargin
                            if atTop <> list.IsAtTop then dispatch (AtTopChanged (feedOf, atTop))
                        | _ -> ()),
                    SubPatchOptions.OnChangeOf (list.IsAtTop, AuthorId.toHex feedOf))
                scrollToTopOn list.ScrollToTopRequests
                ScrollViewer.content (VirtualList.create _.Key sameRow (feedRowView dispatch) rows)
            ]

        // The banner of new notes goes over the notes
        Panel.create [
            Panel.children [
                feedContent

                match newNotes model list with
                | [] -> ()
                | fresh -> newNotesBanner feedOf fresh.Length dispatch
            ]
        ]
