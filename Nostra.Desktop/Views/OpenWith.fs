namespace Nostra.Desktop

open System.Diagnostics
open Avalonia.Controls
open Avalonia.FuncUI
open Avalonia.FuncUI.DSL
open Nostra
open Nostra.Desktop.Infrastructure

/// Opening in the browser, and in the applications of App settings > Content, what a note or
/// a page names (see Open with)
module OpenWith =
    let openUrlInBrowser (url: string) =
        try
            let psi = ProcessStartInfo(url, UseShellExecute = true)
            Process.Start(psi) |> ignore
        with _ -> ()

    /// "Open with", and under it Settings > Content's applications: each opens in the browser
    /// what `code` (NIP-19) names, its URI followed by the code. Without applications, it says
    /// where to add them.
    let openWithItem (apps: ExternalApp list) (code: string) : Types.IView =
        MenuItem.create [
            MenuItem.header "Open with"
            MenuItem.viewItems [
                match apps with
                | [] ->
                    yield MenuItem.create [
                        MenuItem.header "No applications yet: add them in App settings > Content"
                        MenuItem.isEnabled false
                    ]
                | apps ->
                    for app in apps do
                        let url = ExternalApp.urlFor code app
                        yield MenuItem.create [
                            MenuItem.header app.Name
                            ToolTip.tip url
                            // An item keeps its first handler, and may show another application or event later
                            MenuItem.onClick ((fun _ -> openUrlInBrowser url), SubPatchOptions.OnChangeOf url)
                        ]
            ]
        ]

    /// A menu with "Open with" alone, for what has no other menu: an author's page, a list's...
    let openWithMenu (apps: ExternalApp list) (code: string) : Types.IView<ContextMenu> =
        ContextMenu.create [ ContextMenu.viewItems [ openWithItem apps code ] ]

    /// The menu of what opens a page: "Open here" and "Open right" (`Common.openingItems`), then
    /// "Open with" for the event `code` names
    let openingMenu (key: string) (opens: Opening -> unit) (apps: ExternalApp list) (code: string) : Types.IView<ContextMenu> =
        ContextMenu.create [
            ContextMenu.viewItems [ yield! Common.openingItems key opens; Separator.create []; openWithItem apps code ] ]
