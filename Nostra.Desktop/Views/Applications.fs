namespace Nostra.Desktop

open Avalonia
open Avalonia.Controls
open Avalonia.FuncUI
open Avalonia.FuncUI.DSL
open Avalonia.FuncUI.Types
open Avalonia.Layout
open Avalonia.Media
open Nostra.Desktop.Common
open Styles

/// The applications events open with (Settings > Content): a name, and a URI the event's NIP-19
/// code goes after, so ("njump.me", "https://njump.me/") opens https://njump.me/nevent1... Every
/// event's menu lists them under "Open with" (`Feed.openWithItem`). App saves them in config.json
/// (`AppConfig.saveApplications`): a change shows once saved.
module Applications =

    type Model = {
        /// The applications, as config.json has them
        Apps: ExternalApp list
        NameInput: string
        UriInput: string
        /// Why what was typed was not added, or why the list could not be saved
        Problem: string option
    }

    type Msg =
        | UpdateName of string
        | UpdateUri of string
        | Add
        | Remove of name: string
        /// From the app: config.json has these applications now
        | Saved of ExternalApp list
        /// From the app: config.json could not be written
        | NotSaved of reason: string

    type ExternalMsg =
        | NoOp
        /// App saves the applications in config.json, and answers `Saved` or `NotSaved`
        | Save of ExternalApp list

    let init (apps: ExternalApp list) = {
        Apps = apps
        NameInput = ""
        UriInput = ""
        Problem = None
    }

    let update (msg: Msg) (model: Model) : Model * ExternalMsg =
        match msg with
        | UpdateName text -> { model with NameInput = text; Problem = None }, NoOp
        | UpdateUri text -> { model with UriInput = text; Problem = None }, NoOp
        | Add ->
            match ExternalApp.parse model.NameInput model.UriInput model.Apps with
            | Ok app -> model, Save (model.Apps @ [ app ])
            | Error problem -> { model with Problem = Some problem }, NoOp
        | Remove name ->
            model, Save (model.Apps |> List.filter (fun app -> app.Name <> name))
        | Saved apps ->
            // What was typed was added: the boxes are for the next one
            let added = apps |> List.exists (fun app -> app.Name = model.NameInput.Trim() && app.Uri = model.UriInput.Trim())
            { model with
                Apps = apps
                NameInput = if added then "" else model.NameInput
                UriInput = if added then "" else model.UriInput
                Problem = None },
            NoOp
        | NotSaved reason ->
            { model with Problem = Some $"The applications could not be saved in config.json: {reason}" }, NoOp

    // ---- View ----

    // A line of text, hidden when there is none. Every child is always there: FuncUI matches
    // children by position, and a shift would make a new text box, which loses the focus.
    let private note (color: IBrush) (text: string option) : IView =
        // Not Attrs.caption, which has a foreground: of two, a patch keeps the first
        TextBlock.create (Attrs.wrappedText @ [
            TextBlock.fontSize FontSizes.small
            TextBlock.foreground color
            TextBlock.text (text |> Option.defaultValue "")
            TextBlock.isVisible text.IsSome
        ])

    let private appRow (app: ExternalApp) dispatch : IView =
        Border.create [
            Border.background Colors.inputBackground
            Border.cornerRadius Radius.medium
            Border.padding (Thickness(10.0, 6.0))
            Border.child (
                DockPanel.create [
                    DockPanel.children [
                        Button.create [
                            Button.dock Dock.Right
                            Button.verticalAlignment VerticalAlignment.Center
                            Button.content "✕"
                            ToolTip.tip $"Remove {app.Name}"
                            // Rows shift when one is removed: a button keeps its first handler
                            Button.onClick ((fun _ -> dispatch (Remove app.Name)), SubPatchOptions.OnChangeOf app.Name)
                        ]
                        StackPanel.create [
                            StackPanel.verticalAlignment VerticalAlignment.Center
                            StackPanel.children [
                                TextBlock.create [
                                    TextBlock.fontWeight FontWeight.SemiBold
                                    TextBlock.text app.Name
                                ]
                                TextBlock.create [
                                    TextBlock.fontSize FontSizes.small
                                    TextBlock.foreground Colors.muted
                                    TextBlock.textTrimming TextTrimming.CharacterEllipsis
                                    TextBlock.text app.Uri
                                ]
                            ]
                        ]
                    ]
                ]
            )
        ]

    /// The card of Settings > Content: what the applications are for, the boxes to add one, and
    /// the applications, in the order "Open with" lists them
    let view (model: Model) dispatch : IView =
        let canAdd = model.NameInput.Trim() <> "" && model.UriInput.Trim() <> ""
        let add () = if canAdd then dispatch Add
        let onEnter (e: Avalonia.Input.KeyEventArgs) =
            if e.Key = Avalonia.Input.Key.Enter then
                e.Handled <- true
                add ()
        infoCard "Applications" []
            ("Web apps to open events in. Every event's menu lists them under \"Open with\": a click opens "
             + "in the browser the application's URI followed by the event's code (NIP-19): the npub of a "
             + "profile, the naddr of a list or an article, the nevent of anything else. For "
             + "https://njump.me/, a note opens as https://njump.me/nevent1…")
            [
                // Right under the description: the texts after it, shown or not, cannot move it
                Grid.create [
                    Grid.columnDefinitions "160, 10, *, 10, Auto"
                    Grid.children [
                        TextBox.create [
                            Grid.column 0
                            TextBox.placeHolderText "Name"
                            TextBox.text model.NameInput
                            TextBox.onTextChanged (UpdateName >> dispatch)
                            TextBox.onKeyDown onEnter
                        ]
                        TextBox.create [
                            Grid.column 2
                            TextBox.placeHolderText "URI the code goes after: https://app.example.com/"
                            TextBox.text model.UriInput
                            TextBox.onTextChanged (UpdateUri >> dispatch)
                            TextBox.onKeyDown onEnter
                        ]
                        Button.create [
                            Grid.column 4
                            Button.content "Add"
                            Button.isEnabled canAdd
                            Button.onClick (fun _ -> add ())
                        ]
                    ]
                ]
                note Colors.error model.Problem
                note Colors.muted (
                    match model.UriInput.Trim() with
                    | "" -> None
                    | uri -> Some $"A note will open as {uri}nevent1…")
                note Colors.muted (if model.Apps.IsEmpty then Some "No applications yet." else None)
                StackPanel.create [
                    StackPanel.spacing 6.0
                    StackPanel.children [ for app in model.Apps -> appRow app dispatch ]
                ]
            ]
