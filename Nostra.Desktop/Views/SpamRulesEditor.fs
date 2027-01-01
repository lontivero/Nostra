namespace Nostra.Desktop

open Avalonia
open Avalonia.Controls
open Avalonia.FuncUI.DSL
open Avalonia.FuncUI.Types
open Avalonia.Layout
open Avalonia.Media
open Avalonia.VisualTree
open Nostra.Ndk
open Nostra.Desktop.Common
open Styles

/// Settings > Spam: the spam rules (spam-rules.cel, `SpamRulesFile`), written in CEL, edited in a
/// box and checked as they are typed. App writes them in the file and applies them (`SaveRules`),
/// or reads the file again (`ReloadRules`), and answers `Loaded`.
module SpamRulesEditor =

    type Model = {
        /// The file the rules are in
        Path: string
        /// The file's text, as last read or written
        Saved: string
        /// The text in the box
        Text: string
        /// What is wrong in `Text`, checked as it is typed
        Problems: SpamRules.Problem list
        /// The rules that judge what relays send
        Applied: SpamRulesFile.Applied
        /// Why the file could not be read or written
        Failure: string option
        /// The shipped rules' text, for "Restore defaults": None when it could not be read
        Defaults: string option
        /// Whether what conditions read, and can do, is shown beside the box
        ShowReference: bool
    }

    type Msg =
        | TextChanged of string
        | Save
        | Revert
        | Reload
        | RestoreDefaults
        | ToggleReference
        /// From the app: the file was read or written with this text, and what applies now
        | Loaded of text: string * SpamRules.Problem list * SpamRulesFile.Applied * failure: string option
        /// From the app: the file could not be written
        | NotSaved of reason: string

    type ExternalMsg =
        | NoOp
        /// App writes the text in the file and applies its rules, then answers `Loaded` or `NotSaved`
        | SaveRules of string
        /// App reads the file again and applies its rules, then answers `Loaded`
        | ReloadRules

    let private check (text: string) =
        match SpamRules.parse NdkClient.spamRuleLanguage text with
        | Ok _ -> []
        | Error problems -> problems

    /// The editor of the rules in `path`, as loaded, with the shipped rules' text
    let init (path: string) (defaults: string option) (loaded: SpamRulesFile.Loaded) = {
        Path = path
        Saved = loaded.Text
        Text = loaded.Text
        Problems = loaded.Problems
        Applied = loaded.Applied
        Failure = loaded.Failure
        Defaults = defaults
        ShowReference = false
    }

    let update (msg: Msg) (model: Model) : Model * ExternalMsg =
        match msg with
        | TextChanged text when text = model.Text -> model, NoOp
        | TextChanged text -> { model with Text = text; Problems = check text }, NoOp
        | Save when model.Problems.IsEmpty && model.Text <> model.Saved -> model, SaveRules model.Text
        | Save -> model, NoOp
        | Revert -> { model with Text = model.Saved; Problems = check model.Saved }, NoOp
        | Reload -> model, ReloadRules
        | RestoreDefaults ->
            match model.Defaults with
            | Some defaults -> { model with Text = defaults; Problems = check defaults }, NoOp
            | None -> model, NoOp
        | ToggleReference -> { model with ShowReference = not model.ShowReference }, NoOp
        | Loaded (text, problems, applied, failure) ->
            { model with Saved = text; Text = text; Problems = problems; Applied = applied; Failure = failure }, NoOp
        | NotSaved reason ->
            { model with Failure = Some $"The rules could not be written in {model.Path}: {reason}" }, NoOp

    // ---- View ----

    let private textBoxName = "spam-rules-text"

    let private plural (count: int) (one: string) (many: string) = if count = 1 then $"1 {one}" else $"{count} {many}"

    // What applies, and in what color
    let private status (model: Model) : string * IBrush =
        let typed = if model.Text <> model.Saved then " What is typed applies once saved." else ""
        match model.Applied with
        | SpamRulesFile.FileRules count ->
            let rules = plural count "rule applies" "rules apply"
            $"The file's {rules}.{typed}", Colors.muted
        | SpamRulesFile.ShippedRules count when model.Failure.IsSome ->
            $"The file could not be read: the app's default rules apply ({count}).", Colors.warning
        | SpamRulesFile.ShippedRules count ->
            $"The file has problems, and is not applied: the app's default rules apply ({count}) until they are fixed and saved.", Colors.warning
        | SpamRulesFile.NoRules ->
            "No rule applies, and every event is accepted: neither the file nor the app's default rules could be applied.", Colors.error

    // Puts the caret of the rules' box where a problem is, and the focus in the box
    let private goTo (problem: SpamRules.Problem) (from: Control) =
        match TopLevel.GetTopLevel from with
        | null -> ()
        | top ->
            top.GetVisualDescendants()
            |> Seq.tryPick (function :? TextBox as box when box.Name = textBoxName -> Some box | _ -> None)
            |> Option.iter (fun box ->
                let text = box.Text |> Option.ofObj |> Option.defaultValue ""
                // Where the problem's line starts: after its line - 1 line breaks
                let rec lineStart (line: int) (index: int) =
                    if line <= 1 then index
                    else
                        match text.IndexOf('\n', index) with
                        | -1 -> text.Length
                        | lineBreak -> lineStart (line - 1) (lineBreak + 1)
                let start = lineStart problem.Line 0
                box.CaretIndex <- min text.Length (start + max 0 (problem.Column - 1))
                box.Focus() |> ignore)

    let private problemRow (problem: SpamRules.Problem) : IView =
        Button.create [
            Button.background Brushes.Transparent
            Button.padding (Thickness(4.0, 2.0))
            Button.horizontalAlignment HorizontalAlignment.Left
            ToolTip.tip "Show it in the box"
            Button.content (
                TextBlock.create (Attrs.wrappedText @ [
                    TextBlock.fontSize FontSizes.small
                    TextBlock.foreground Colors.error
                    TextBlock.text (SpamRules.Problem.text problem)
                ])
            )
            // Rows shift as the problems change: the button keeps its first handler
            Button.onClick ((fun e -> match e.Source with :? Control as source -> goTo problem source | _ -> ()), SubPatchOptions.OnChangeOf problem)
        ]

    // A CEL type as rules write it
    let private typeName (celType: Cel.Types.CelType) =
        match string celType with
        | name when name.Contains "Timestamp" -> "timestamp"
        | name when name.Contains "Duration" -> "duration"
        | name -> name

    let private code (text: string) : IView =
        TextBlock.create [
            TextBlock.fontFamily monospace
            TextBlock.fontSize FontSizes.small
            TextBlock.textWrapping TextWrapping.Wrap
            TextBlock.text text
        ]

    let private explained (example: string) (meaning: string) : IView =
        StackPanel.create [
            StackPanel.spacing 2.0
            StackPanel.children [
                code example
                TextBlock.create (Attrs.tinyText @ Attrs.wrappedText @ [ TextBlock.text meaning ])
            ]
        ]

    // What conditions read and what they can do, beside the box
    let private reference : IView =
        let variables =
            SpamRules.variablesOf NdkClient.spamRuleLanguage
            |> List.map (fun variable -> explained $"{variable.Name}  ({typeName variable.Type})" variable.Description)
        let examples = [
            explained "event.kind in [1, 1111]" "One of these values: a note or a comment"
            explained "a && b    a || b    !a    a ? b : c" "And, or, not, and a choice"
            explained "event.content.contains(\"airdrop\")" "Also startsWith, endsWith, lowerAscii(), trim(), indexOf..."
            explained "event.content.matches(\"(?i)free (sats|btc)\")" "A regular expression"
            explained "event.hashtags.size() > 5" "How many: of a list, a text or a map; size(x) too"
            explained "sets.intersects(event.hashtags, [\"airdrop\", \"giveaway\"])" "Whether two lists share a value; sets.contains(a, b) whether a holds all of b"
            explained "event.tags.exists(t, t[0] == \"client\")" "Whether a tag is so; also all, exists_one, filter and map"
            explained "event.created_at > now + duration(\"15m\")" "Times and durations: \"90s\", \"15m\", \"24h\""
        ]
        Border.create (Attrs.card @ [
            Border.width 380.0
            Border.margin (Thickness(10.0, 0.0, 0.0, 0.0))
            Border.child (
                ScrollViewer.create [
                    ScrollViewer.content (
                        StackPanel.create [
                            StackPanel.spacing 8.0
                            StackPanel.margin (Thickness(0.0, 0.0, 12.0, 0.0))
                            StackPanel.children (
                                [ TextBlock.create (Attrs.subheading @ [ TextBlock.text "What conditions read" ]) :> IView ]
                                @ variables
                                @ [ TextBlock.create (Attrs.subheading @ [ TextBlock.margin (Spacing.top 8.0); TextBlock.text "What they can do" ]) ]
                                @ examples
                                @ [ Button.create [
                                        Button.margin (Spacing.top 4.0)
                                        Button.content "The language, whole (cel-spec)"
                                        ToolTip.tip "github.com/google/cel-spec, in the browser"
                                        Button.onClick (fun _ -> OpenWith.openUrlInBrowser "https://github.com/google/cel-spec/blob/master/doc/langdef.md")
                                    ] ])
                        ]
                    )
                ]
            )
        ])

    /// The tab: what the rules do, the file, what applies, the box and, under it, its problems
    /// and buttons; the reference beside the box when asked for
    let view (model: Model) dispatch : IView =
        let changed = model.Text <> model.Saved
        let statusText, statusColor = status model
        let saveBlocked =
            if model.Problems.IsEmpty then None
            else
                let problems = plural model.Problems.Length "problem" "problems"
                Some $"The rules have {problems}: they are saved once fixed"
        let defaultsBlocked =
            match model.Defaults with
            | None -> Some "The app's default rules could not be read"
            | Some _ -> None
        Grid.create [
            Grid.rowDefinitions "Auto,Auto,Auto,*,Auto,Auto"
            Grid.children [
                Border.create [
                    Grid.row 0
                    Border.child (
                        EventLists.settingsHeader "Spam rules" [
                            Button.create [
                                Button.content (if model.ShowReference then "Hide reference" else "Reference")
                                ToolTip.tip "What conditions read, and what they can do"
                                Button.onClick (fun _ -> dispatch ToggleReference)
                            ]
                        ])
                ]
                TextBlock.create (Attrs.caption @ Attrs.wrappedText @ [
                    Grid.row 1
                    TextBlock.margin (Thickness(0.0, 8.0, 0.0, 8.0))
                    TextBlock.text (
                        "Every event a relay sends is judged by these rules, in order, except the account's own and what "
                        + "the app asks for by id or by author (the feed, an author's page, a thread's note). A rule starts "
                        + "with what it does (accept, hide or drop), a reason in quotes, a colon, then its condition in CEL, "
                        + "the Common Expression Language, on the indented lines after it. The first rule whose condition "
                        + "holds decides; an event no rule decides is accepted. Lines starting with // are comments.")
                ])
                StackPanel.create [
                    Grid.row 2
                    StackPanel.spacing 6.0
                    StackPanel.margin (Spacing.bottom 8.0)
                    StackPanel.children [
                        copyableBox model.Path false
                        TextBlock.create (Attrs.wrappedText @ [
                            TextBlock.fontSize FontSizes.small
                            TextBlock.foreground statusColor
                            TextBlock.text statusText
                        ])
                    ]
                ]
                Grid.create [
                    Grid.row 3
                    Grid.columnDefinitions "*,Auto"
                    Grid.children [
                        TextBox.create [
                            Grid.column 0
                            TextBox.name textBoxName
                            TextBox.fontFamily monospace
                            TextBox.fontSize 13.0
                            TextBox.acceptsReturn true
                            TextBox.acceptsTab true
                            TextBox.textWrapping TextWrapping.NoWrap
                            TextBox.verticalContentAlignment VerticalAlignment.Top
                            TextBox.text model.Text
                            TextBox.onTextChanged (TextChanged >> dispatch)
                        ]
                        Border.create [
                            Grid.column 1
                            Border.isVisible model.ShowReference
                            Border.child reference
                        ]
                    ]
                ]
                ScrollViewer.create [
                    Grid.row 4
                    ScrollViewer.maxHeight 130.0
                    ScrollViewer.margin (Spacing.top 6.0)
                    ScrollViewer.isVisible (not model.Problems.IsEmpty)
                    ScrollViewer.content (
                        StackPanel.create [
                            StackPanel.children [ for problem in model.Problems -> problemRow problem ]
                        ]
                    )
                ]
                StackPanel.create [
                    Grid.row 5
                    StackPanel.spacing 6.0
                    StackPanel.margin (Spacing.top 8.0)
                    StackPanel.children [
                        // On more lines in a narrow column
                        WrapPanel.create [
                            WrapPanel.orientation Orientation.Horizontal
                            WrapPanel.itemSpacing 8.0
                            WrapPanel.lineSpacing 8.0
                            WrapPanel.children [
                                Button.create ([
                                    Button.content "Save"
                                    Button.onClick (fun _ -> dispatch Save)
                                ] @ Attrs.primaryButton @ blockedUntil saveBlocked changed "Write the rules in the file, and apply them")
                                Button.create ([
                                    Button.content "Revert"
                                    Button.onClick (fun _ -> dispatch Revert)
                                ] @ blockedUntil None changed "Put back the file's rules, leaving out what was typed since")
                                Button.create ([
                                    Button.content "Reload from file"
                                    Button.onClick (fun _ -> dispatch Reload)
                                ] @ blockedBy None "Read the file again, as changed elsewhere, and apply it. What was typed here and not saved is lost.")
                                Button.create ([
                                    Button.content "Restore defaults"
                                    Button.onClick (fun _ -> dispatch RestoreDefaults)
                                ] @ blockedUntil defaultsBlocked (model.Defaults <> Some model.Text) "Put the app's default rules in the box: Save applies them")
                            ]
                        ]
                        note Colors.error model.Failure
                    ]
                ]
            ]
        ]
