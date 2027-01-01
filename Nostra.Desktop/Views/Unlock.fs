namespace Nostra.Desktop

open Avalonia
open Avalonia.Controls
open Avalonia.FuncUI.DSL
open Avalonia.FuncUI.Types
open Avalonia.Layout
open Nostra
open Styles

/// The prompt that unlocks the accounts whose secret keys are saved encrypted with a password
/// (NIP-49), above Home's columns. One password is tried on every locked account: the accounts
/// that share it open together. It shows at startup while an account is locked, until Later; a
/// locked account's 🔒 in the sidebar shows it again. Meanwhile a locked account reads, and its
/// actions are disabled with the reason (`Common.lockedKey`).
module Unlock =

    type Model = {
        // Whether it shows, while an account is locked
        Shown: bool
        // The password typed. Cleared as soon as it is submitted.
        Password: string
        // While App tries it on the locked accounts
        Trying: bool
        // What the last password opened, and what it did not, with why
        Outcome: string option
    }

    type Msg =
        | Show
        | Later
        | UpdatePassword of string
        | Submit
        // What the password opened (App's answer to `UnlockWith`): the names of the accounts it
        // unlocked, and of those it did not, with why
        | Tried of opened: string list * failed: (string * string) list

    type ExternalMsg =
        | NoOp
        // App tries the password on every locked account, off the UI thread, and answers `Tried`
        | UnlockWith of password: string

    /// Shown at startup when an account is locked
    let init (anyLocked: bool) =
        { Shown = anyLocked; Password = ""; Trying = false; Outcome = None }

    let update (msg: Msg) (model: Model) : Model * ExternalMsg =
        match msg with
        | Show -> { model with Shown = true }, NoOp
        | Later -> { model with Shown = false; Password = ""; Outcome = None }, NoOp
        | UpdatePassword text -> { model with Password = text }, NoOp
        | Submit when model.Trying || model.Password = "" -> model, NoOp
        | Submit -> { model with Password = ""; Trying = true; Outcome = None }, UnlockWith model.Password
        | Tried (_, []) -> { model with Shown = false; Trying = false; Outcome = None }, NoOp
        | Tried (opened, failed) ->
            let outcome =
                [ if not opened.IsEmpty then $"""Unlocked: {String.concat ", " opened}."""
                  for name, reason in failed do
                      $"{name}: {reason}" ]
                |> String.concat "\n"
            { model with Trying = false; Outcome = Some outcome }, NoOp

    /// The prompt, over the locked accounts (`locked`), hidden while none is or after Later.
    /// Always there: FuncUI matches controls by position.
    let view (locked: Account list) (model: Model) dispatch : IView =
        let names = locked |> List.map _.Name |> String.concat ", "
        Border.create [
            Border.isVisible (model.Shown && not locked.IsEmpty)
            Border.background Colors.popupBackground
            Border.borderBrush Colors.borderColor
            Border.borderThickness (Thickness(0.0, 0.0, 0.0, 1.0))
            Border.padding (Thickness(16.0, 10.0))
            Border.child (
                StackPanel.create [
                    StackPanel.spacing 6.0
                    StackPanel.children [
                        DockPanel.create [
                            DockPanel.children [
                                Button.create [
                                    Button.dock Dock.Right
                                    Button.margin (Thickness(8.0, 0.0, 0.0, 0.0))
                                    Button.content "Later"
                                    ToolTip.tip "Use them read only for now. The 🔒 beside a locked account in the sidebar shows this again."
                                    Button.onClick (fun _ -> dispatch Later)
                                ]
                                Button.create (Attrs.primaryButton @ [
                                    Button.dock Dock.Right
                                    Button.margin (Thickness(8.0, 0.0, 0.0, 0.0))
                                    Button.content (if model.Trying then "Unlocking…" else "Unlock")
                                    Button.isEnabled (model.Password <> "" && not model.Trying)
                                    ToolTip.tip "One password opens every locked account it was set for."
                                    Button.onClick (fun _ -> dispatch Submit)
                                ])
                                Border.create [
                                    Border.dock Dock.Right
                                    Border.width 220.0
                                    Border.margin (Thickness(12.0, 0.0, 0.0, 0.0))
                                    Border.verticalAlignment VerticalAlignment.Center
                                    Border.child (Common.passwordBox true "Password" model.Password (UpdatePassword >> dispatch) (fun () -> dispatch Submit))
                                ]
                                TextBlock.create (Attrs.wrappedText @ [
                                    TextBlock.verticalAlignment VerticalAlignment.Center
                                    TextBlock.text $"🔒 Locked: {names}. Type the password to publish."
                                ])
                            ]
                        ]
                        Common.note Colors.warning model.Outcome
                    ]
                ])
        ]
