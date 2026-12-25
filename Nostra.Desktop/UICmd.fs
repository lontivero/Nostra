namespace Nostra.Desktop

module UICmd =
    open Avalonia.Threading
    open global.Elmish

    /// Wraps dispatch to ensure it runs on the UI thread
    let private uiDispatch dispatch msg =
        if Dispatcher.UIThread.CheckAccess() then
            dispatch msg
        else
            Dispatcher.UIThread.Post(fun () -> dispatch msg)

    /// Cmd.OfAsync.either that dispatches on the UI thread
    let ofAsyncEither (task: 'a -> Async<'b>) (arg: 'a) (ofSuccess: 'b -> 'msg) (ofError: exn -> 'msg) : Cmd<'msg> =
        [ fun dispatch ->
            async {
                try
                    let! result = task arg
                    uiDispatch dispatch (ofSuccess result)
                with ex ->
                    uiDispatch dispatch (ofError ex)
            } |> Async.StartImmediate ]

    /// FuncUI's `Program.withHost`, drawing the view once for a run of messages instead of after
    /// each one. Elmish hands every model to the view as soon as a message is processed, and a
    /// burst of messages (what is stored, shown at startup; events from relays, each posted to the
    /// UI thread on its own) drew the whole view hundreds of times. The first model is drawn at
    /// once; then the newest model is drawn by a job posted at Background priority, which runs
    /// after the messages waiting on the UI thread (posted at Default) and after input.
    let withBatchedHost (host: Avalonia.FuncUI.Hosts.IViewHost) (program: Program<'arg, 'model, 'msg, #Avalonia.FuncUI.Types.IView>) =
        let view = Program.view program
        // The model drawn last, and the one waiting to be drawn with its dispatch
        let drawn : 'model option ref = ref None
        let waiting : ('model * Dispatch<'msg>) option ref = ref None
        let draw (model: 'model) dispatch =
            // As in withHost: a model already drawn is not drawn again
            match drawn.Value with
            | Some last when obj.Equals(last, model) -> ()
            | _ ->
                drawn.Value <- Some model
                host.Update (Some (view model dispatch :> Avalonia.FuncUI.Types.IView))
        let drawWaiting () =
            match waiting.Value with
            | Some (model, dispatch) ->
                waiting.Value <- None
                draw model dispatch
            | None -> ()
        // Elmish calls it on the UI thread, where every message is processed
        let setState (model: 'model) (dispatch: Dispatch<'msg>) =
            if drawn.Value.IsNone then
                draw model dispatch
            else
                if waiting.Value.IsNone then
                    Dispatcher.UIThread.Post((fun () -> drawWaiting ()), DispatcherPriority.Background)
                waiting.Value <- Some (model, dispatch)
        program |> Program.withSetState setState

    /// Cmd.OfAsync.perform that dispatches on the UI thread
    let ofAsyncPerform (task: 'a -> Async<'b>) (arg: 'a) (ofSuccess: 'b -> 'msg) : Cmd<'msg> =
        [ fun dispatch ->
            async {
                try
                    let! result = task arg
                    uiDispatch dispatch (ofSuccess result)
                with _ -> ()
            } |> Async.StartImmediate ]


