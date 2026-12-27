namespace Nostra.Desktop

open Avalonia
open Avalonia.Controls.ApplicationLifetimes
open Avalonia.Themes.Fluent

type NostraApp() =
    inherit Application()

    override this.Initialize() =
        // macOS names the app's menu after it ("Quit Nostra")
        this.Name <- "Nostra"
        this.Styles.Add(FluentTheme())
        this.RequestedThemeVariant <- Styling.ThemeVariant.Dark

    override this.OnFrameworkInitializationCompleted() =
        // Pictures are shown at most a few hundred pixels wide: 1024 leaves room for 2x screens
        AsyncImageLoader.ImageLoader.AsyncImageLoader <- new ScaledImageLoader(1024, PictureCache.defaultFolder)
        match this.ApplicationLifetime with
        | :? IClassicDesktopStyleApplicationLifetime as desktop ->
            desktop.MainWindow <- MainWindow()
        | _ -> ()
        base.OnFrameworkInitializationCompleted()

module Program =

    [<EntryPoint>]
    let main args =
        AppBuilder
            .Configure<NostraApp>()
            .UsePlatformDetect()
            // The window's class on X11 is the desktop file's name (nostra.desktop, see
            // Packaging/), so that docks show its icon and name for the window
            .With(X11PlatformOptions(WmClass = "nostra"))
            .UseSkia()
            .StartWithClassicDesktopLifetime(args)