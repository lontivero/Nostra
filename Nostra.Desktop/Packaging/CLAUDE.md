# Packages of the desktop app (`Nostra.Desktop/Packaging/`)

Releases (their tags, `release-desktop.yml`) are described in `.github/CLAUDE.md`.

- The scripts make the packages into `dist/` (or `DIST`), from a self-contained `dotnet publish`
  (`common.sh`'s `publish`, with the tag's version as `Version`):
  - `package-linux.sh <version> [rid]`: a .deb and an AppImage.
  - `package-windows.sh <version> [rid]`: one .exe.
  - `package-macos.sh <version> <rid>`: a .dmg for osx-arm64 or osx-x64.
- The scripts run on Linux too. The Windows exe cross-builds with its icon. The macOS script stops
  at the .app: hdiutil and codesign are macOS's. On NixOS:
  - `dpkg-deb` comes from `nix build --inputs-from . nixpkgs#dpkg`.
  - The appimagetool the script downloads runs as it is.
  - The AppImage runs with `appimage-run`. Set `XDG_DATA_HOME` to a temp folder to keep the
    user's accounts out of it.
- Linux:
  - The app is in `/usr/lib/nostra`, and `/usr/bin/nostra` is a symlink to it. The .NET host
    finds the app's files through the symlink.
  - The packages install `nostra.desktop` and the hicolor icons.
  - The .deb depends on the libraries that the .NET runtime and Avalonia's X11 backend load. It
    lists ICU and OpenSSL under each name the distributions give them. It recommends libvlc5 and
    vlc-plugin-base: libvlc is the system's.
  - The AppImage's `AppRun` starts the app. appimagetool is downloaded (`APPIMAGETOOL` names
    another) and runs without FUSE.
- Windows:
  - The exe is one compressed file (`PublishSingleFile`, `IncludeAllContentForSelfExtract`).
    libvlc's plugins must be files of their own, so the first start unpacks everything into
    `%TEMP%\.net`.
  - The fsproj keeps only the target architecture's libvlc: the package adds all three.
  - Publishing leaves out the native `.pdb`s (`LeaveOutNativeSymbols`), the satellite resources
    and the XML docs.
- macOS:
  - `Nostra.app` holds the publish in `Contents/MacOS`, an `Info.plist` with the version without
    its suffix, and `nostra.icns`.
  - It is signed ad hoc (`codesign --deep -s -`) and not notarized: the first start must be
    allowed in Privacy & Security.
- The icon:
  - The source is `Nostra.Desktop/Assets/nostra.svg`: an N of four relays on the app's purple.
  - `make-icons.sh` makes the PNGs (`Assets/icons`), `nostra.ico` (the fsproj's
    `ApplicationIcon`) and `nostra.icns` from it. They are committed.
  - The window's icon is the 256 PNG, an embedded resource (`nostra.png`, set in `MainWindow`).
  - The X11 WM class is `nostra` (`X11PlatformOptions.WmClass`), so docks match the window to
    `nostra.desktop`.
