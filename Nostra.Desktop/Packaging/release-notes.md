## Installing

- **Debian, Ubuntu and the distributions made from them** (x64): the `.deb`. Install it with
  `sudo apt install ./nostra_*_amd64.deb`, then start Nostra from the applications menu, or with
  `nostra`.
- **Any other Linux** (x64): the `.AppImage`. Make it executable (`chmod +x Nostra-*.AppImage`)
  and run it.
- **Windows** (x64): the `.exe`, which holds everything. Windows may warn that it does not know
  the publisher: "More info", then "Run anyway". The first start takes longer, as it unpacks
  itself.
- **macOS**: the `.dmg`, `arm64` for Apple Silicon, `x64` for Intel. Open it and drag Nostra to
  Applications. The app is not notarized by Apple: the first time, macOS refuses to open it.
  Open System Settings > Privacy & Security and choose "Open Anyway".

On Linux, videos play with VLC's library: install VLC (the `.deb` recommends `libvlc5` and
`vlc-plugin-base`). Windows and macOS have it in the download.

`SHA256SUMS` holds each file's checksum.
