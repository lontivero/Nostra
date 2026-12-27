#!/usr/bin/env bash
# Makes the Linux packages of a release, in dist/: a .deb (Debian, Ubuntu and the distributions
# made from them) and an AppImage (any distribution: one file to run).
#   Nostra.Desktop/Packaging/package-linux.sh <version> [linux-x64|linux-arm64]
# The AppImage is made by appimagetool: the one APPIMAGETOOL names, else one downloaded from
# AppImage's releases. Videos play with the system's libvlc, as in a build from source: the .deb
# recommends it, the AppImage does not hold it.
source "$(dirname "$0")/common.sh"

version="${1:?usage: package-linux.sh <version> [linux-x64|linux-arm64]}"
rid="${2:-linux-x64}"
check_version "$version"
case "$rid" in
    linux-x64) deb_arch=amd64; appimage_arch=x86_64 ;;
    linux-arm64) deb_arch=arm64; appimage_arch=aarch64 ;;
    *) echo "Not a Linux runtime: $rid" >&2; exit 1 ;;
esac

work="$(mktemp -d)"
trap 'rm -rf "$work"' EXIT
mkdir -p "$dist"
publish "$rid" "$version" "$work/publish"

# install_app <root>: the app in <root>/usr/lib/nostra, with its desktop file and icons
install_app() {
    local to="$1"
    mkdir -p "$to/usr/lib/nostra"
    cp -R "$work/publish/." "$to/usr/lib/nostra/"
    install -D -m 644 "$packaging/linux/nostra.desktop" "$to/usr/share/applications/nostra.desktop"
    for size in 16 24 32 48 64 128 256 512; do
        install -D -m 644 "$assets/icons/nostra-$size.png" "$to/usr/share/icons/hicolor/${size}x${size}/apps/nostra.png"
    done
    install -D -m 644 "$assets/nostra.svg" "$to/usr/share/icons/hicolor/scalable/apps/nostra.svg"
    # Everyone may read every file and run the programs: files of the NuGet cache can be 0744
    find "$to" -type d -exec chmod 755 {} +
    find "$to" -type f -exec chmod 644 {} +
    chmod 755 "$to/usr/lib/nostra/Nostra.Desktop" "$to/usr/lib/nostra/createdump"
}

# The .deb: the app in /usr/lib/nostra, started as `nostra`
deb="$work/deb"
install_app "$deb"
mkdir -p "$deb/usr/bin" "$deb/DEBIAN"
ln -s ../lib/nostra/Nostra.Desktop "$deb/usr/bin/nostra"
chmod 755 "$deb/usr/bin" "$deb/DEBIAN"
# Debian puts 1.2.3~rc.1 before 1.2.3, as a pre-release should be
deb_version="$(printf '%s' "$version" | sed 's/-/~/')"
sed -e "s/@VERSION@/$deb_version/" \
    -e "s/@ARCHITECTURE@/$deb_arch/" \
    -e "s/@INSTALLED_SIZE@/$(du -sk "$deb/usr" | cut -f1)/" \
    "$packaging/linux/control" > "$deb/DEBIAN/control"
# xz: the dpkg of older releases (Debian 11) cannot read zstd
dpkg-deb --root-owner-group -Zxz --build "$deb" "$dist/nostra_${deb_version}_${deb_arch}.deb"

# The AppImage: AppRun starts the app from the AppImage's folder
appdir="$work/Nostra.AppDir"
install_app "$appdir"
install -m 755 "$packaging/linux/AppRun" "$appdir/AppRun"
cp "$packaging/linux/nostra.desktop" "$appdir/nostra.desktop"
cp "$assets/icons/nostra-256.png" "$appdir/nostra.png"
ln -s nostra.png "$appdir/.DirIcon"
appimagetool="${APPIMAGETOOL:-}"
if [[ -z "$appimagetool" ]]; then
    appimagetool="$work/appimagetool"
    curl --fail --location --silent --show-error --output "$appimagetool" \
        "https://github.com/AppImage/appimagetool/releases/download/continuous/appimagetool-$(uname -m).AppImage"
    chmod +x "$appimagetool"
fi
# Without FUSE, as on GitHub's runners, an AppImage runs from a copy of what it holds
APPIMAGE_EXTRACT_AND_RUN=1 ARCH="$appimage_arch" "$appimagetool" --no-appstream \
    "$appdir" "$dist/Nostra-$version-$appimage_arch.AppImage"
