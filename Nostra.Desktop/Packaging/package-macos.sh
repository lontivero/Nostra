#!/usr/bin/env bash
# Makes the macOS disk image of a release, in dist/: Nostra.app, with the .NET runtime and libvlc,
# which plays videos, to drag to Applications.
#   Nostra.Desktop/Packaging/package-macos.sh <version> <osx-arm64|osx-x64>
# The app is signed ad hoc (codesign), which Apple Silicon needs to run it at all: it is not
# notarized, so the first start must be allowed in System Settings > Privacy & Security. The disk
# image needs macOS (hdiutil); elsewhere the script stops after making the app.
source "$(dirname "$0")/common.sh"

version="${1:?usage: package-macos.sh <version> <osx-arm64|osx-x64>}"
rid="${2:?usage: package-macos.sh <version> <osx-arm64|osx-x64>}"
check_version "$version"
case "$rid" in
    osx-arm64) arch=arm64 ;;
    osx-x64) arch=x64 ;;
    *) echo "Not a macOS runtime: $rid" >&2; exit 1 ;;
esac

work="$(mktemp -d)"
mkdir -p "$dist"
app="$work/image/Nostra.app"
mkdir -p "$app/Contents/MacOS" "$app/Contents/Resources"
publish "$rid" "$version" "$app/Contents/MacOS" -p:UseAppHost=true
cp "$assets/nostra.icns" "$app/Contents/Resources/nostra.icns"
# The bundle's version is numbers alone: 1.2.3 for 1.2.3-rc.1
sed -e "s/@VERSION@/${version%%-*}/g" "$packaging/macos/Info.plist" > "$app/Contents/Info.plist"

if ! command -v hdiutil > /dev/null; then
    echo "Made $app. The disk image needs macOS (hdiutil, codesign)." >&2
    exit 0
fi
trap 'rm -rf "$work"' EXIT
codesign --force --deep --sign - "$app"
ln -s /Applications "$work/image/Applications"
hdiutil create -volname "Nostra" -srcfolder "$work/image" -format UDZO -ov \
    "$dist/Nostra-$version-macos-$arch.dmg"
