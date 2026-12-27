#!/usr/bin/env bash
# Makes the Windows executable of a release, in dist/: one file that holds the app, the .NET
# runtime and libvlc, which plays videos.
#   Nostra.Desktop/Packaging/package-windows.sh <version> [win-x64|win-arm64]
# It runs anywhere .NET does (on Windows, in Git Bash). The first start unpacks what it holds into
# %TEMP%\.net\Nostra.Desktop: libvlc's plugins must be files of their own.
source "$(dirname "$0")/common.sh"

version="${1:?usage: package-windows.sh <version> [win-x64|win-arm64]}"
rid="${2:-win-x64}"
check_version "$version"
case "$rid" in
    win-x64|win-arm64) ;;
    *) echo "Not a Windows runtime: $rid" >&2; exit 1 ;;
esac

work="$(mktemp -d)"
trap 'rm -rf "$work"' EXIT
mkdir -p "$dist"
publish "$rid" "$version" "$work/publish" \
    -p:PublishSingleFile=true \
    -p:IncludeAllContentForSelfExtract=true \
    -p:EnableCompressionInSingleFile=true
cp "$work/publish/Nostra.Desktop.exe" "$dist/Nostra-$version-$rid.exe"
