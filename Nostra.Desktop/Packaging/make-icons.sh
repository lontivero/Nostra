#!/usr/bin/env bash
# Makes the app's icons from Assets/nostra.svg: the PNGs that Linux installs and the window shows
# (Assets/icons), Windows' nostra.ico and macOS' nostra.icns. They are kept in the repository:
# run this again after changing the SVG. Needs rsvg-convert (librsvg), magick (ImageMagick 7) and
# png2icns (libicns):
#   nix shell --inputs-from . nixpkgs#librsvg nixpkgs#imagemagick nixpkgs#libicns -c Nostra.Desktop/Packaging/make-icons.sh
set -euo pipefail

assets="$(cd "$(dirname "$0")/../Assets" && pwd)"
work="$(mktemp -d)"
trap 'rm -rf "$work"' EXIT

for size in 16 24 32 48 64 128 256 512 1024; do
    rsvg-convert --width "$size" --height "$size" "$assets/nostra.svg" --output "$work/$size.png"
done

mkdir -p "$assets/icons"
for size in 16 24 32 48 64 128 256 512; do
    cp "$work/$size.png" "$assets/icons/nostra-$size.png"
done

magick "$work"/{16,24,32,48,64,128,256}.png "$assets/nostra.ico"
png2icns "$assets/nostra.icns" "$work"/{16,32,48,128,256,512,1024}.png
