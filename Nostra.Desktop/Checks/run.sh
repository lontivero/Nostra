#!/usr/bin/env bash
# Runs a check of the desktop app written as an .fsx script that loads Harness.fsx: builds the app
# and the relay first (the harness loads their last builds), then runs the script with the
# libraries Avalonia's X11 backend needs, which the devshell's LD_LIBRARY_PATH lacks (libICE,
# libSM), and the native libraries of Skia and sqlite.
#
#   Nostra.Desktop/Checks/run.sh path/to/check.fsx [--no-build]
#
# The script's renders go beside it (CHECK_OUTPUT names another folder). It is stopped after
# CHECK_TIMEOUT seconds (300).
set -euo pipefail

here="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
script="${1:?usage: run.sh check.fsx [--no-build]}"

if [ "${2:-}" != "--no-build" ]; then
    for project in "$here/.." "$here/../../Nostra.Relay"; do
        dotnet build "$project" --no-restore -v q --nologo -clp:ErrorsOnly > /dev/null || {
            dotnet build "$project" --no-restore -v q --nologo -clp:ErrorsOnly | grep -E 'error' | sort -u
            exit 1
        }
    done
fi

lib() { ls -d /nix/store/*-"$1"-*/lib 2>/dev/null | grep -v -- -dev/ | head -1; }
# Skia's, HarfBuzz's and sqlite's native libraries: dotnet fsi does not read the app's and the
# relay's deps.json, which say where they are. libvlc plays videos.
native="$here/../bin/Debug/net10.0/runtimes/linux-x64/native"
relayNative="$here/../../Nostra.Relay/bin/Debug/net10.0/runtimes/linux-x64/native"
export LD_LIBRARY_PATH="${LD_LIBRARY_PATH:-}:$(lib libICE):$(lib libSM):$native:$relayNative:$(lib libvlc)"

exec timeout "${CHECK_TIMEOUT:-300}" dotnet fsi "$script"
