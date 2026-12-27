# Shared by the package-*.sh scripts: where things are, and the publish each package is made from.
set -euo pipefail

packaging="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
root="$(cd "$packaging/../.." && pwd)"
assets="$root/Nostra.Desktop/Assets"
# Where the packages go
dist="${DIST:-$root/dist}"

# A release's version: its tag without the "v", as 1.2.3 or 1.2.3-rc.1
check_version() {
    if [[ ! "$1" =~ ^[0-9]+\.[0-9]+\.[0-9]+(-[0-9A-Za-z.-]+)?$ ]]; then
        echo "Not a version: '$1' (1.2.3, or 1.2.3-rc.1)" >&2
        exit 1
    fi
}

# publish <runtime> <version> <folder> [other dotnet publish arguments]: the app with the .NET
# runtime, which the user need not install
publish() {
    local rid="$1" version="$2" out="$3"
    shift 3
    dotnet publish "$root/Nostra.Desktop/Nostra.Desktop.fsproj" \
        --configuration Release --runtime "$rid" --self-contained \
        -p:Version="$version" -p:DebugType=None \
        --output "$out" "$@"
}
