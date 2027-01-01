# Releases (`.github/workflows/`)

- Every PR and push to master runs `nix build` (`Build-Flake.yml`, `Contrib/default.nix`): the
  relay, the CLI client and Nostra.Tests, restored offline from `Contrib/deps.json`. A package
  they use (Nostra's, Ndk's, theirs), added or moved to a new version, needs its entry there too,
  or the build fails with NU1101: its pname, version and the SRI hash of its nupkg
  (`nix store prefetch-file --hash-type sha256 --json https://www.nuget.org/api/v2/package/<id>/<version>`),
  and one for each package it depends on that is missing.
- Each part of the repository is released by tags of its own, at the version the tag names, so
  the parts' versions and releases are independent:
  - `lib-v1.2.3`: the libraries' NuGet packages, Nostra and Nostra.CSharp (`nuget-publish.yml`).
    The tags `v0.0.1` to `v0.0.7` were theirs.
  - `desktop-v1.2.3`: the desktop app (`release-desktop.yml`).
  - A new part that gets releases (the relay, Ndk's package) needs a prefix of its own, and its
    workflow must refuse the others' tags.
- A tag `desktop-v1.2.3` (or `desktop-v1.2.3-rc.1`, a pre-release) pushed on a commit of master
  releases the desktop app. `release-desktop.yml` does it:
  - It checks that the tag is the app's, that it is on master and that its version is well formed
    (`check_version`).
  - Each system's job makes its packages.
  - The last job makes the GitHub release, "Nostra Desktop 1.2.3": the packages, `SHA256SUMS`,
    `Packaging/release-notes.md` (how to install) and the notes GitHub generates.
  - The generated notes start at the app's previous release, or for a release, at the release
    before (`--notes-start-tag`): GitHub would start at the repository's latest release, which
    may be another part's. A release is the repository's "Latest" (`/releases/latest`); a
    pre-release is not.
  - A PR that changes the packaging, the icons or the workflow makes the packages without a
    release (version `0.0.0-ci.N`), as a manual run does.

The packaging scripts are described in `Nostra.Desktop/Packaging/CLAUDE.md`.
