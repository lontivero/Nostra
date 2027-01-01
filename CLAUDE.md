# Nostra

F# tools for Nostr: a protocol library, a relay, a CLI client, a relay-pool library (Ndk) and an
Avalonia desktop client. Code style is in `CODING_STYLE.md`: functional-first, modules and
records instead of classes, pipelines, Option/Result, companion modules next to their type.

## Projects

This file is the map. Each project, and some of its folders, has a CLAUDE.md of its own that
describes it. Claude Code loads one when it reads a file in its folder: when it is not in context
yet, read it before changing that project.

| Project | What it is | Depends on | Described in |
|---|---|---|---|
| `Nostra` | Protocol: keys, events, tags, filters, NIP-19, the NIPs the apps use, the relay client, Blossom, Lightning invoices and offers, private messages | none | `Nostra/CLAUDE.md` |
| `Nostra.Ndk` | Relay pool, accounts, subscriptions, dedup, event store, one file per module; spam rules written in CEL, in `SpamRules.fs` | Nostra, Cel.* | `Nostra.Ndk/CLAUDE.md` |
| `Nostra.Desktop` | Avalonia + FuncUI Elmish client | Nostra, Nostra.Ndk | `Nostra.Desktop/CLAUDE.md`, its `Infrastructure/` and `Views/` folders' and one doc per feature in `Nostra.Desktop/docs/` |
| `Nostra.Relay` | sqlite relay | Nostra | |
| `Nostra.Client` | CLI client | Nostra | |
| `Nostra.Tests` | xUnit + FsUnit | Nostra, Nostra.Ndk, Nostra.Relay (not Desktop) | `Nostra.Tests/CLAUDE.md` |
| `Nostra.Desktop.Tests` | xUnit + FsUnit: the desktop app's pure update functions | Nostra.Desktop | `Nostra.Desktop.Tests/CLAUDE.md` |

Releases: `.github/CLAUDE.md` (the tags of each part, the workflows) and
`Nostra.Desktop/Packaging/CLAUDE.md` (the desktop app's packages).

F# compiles files in `.fsproj` order. A new file must be listed after everything it uses.

## Commands

- Build: `dotnet build Nostra.Desktop` (or the whole `Nostra.sln`). NostrService.fs has some
  FS3261 nullness warnings that are already there.
- Test: `dotnet test` (every test project), or one: `dotnet test Nostra.Tests`, filter with
  `--filter "FullyQualifiedName~Ndk"`.
- Running the desktop app, and checking it with `.fsx` scripts: `Nostra.Desktop/CLAUDE.md`.
- There is no `python3` in the devshell. Use the Edit tool, sed or `git apply`.
- The pre-commit hook (`Contrib/trailing-spaces.nix`) strips trailing whitespace, refuses empty
  commits and runs `dotnet test` on the staged change, showing build errors and the tests' results
  only. The devshell links it: a change to it takes effect when the devshell is entered again.

## Keeping these notes current

- A change that alters what a note describes (a flow, a module's role, a gotcha, a command)
  updates it in the same change: the CLAUDE.md of the folder the code is in, or for a feature of
  the desktop app its doc in `Nostra.Desktop/docs/`.
- A new feature of the desktop app gets a doc of its own and a line in the Features of
  `Nostra.Desktop/CLAUDE.md`. A new folder or project with much to say gets its own CLAUDE.md
  and a line here.
- This file stays a map: what is true of one project goes in that project's notes.
- Keep entries short: what the code does, and why where the code cannot say it. Measurements and
  how something was found go in the commit message.

## Other docs

- `relay-subscription-system.md`: a spec of a subscription and outbox model (NIP-01/02/10/18/65),
  based on Amethyst. It is long, so read only the section you need.
- `Nostra.Desktop/multi-account-gaps.md`: what multi-account still lacks, in suggested order.
- The working tree often holds the user's uncommitted work. Don't revert or reformat changes you didn't make.
