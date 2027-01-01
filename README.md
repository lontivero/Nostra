# Nostra

[![.NET](https://github.com/lontivero/Nostra/actions/workflows/Build-Flake.yml/badge.svg)](https://github.com/lontivero/Nostra/actions/workflows/Build-Flake.yml)

Nostra is a set of tools for building applications using the [Nostr Protocol](https://github.com/nostr-protocol/nostr). It consists on:

* [Nostra](https://github.com/lontivero/Nostra/tree/master/Nostra): a F# library,
* [Nostra.Relay](https://github.com/lontivero/Nostra/tree/master/Nostra.Relay): a nostr relay based on sqlite
* [Nostra.Client](https://github.com/lontivero/Nostra/tree/master/Nostra.Client): a CLI client for nostr
* [Nostra.Desktop](https://github.com/lontivero/Nostra/tree/master/Nostra.Desktop): a desktop client for nostr ([features](#nostradesktop)). Its packages for Linux (.deb, AppImage), Windows (.exe) and macOS (.dmg) are on the [releases page](https://github.com/lontivero/Nostra/releases).

NOTE: This is a work in progress!

## Nostra.Desktop

A desktop client for nostr, written in F# with [Avalonia](https://avaloniaui.net/) and
[FuncUI](https://github.com/fsprojects/Avalonia.FuncUI). It runs on Linux, Windows and macOS.

![The home feed](docs/screenshots/feed.png)

### Reading

* **Home feed** of the accounts you follow. Notes show their Markdown, mentions, hashtags,
  pictures, videos, link previews (posts on X too), custom emoji (NIP-30) and the notes they
  quote, two levels deep. A Lightning invoice (BOLT11) or offer (BOLT12) shows its amount and
  expiry, with a QR code to pay it from your wallet. Notes that arrive while you scroll wait at the top.
* **Threads**: the replies as a tree, and tabs for the note's zaps, reposts, reactions and the
  relays it came from. Comments (NIP-22) show as replies, and can be replied to and reacted to.
* **Articles** (NIP-23): a page of the articles the people you follow publish or repost, an
  author's, or found with Search. Their title, summary and picture, then their Markdown with its
  pictures, without the HTML some put in it. Comment on them and react to them; comments and
  reactions stay with an article when its author edits it.
* **Author pages**: banner, bio, NIP-05 address, whether they follow you, the accounts you both
  follow, their npub and nprofile with QR codes, their relays and the lists they published. From
  there: their notes, their articles, Follow, Mute, Message, and Feed, which shows their home
  feed as they see it.
* **Notifications**: replies, mentions, quotes, reposts, reactions and zaps, with an unread count.
* **Search** for words on your search relays (NIP-50), or paste an npub, nprofile, note, nevent,
  naddr or NIP-05 address to open it. Notes and profiles that repeat a text show once.
* **Lists of notes**: a hashtag's, an author's, or everything a relay has.
* **Picture viewer** with zoom, and a **video player** (libvlc).
* **Event Info** for any event: its ids and nevent with a QR code, its author, the relays it was
  seen on, the app it was published with (NIP-89) and its signed JSON. "Open with" opens any
  event, profile or list in a web app such as njump.me.
* **Relay pages**: what a relay says of itself (NIP-11: software, NIPs, limitations, fees), how
  the app gets on with it, the subscriptions the app has open there, and its notices and errors.
* **Spam filter**: notes from outside the web of trust of the accounts you follow are hidden,
  and so are notes with too many mentions or hashtags, or dated in the future.

| | |
|:-:|:-:|
| ![A thread](docs/screenshots/thread.png) | ![An author's page](docs/screenshots/author.png) |
| ![Notifications](docs/screenshots/notifications.png) | ![Search](docs/screenshots/search.png) |
| ![The notes of a hashtag](docs/screenshots/hashtag.png) | ![The picture viewer](docs/screenshots/picture.png) |
| ![A relay's page](docs/screenshots/relay.png) | ![Event Info](docs/screenshots/event-info.png) |

### Writing

* Notes, replies, quotes and reposts (NIP-18), and reactions with any emoji (NIP-25), which can
  be taken back (NIP-09).
* **Zaps** (NIP-57): pick an amount under a note or beside an author's Lightning address, or type
  any, and pay the invoice their Lightning server sends from your wallet, with its QR code. A
  private zap tells the author alone who sent it, as Damus and Amethyst do. The amounts offered
  are set in App settings > Zaps.
* The compose box previews the note as you type, completes @mentions from the profiles the app
  knows, and uploads the pictures and videos you paste, drop or attach to your
  [Blossom](https://github.com/hzrd149/blossom) media servers.
* Proof of work (NIP-13), for each account or for one note.
* Events go to your write relays and to the read relays of the people they mention (outbox model).
* **Private messages** (NIP-17, sealed with NIP-59 and NIP-44), one to one or in groups, sent only
  to each member's message relays. Messages from strangers wait under Requests. The app logs in
  on relays that ask for it (NIP-42).
* **Bookmarks** and a **mute list** (NIP-51) whose items are encrypted for you alone. Bookmark
  notes and articles; mute an author, a hashtag, a word or a thread.

![The compose box with its preview](docs/screenshots/compose.png)

### Accounts and settings

* Several accounts, saved between runs. An nsec can publish; an npub, a hex public key or a NIP-05
  address adds a read-only account, where every action that needs the secret key is disabled and
  says why.
* Edit your profile, follow list, relay list (NIP-65), message relays, search relays and media
  servers. A change keeps what other clients wrote in the list. Your profile, follow list and
  relay list can be broadcast again to your relays, signed as they were.
* Choose, for each kind of picture, whether it is shown and whether it is kept on disk.

| | |
|:-:|:-:|
| ![Your relays](docs/screenshots/settings-relays.png) | ![Your media servers](docs/screenshots/settings-media.png) |
| ![Proof of work and the apps that open events](docs/screenshots/settings-content.png) | |

### Supported NIPs

01, 02, 05, 09, 10, 11, 13, 17, 18, 19, 21, 22, 24, 25, 27, 30, 42, 44, 50, 51, 57,
59, 65, 89 and 92, Blossom's BUD-02, BUD-03 and BUD-11, and LNURL's LUD-01, LUD-06, LUD-16 and LUD-17.
