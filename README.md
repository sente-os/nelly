# Nelly

**A Mastodon client for [Haiku](https://www.haiku-os.org).**

Nelly reads and writes posts on Mastodon, in Haiku's own windows. Follow people
on any server, see replies as they arrive, and post pictures with descriptions.

[![ci](https://img.shields.io/github/actions/workflow/status/sente-os/nelly/ci.yml?branch=main&label=ci)](https://github.com/sente-os/nelly/actions/workflows/ci.yml)
[![release](https://img.shields.io/github/v/release/sente-os/nelly?label=release)](https://github.com/sente-os/nelly/releases)
[![licence](https://img.shields.io/badge/licence-MIT-blue)](LICENSE)
![For Haiku](https://img.shields.io/badge/for-Haiku-f2cb5c)

## Features

- **Timelines**: the people you follow, your server, every server it knows, and any hashtag. New posts wait until you ask for them, so what you read stays where it is.
- **Columns**: up to three side by side, each with its own timeline, list, hashtag or profile.
- **Conversations**: a post with everything before it and every answer to it.
- **Notifications**: replies, boosts, favourites and followers, as they happen, with a count in Deskbar while the window is closed.
- **Posting**: pictures with descriptions, content warnings, and who may see it.
- **A place to start**: sign in, or choose a server and make an account, in your browser.
- **Profiles**: who somebody is and what they post, with Follow beside it.

## Install

On Haiku, 64-bit Intel or AMD:

```sh
pkgman add-repo https://pkg.getsente.io/haiku/x86_64
pkgman install nelly
```

On [air/OS](https://airos.works), 64-bit ARM:

```sh
pkgman add-repo https://pkg.getsente.io/airos/arm64
pkgman install nelly
```

## Contributing

See [AGENTS.md](AGENTS.md).

## Licence

MIT, copyright Sente. See [LICENSE](LICENSE).
