# Psi

[![CI](https://github.com/frisbro303/psi/actions/workflows/ci.yml/badge.svg?branch=main)](https://github.com/frisbro303/psi/actions/workflows/ci.yml)
[![Latest release](https://img.shields.io/github/v/release/frisbro303/psi?color=blue)](https://github.com/frisbro303/psi/releases/latest)
[![License: GPL v3](https://img.shields.io/github/license/frisbro303/psi?color=blue)](LICENSE)

An opinionated spaced-repetition flashcard tool. 
No deck-management procrastination - edit cards as you review, 
so your time stays focused on what matters: learning.

## Installation

Download the latest macOS build (Apple silicon, macOS 13 or later) from the [releases page](https://github.com/frisbro303/psi/releases/latest).

Linux and Windows builds aren't set up yet, sorry. The app itself is cross-platform (it's Tauri), so building from source below should work fine in the meantime.

If you give Psi a try, please [open an issue](https://github.com/frisbro303/psi/issues) for bugs or ideas, and pull requests are very welcome, including for Linux/Windows release builds.

### Building from source

Requires [Node.js](https://nodejs.org/) and a [Rust toolchain](https://www.rust-lang.org/tools/install). See the [Tauri prerequisites guide](https://v2.tauri.app/start/prerequisites/) for platform-specific system dependencies.

```bash
npm install
npx tauri dev    # run in development mode
npx tauri build  # produce a release bundle in src-tauri/target/release/bundle
```

Run the tests and linter with:

```bash
npm test
npm run review
```

## User Guide

Psi has no deck browser and no separate edit mode: you review and edit in the same place. Cards are written in [Typst](https://typst.app), so you get real typesetting and math instead of plain text.

### Reviewing

- **Space**: reveal the answer, then rate it Good
- **Enter**: reveal the answer (without rating)
- **1 / 2 / 3 / 4**: rate Again / Hard / Good / Easy, once revealed
- **i** / **o**: edit the front / back of the current card (o only once revealed)
- The **⋯** menu on a card lets you push it back to learning, defer it, split it into smaller cards, or delete it

### Adding cards

Press **⌘1** (or click **+**) to add cards. Paste a passage or write a rough note and press **Draft cards**, or drop a PDF onto the page. A local AI model drafts cards from it and shows them one at a time as they're written: edit each one, then **Add** or **Discard** it. Cards drafted from a PDF keep the page they came from.

The model runs on your machine; nothing is sent anywhere. It's downloaded on first launch (2.5 GB).

### Navigating

| Shortcut | Page |
|---|---|
| ⌘1 | Add |
| ⌘2 | Stats |
| ⌘3 | Account |
| ⌘4 | Settings |
| Escape | back to Review (blurs the field you're editing first, if any) |

### Settings

- **Desired retention**: target recall probability the FSRS scheduler aims for; higher means more frequent reviews
- **New cards per day**: cap on how many new (not-yet-reviewed) cards get introduced daily
- **Defer by**: how many days the card menu's "Defer" action pushes a card out
- **Theme**: System / Light / Dark
- **AI model**: Qwen3 4B Instruct (default), Qwen3 4B Thinking, or Qwen3 8B (5 GB); each is downloaded when picked
- **Preamble**: shared Typst setup applied to every card

### Syncing

Psi works fully offline with no account. Signing in (Account page) syncs your cards across devices in the background, so you can pick up reviews on another machine.

### Backup

Settings → Data → **Export data** / **Import data**: a full JSON dump of your card history, importable on any device, with or without an account.

## License
Psi is licensed under the GPL-3.0-or-later license. See [LICENSE](LICENSE) for details.
