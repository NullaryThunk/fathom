# Changelog for `fathom`

All notable changes to this project will be documented in this file.

The format is based on [Keep a Changelog](https://keepachangelog.com/en/1.0.0/),
and this project adheres to the
[Haskell Package Versioning Policy](https://pvp.haskell.org/).

## Unreleased

## 0.1.0.1 - 2026-12-09

First playable build: walk an `@` around a generated room.

### Added

- Terminal UI built with Brick: the game opens in your terminal and
  draws the level and the player.
- Movement with the arrow keys.
- Levels are generated, not hand-drawn. The first generator makes a
  single rectangular room, and walls are added automatically around
  the floor.
- Walls block movement: walking into one does nothing.
- Game logic follows a decide/evolve design: key presses become
  commands, rules turn commands into events, and the game state is a
  fold over those events.
- Grid geometry: positions, 8-way directions, Manhattan and Chebyshev
  distance, and rectangles (with `positionsIn` and `inset`).
- Tests with hspec and QuickCheck property tests for the geometry and
  level code.
- `ghcid.sh` for instant compile feedback while developing.
- GitHub Actions: build and test on Linux, macOS and Windows on every
  push, binaries on version tags, and a nightly pre-release when
  `main` has changed.
