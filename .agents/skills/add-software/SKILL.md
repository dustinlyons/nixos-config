---
name: add-software
description: Add a package, GUI application, Homebrew cask, Home Manager program, or NixOS desktop profile in the exact right layer of this repository and verify the build.
---

# Add Software or Enable a Feature

Use this skill whenever the user asks to install a tool, app, service, or desktop environment.

## Step 1: Choose the Right Layer

| What the user wants | Where it belongs |
|---|---|
| Any cross-platform `nixpkgs` package (e.g. `ripgrep`, `neovim`, `nodejs`, `python3`, `claude-code`, `ghostty`, `lazygit`) | `packages.common` in `user.nix` |
| macOS-only `nixpkgs` CLI tool | `packages.darwin` in `user.nix` |
| Linux-only `nixpkgs` package or desktop app | `packages.linux` in `user.nix` |
| macOS GUI app (e.g. `raycast`, `1password`, `arc`, `slack`) | `packages.casks` in `user.nix` (Homebrew Cask) |
| Shell or terminal multiplexer | `tools.shell` / `tools.multiplexer` in `user.nix` |
| Tool with extra dotfile/shell integration that has no built-in handling yet | Add `programs.<name>` in `modules/shared/home-manager.nix`, add the name to `homeManagedNames` in `lib/packages.nix`, then select it in `packages.common` |
| Name whose nixpkgs attribute differs from the name users would write, or differs per OS | Add it to `aliases` in `lib/packages.nix` |
| NixOS desktop environment (`kde`, `gnome`, `hyprland`, `niri`) | Set `features.desktop` in `user.nix` (customize in `modules/nixos/desktop/<name>.nix`) |
| System daemon / service (e.g. Tailscale, PostgreSQL, Syncthing) | `modules/nixos/default.nix` (NixOS) or `modules/darwin/default.nix` (macOS) |
| Package patch or custom override | Drop a `*.nix` overlay into `overlays/` and `git add` it |

## Step 2: Verify the Package Name

Before editing, confirm the exact attribute name in `nixpkgs` (an unknown name fails evaluation with an "Unknown package name(s)" assertion) (or Homebrew cask name on macOS):

```bash
# Search nixpkgs
nix search nixpkgs <query>

# Check if a specific attribute exists on the current platform
nix eval --raw "nixpkgs#<attr>.meta.description"
```

For macOS Homebrew casks:
```bash
brew search --cask <query>
```

## Step 3: Edit, Format, and Stage

1. Add the entry alphabetically in the chosen `user.nix` list (names are nixpkgs attributes; a dotted path like `python3Packages.pip` works). Do not create new package lists in modules.
2. If you created any new file (e.g., an overlay or module), run `git add <file>` immediately.
3. Format if needed (`nix fmt`).

## Step 4: Verify and Preview Diff

Run the standard non-destructive check:

```bash
nix run .#verify
nix run .#diff
```

Present the diff summary to the user and ask before running `nix run .#build-switch`.
