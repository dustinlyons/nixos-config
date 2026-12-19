---
name: add-software
description: Add a package, GUI application, Homebrew cask, Home Manager program, or NixOS desktop profile in the exact right layer of this repository and verify the build.
---

# Add Software or Enable a Feature

Use this skill whenever the user asks to install a tool, app, service, or desktop environment.

## Step 1: Choose the Right Layer

| What the user wants | Where it belongs |
|---|---|
| Cross-platform CLI/dev tool (e.g. `ripgrep`, `neovim`, `nodejs`, `python3`) | `modules/shared/packages.nix` |
| Built-in selectable tools (editors: `vim`/`neovim`/`emacs`/`helix`/`vscode`/`zed`/`cursor`/`antigravity-ide`; coding agents: `claude-code`/`codex`/`antigravity`/`opencode`/`aider`; terminals: `ghostty`/`alacritty`/`kitty`/`wezterm`; shell: `zsh`/`fish`/`nushell`; multiplexer: `tmux`/`zellij`; CLI: `lazygit`/`jujutsu`/`zoxide`/`atuin`) | Select them under `tools` in `user.nix` |
| Tool with rich dotfiles/shell integration (e.g. `neovim`, `kitty`, `ghostty`, `zoxide`, `atuin`) | `modules/shared/home-manager.nix` (`programs.<name>.enable = true`) |
| macOS GUI app (e.g. `raycast`, `1password`, `arc`, `slack`, `ghostty`) | `modules/darwin/casks.nix` (Homebrew Cask) |
| macOS-only `nixpkgs` CLI tool | `modules/darwin/packages.nix` |
| Linux-only `nixpkgs` package or desktop app | `modules/nixos/packages.nix` |
| NixOS desktop environment (`kde`, `gnome`, `hyprland`, `niri`) | Set `features.desktop` in `user.nix` (customize in `modules/nixos/desktop/<name>.nix`) |
| System daemon / service (e.g. Tailscale, PostgreSQL, Syncthing) | `modules/nixos/default.nix` (NixOS) or `modules/darwin/default.nix` (macOS) |
| Package patch or custom override | Drop a `*.nix` overlay into `overlays/` and `git add` it |

## Step 2: Verify the Package Name

Before editing, confirm the exact attribute name in `nixpkgs` (or Homebrew cask name on macOS):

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

1. Add the entry alphabetically in the chosen file.
2. If you created any new file (e.g., an overlay or module), run `git add <file>` immediately.
3. Format if needed (`nix fmt`).

## Step 4: Verify and Preview Diff

Run the standard non-destructive check:

```bash
nix run .#verify
nix run .#diff
```

Present the diff summary to the user and ask before running `nix run .#build-switch`.
