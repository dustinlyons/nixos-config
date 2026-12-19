# Agent-Ready Nix Configuration Framework (macOS + NixOS)

[![CI](https://github.com/dustinlyons/nixos-config/actions/workflows/ci.yml/badge.svg)](https://github.com/dustinlyons/nixos-config/actions/workflows/ci.yml)

**A clean, forkable Nix Flakes framework for macOS and NixOS—simple enough to edit by hand, engineered for coding agents (Claude Code, Codex, Cursor, Antigravity, and friends) to build and maintain with you.**

---

## Why This Exists

Nix is the ideal OS and developer environment for coding agents: it is 100% declarative, atomic, and rollback-safe.

In practice, though, asking a coding agent to build a Nix configuration from an empty folder fails in predictable ways—broken `nix-darwin` + `home-manager` + `nix-homebrew` wiring, forgotten `git add`s, unsafe `switch` calls, and messy layouts.

This repository gives you and your agent a proven foundation out of the box:

- **One single source of truth** — No duplicated starter templates or destructive `sed` placeholder tokens. Fork it, click **"Use this template"**, or run `nix flake init`.
- **One structured config file (`user.nix`)** — Set your username, git identity, hostnames, NixOS desktop profile, AI dev stack, and secrets toggle in one place.
- **Built-in agent handbook & skills** — Vendor-neutral [`AGENTS.md`](AGENTS.md) (+ [`CLAUDE.md`](CLAUDE.md)) and 4 bundled skills under [`.agents/skills/`](.agents/skills/) for migrating an existing machine, adding software, upgrading/debugging, and wiring encrypted secrets.
- **Deterministic verification harness** — `nix run .#verify` checks git tracking, `statix`, `deadnix`, and dry-builds your full system closure without `sudo` or mutating your host; `nix run .#diff` shows an exact `nvd` package diff before switching.
- **Strict safety rails** — Agents verify and diff before proposing `nix run .#build-switch`, never commit unencrypted secrets, and never run destructive disk/switch commands without confirmation.
- **Cross-platform, modern defaults** — Supports Apple Silicon macOS (`nix-darwin` + `nix-homebrew`), plus `x86_64` & `aarch64` NixOS (minimal CLI by default, with opt-in Wayland profiles for **KDE Plasma 6**, **GNOME**, **Hyprland**, and **Niri**). *(Intel Macs: pin `nixpkgs` to `nixpkgs-26.05-darwin` since `nixpkgs` 26.11+ dropped `x86_64-darwin`.)*

---

## Quickstart

### Prerequisites

Install Nix with flakes enabled:
- **macOS / Linux:** [Determinate Nix Installer](https://determinate.systems/nix-installer/) *(recommended)* or the [official Nix installer](https://nixos.org/download/) (add `experimental-features = nix-command flakes` to `/etc/nix/nix.conf` if using the official installer).
- **macOS:** Make sure Xcode Command Line Tools are installed (`xcode-select --install`).

> [!NOTE]
> If you install Nix on macOS via the **Determinate Systems installer**, set `nix.enable = false;` in [`hosts/darwin/default.nix`](hosts/darwin/default.nix) so `nix-darwin` doesn't conflict with `determinate-nixd`.

---

### Path 1: Start With Your Coding Agent (Recommended, ~5 min)

1. **Create your own repository** using one of:
   - Click **"Use this template"** (or **Fork**) on GitHub and clone it, **or**
   - Initialize directly via Nix:
     ```sh
     mkdir -p ~/nixos-config && cd ~/nixos-config
     nix flake init -t github:dustinlyons/nixos-config
     git init && git add .
     ```

2. **Open your coding agent** (Claude Code, Codex, Cursor, Antigravity, etc.) in that folder and prompt:
   > *"Read `AGENTS.md` and run the `migrate-machine` skill to audit this machine and configure my personal Nix setup."*

Your agent will inspect your current environment (read-only), propose a clean migration plan for `user.nix`, packages, Homebrew casks, and shell config, run `nix run .#verify` and `nix run .#diff`, and wait for your approval before running `nix run .#build-switch`.

---

### Path 2: Manual Setup (4 Steps)

1. **Clone or initialize:**
   ```sh
   mkdir -p ~/nixos-config && cd ~/nixos-config
   nix flake init -t github:dustinlyons/nixos-config
   git init && git add .
   ```

2. **Populate [`user.nix`](user.nix):**
   ```sh
   nix run .#apply
   ```
   *(Or edit [`user.nix`](user.nix) directly.)*

3. **Verify & preview changes (non-destructive, no `sudo`):**
   ```sh
   git add -A
   nix run .#verify
   nix run .#diff
   ```

4. **Apply to your machine:**
   ```sh
   nix run .#build-switch
   ```

> [!TIP]
> Pre-existing dotfiles (like `~/.zshrc`) are backed up automatically with a `.hm-bak` suffix instead of aborting activation.

---

## Commands Reference

All commands are built as self-contained Nix apps in [`lib/mkApps.nix`](lib/mkApps.nix) (always executable—no `chmod +x` needed):

| Command | What it does | Mutates system? |
|---|---|---|
| `nix run .#verify` | Checks untracked `.nix` files, runs `statix` + `deadnix`, and dry-builds your OS closure | No |
| `nix run .#diff` | Dry-builds and shows a package/version diff (`nvd diff`) against `/run/current-system` | No |
| `nix run .#build` | Dry-builds the OS closure into `./result` | No |
| `nix run .#build-switch` | Builds, prints diff, and activates the new generation | Yes |
| `nix run .#apply` | Populates `user.nix` interactively (or via flags: `nix run .#apply -- --help`) | Repo only |
| `nix run .#rollback` | Rolls back to the previous macOS / NixOS generation | Yes |
| `nix run .#clean` | Garbage-collects generations older than 14 days (pass e.g. `30d` to customize) & optimizes store | Yes |
| `nix run .#keys -- create\|check` | Generates or verifies `~/.ssh/id_ed25519` and `~/.ssh/id_ed25519_agenix` | `~/.ssh` only |
| `nix run .#install` | Bare-metal / VM NixOS installer using `disko` (NixOS live ISO only) | Destructive |
| `nix fmt` | Formats all Nix files with `nixfmt` | Repo only |
| `nix flake check` | Runs pure CI checks (`statix`, `deadnix`) | No |

---

## Architecture

```text
.
├── AGENTS.md                        # Vendor-neutral agent handbook + safety rails
├── CLAUDE.md                        # Thin pointer -> AGENTS.md for Claude Code
├── .agents/skills/                  # Bundled agent playbooks (SKILL.md)
│   ├── migrate-machine/             # Audit existing Mac/Linux & migrate to Nix
│   ├── add-software/                # Add nixpkgs, casks, HM programs, services
│   ├── upgrade-and-debug/           # Safe flake updates, traces, rollback
│   └── setup-secrets/               # Wire agenix + private nix-secrets safely
├── flake.nix                        # Single-source flake (darwin + nixos + apps + checks + template)
├── user.nix                         # Your identity, hosts, and feature toggles
├── lib/
│   ├── mkApps.nix                   # Cross-platform CLI harness (verify, diff, build-switch, ...)
│   └── mkChecks.nix                 # Pure flake checks (statix, deadnix)
├── hosts/
│   ├── darwin/default.nix           # macOS system configuration (Apple Silicon)
│   └── nixos/
│       ├── default.nix              # NixOS system configuration (x86_64 & aarch64)
│       └── disk-config.nix          # Declarative disko GPT/ext4 disk layout
├── modules/
│   ├── shared/
│   │   ├── default.nix              # nixpkgs config + auto-loading overlays
│   │   ├── packages.nix             # Cross-platform packages (+ opt-in features.aiTools)
│   │   ├── home-manager.nix         # Shared zsh, starship, direnv, fzf, git, vim, tmux, ssh
│   │   ├── files.nix                # Extra shared dotfiles
│   │   └── secrets.nix              # Opt-in agenix secrets (features.secrets)
│   ├── darwin/                      # macOS defaults, Homebrew casks, optional declarative Dock
│   └── nixos/
│       ├── default.nix              # Linux services (OpenSSH, GnuPG, optional Docker)
│       ├── packages.nix             # Linux-only packages
│       ├── home-manager.nix         # Linux Home Manager entrypoint
│       └── desktop/                 # Opt-in Wayland desktops: kde, gnome, hyprland, niri
└── overlays/                        # Drop any *.nix file here to auto-apply an overlay
```

---

## Optional Features (Toggle in `user.nix`)

### NixOS Desktop Profiles
By default, NixOS boots a clean minimal CLI base (`features.desktop = "none"`). Switch to any Wayland desktop by changing one line in [`user.nix`](user.nix):

| Value | Environment | Includes |
|---|---|---|
| `"none"` | Minimal CLI / Server *(default)* | OpenSSH, NetworkManager, Zsh, Docker (opt-in) |
| `"kde"` | **KDE Plasma 6** (Wayland) | Plasma 6, SDDM (Wayland), PipeWire, fonts |
| `"gnome"` | **GNOME** (Wayland) | GNOME, GDM, PipeWire, fonts |
| `"hyprland"` | **Hyprland** (Wayland) | Hyprland, SDDM, Waybar, Wofi, Mako, Alacritty, `grim`/`slurp` |
| `"niri"` | **Niri** (Scrollable-tiling Wayland) | Niri, SDDM, Waybar, Fuzzel, Mako, Alacritty, `xwayland-satellite` |

### AI Coding Toolchain
Set `features.aiTools = true;` in [`user.nix`](user.nix) to install `claude-code`, `codex`, and `opencode` alongside the core packages in [`modules/shared/packages.nix`](modules/shared/packages.nix) (`direnv` + `nix-direnv`, `ripgrep`, `fd`, `jq`, `gh`, `fzf`, `bat`, and `eza` are included by default).

### Declarative Secrets (`agenix`)
Set `features.secrets = true;` in [`user.nix`](user.nix), uncomment the `secrets` input in [`flake.nix`](flake.nix), and declare encrypted `.age` files in [`modules/shared/secrets.nix`](modules/shared/secrets.nix)—or ask your agent to run the [`setup-secrets`](.agents/skills/setup-secrets/SKILL.md) skill.

### Fresh Bare-Metal / VM NixOS Install
1. Boot the latest [NixOS Minimal ISO](https://nixos.org/download/#nixos-iso) (`x86_64` or `aarch64`).
2. Clone your repo (or initialize the template), run `nix run .#apply` to set your hostname, username, disk, and desktop profile, and commit/stage `user.nix`.
3. Run:
   ```sh
   nix run --extra-experimental-features 'nix-command flakes' .#install
   ```
   *(This formats the configured disk with `disko`, installs NixOS, and copies the flake to `/mnt/etc/nixos`.)*

---

## Troubleshooting

- **macOS `Unexpected files in /etc, aborting activation`:** Back up the listed `/etc/*` files with a `.before-nix-darwin` suffix (e.g. `sudo mv /etc/zshrc /etc/zshrc.before-nix-darwin`) and re-run `nix run .#build-switch`.
- **macOS Sequoia `_nixbld` GID mismatch:** See [Determinate Systems' Sequoia guide](https://determinate.systems/posts/nix-support-for-macos-sequoia/) or [NixOS/nix#10892](https://github.com/NixOS/nix/issues/10892).
- **Flake ignores a new file:** Run `git add <file>`—Nix flakes only read files tracked by git. `nix run .#verify` checks this automatically.

---

## Testimonials

![Screenshot 2024-10-31 at 9 32 38 AM](https://github.com/user-attachments/assets/0fb34422-adcb-41e3-b6a8-dcfebf0f40b8)

![Screenshot 2024-10-31 at 11 07 07 AM](https://github.com/user-attachments/assets/53873d42-de6e-4368-9184-c9b71b6ebd01)

![Screenshot 2024-10-31 at 9 33 27 AM](https://github.com/user-attachments/assets/eaf19ca6-2fb9-4536-98b6-8df70aa04039)

![Screenshot 2024-10-31 at 11 00 11 AM](https://github.com/user-attachments/assets/8f306a62-5a89-4f10-ab08-c151e7951c27)

![Screenshot 2025-01-28 at 1 56 59 PM](https://github.com/user-attachments/assets/14d29d81-53b1-4e0e-b8f7-189677e3a36c)

---

## Contributing & Feedback

- **Questions & Ideas:** Open a thread in [GitHub Discussions](https://github.com/dustinlyons/nixos-config/discussions).
- **Pull Requests:** Every contribution now edits one clean codebase at the root—run `nix run .#verify` before opening a PR.

## License

Released under the [BSD-3-Clause License](LICENSE).

## Support

If this project has been useful, consider supporting it:

<a href="https://www.buymeacoffee.com/dustinlyons1" target="_blank"><img src="https://www.buymeacoffee.com/assets/img/custom_images/orange_img.png" alt="Buy Me A Coffee" style="height: 41px !important;width: 174px !important;box-shadow: 0px 3px 2px 0px rgba(190, 190, 190, 0.5) !important;-webkit-box-shadow: 0px 3px 2px 0px rgba(190, 190, 190, 0.5) !important;" ></a>

I maintain this framework in my spare time. I also build software for music and performing arts schools to manage scheduling, billing, and student records—if you know a teacher or studio owner, feel free to share [Conductly](https://conductly.com).

## Stars

> "All we have to decide is what to do with the time that is given us." — J.R.R. Tolkien

[![Star History Chart](https://star-history.dera.page/svg?repos=dustinlyons/nixos-config&type=Date)](https://star-history.dera.page/#dustinlyons/nixos-config&Date)
