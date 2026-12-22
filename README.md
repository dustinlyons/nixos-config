# NixOS & macOS (`nix-darwin`) Starter Framework (Agent-Ready Nix Flakes & Dotfiles)

[![CI](https://github.com/dustinlyons/nixos-config/actions/workflows/ci.yml/badge.svg)](https://github.com/dustinlyons/nixos-config/actions/workflows/ci.yml)
[![License: BSD-3-Clause](https://img.shields.io/badge/License-BSD_3--Clause-blue.svg)](LICENSE)

## Overview

Hey, you made it! Welcome. 🤓

Nix is a powerful package manager for Linux and Unix systems that ensures reproducible, declarative, and reliable software management.

This repository is a clean, forkable Nix Flakes starter framework for macOS (`nix-darwin`, `nix-homebrew`), NixOS (`Home Manager`, `disko`, `agenix`), or both simultaneously. It's simple enough to edit by hand, and built with the invariants, skills, and verification commands that AI coding agents (Claude Code, Codex, Cursor, Antigravity, and more) need to safely build and maintain your personal Nix configuration alongside you.

My own daily setup (my 🧑🏻‍💻 MacBook Pro, Linux workstations, and homelab servers) grew out of this repo and now lives in [dustinlyons/nix-homelab](https://github.com/dustinlyons/nix-homelab), keeping this repository focused as a clean starter framework you can fork, clone from template, or initialize right away. It also runs great in a VM. Many others have reported that it's working for them too.

Check out the quickstart below to get started with your coding agent or by hand!

---

## Table of Contents

- [Overview](#overview)
- [Why Use an Agent-Ready Nix Flakes Starter Template?](#why-use-an-agent-ready-nix-flakes-starter-template)
- [Features](#features)
- [Quickstart: Migrate Your Mac or Linux Machine to Nix](#quickstart-migrate-your-mac-or-linux-machine-to-nix)
  - [Option 1: Set Up With an AI Coding Agent (Recommended, ~5 min)](#option-1-set-up-with-an-ai-coding-agent-recommended-5-min)
  - [Option 2: Manual Setup (4 Steps)](#option-2-manual-setup-4-steps)
- [Choosing Software (`user.nix`)](#choosing-software-usernix)
- [NixOS Desktop Environments (KDE Plasma 6, GNOME, Hyprland, Niri)](#nixos-desktop-environments-kde-plasma-6-gnome-hyprland-niri)
- [Declarative macOS Setup (`nix-darwin`, Homebrew Casks & Dock)](#declarative-macos-setup-nix-darwin-homebrew-casks--dock)
- [Encrypted Secrets (`agenix`) & Bare-Metal NixOS Install (`disko`)](#encrypted-secrets-agenix--bare-metal-nixos-install-disko)
- [CLI Commands Reference](#cli-commands-reference)
- [Project Structure](#project-structure)
- [Frequently Asked Questions (FAQ)](#frequently-asked-questions-faq)
- [Testimonials](#testimonials)
- [Contributing & Feedback](#contributing--feedback)
- [License](#license)
- [Support](#support)
- [Stars](#stars)

---

## Why Use an Agent-Ready Nix Flakes Starter Template?

Nix is the ideal OS and developer environment for agentic engineering: it is 100% declarative, reproducible, atomic, and rollback-safe.

In practice, asking an AI coding agent to write a NixOS or `nix-darwin` configuration from scratch fails in predictable ways: miswired `home-manager` and `nix-homebrew` modules, untracked flake files, outdated `nixpkgs` options, and unsafe `rebuild switch` calls.

This repository gives you and your coding agent a battle-tested foundation from day one:

- **One single source of truth:** No duplicated starter folders or destructive `sed` placeholder scripts. Click **"Use this template"**, fork the repository, or run `nix flake init -t github:dustinlyons/nixos-config`.
- **One central config file ([`user.nix`](user.nix)):** Configure your username, git identity, hostnames, shell, editors, coding agents, terminals, NixOS Wayland desktop, and `agenix` secrets in a single declarative file.
- **Built-in agent invariants & playbooks:** Vendor-neutral [`AGENTS.md`](AGENTS.md) (+ [`CLAUDE.md`](CLAUDE.md)) and 4 bundled agent skills under [`.agents/skills/`](.agents/skills/) for migrating an existing Mac or Linux machine, adding packages/casks, upgrading/debugging flakes, and setting up encrypted secrets.
- **Deterministic verification harness:** `nix run .#verify` checks git tracking, runs `statix` and `deadnix`, and dry-builds your full OS closure without `sudo` or host mutation. `nix run .#diff` prints an exact `nvd` package diff before switching.
- **Strict safety rails:** Agents verify and diff before proposing `nix run .#build-switch`, never commit unencrypted secrets, and never run destructive disk or switch commands without explicit confirmation.

---

## Features

- **Cross-Platform Nix Flakes (macOS + NixOS):** Share packages, shell config, git, tmux, vim, direnv, and dotfiles across Apple Silicon macOS (`aarch64-darwin`) and NixOS (`x86_64-linux`, `aarch64-linux`).
- **Declarative macOS with `nix-darwin` & `nix-homebrew`:** Manage macOS system defaults, Homebrew Casks, Mac App Store apps (`mas`), and an optional declarative Dock.
- **Built-in Home Manager & Pick-Your-Own Tools:** Choose your shell (`zsh`, `fish`, `nushell`), multiplexer (`tmux`, `zellij`), editors (`vim`, `neovim`, `emacs`, `helix`, `vscode`, `zed`, `cursor`, `antigravity-ide`), coding agents (`claude-code`, `codex`, `antigravity`, `opencode`, `aider`), terminals (`ghostty`, `alacritty`, `kitty`, `wezterm`), and CLI power tools (`lazygit`, `jujutsu`, `zoxide`, `atuin`) right in [`user.nix`](user.nix), with `backupFileExtension = "hm-bak"` so existing dotfiles are safely backed up.
- **Selectable NixOS Wayland Desktops:** Minimal CLI/server base by default, with 1-line toggles for **KDE Plasma 6**, **GNOME**, **Hyprland**, and **Niri**.
- **Declarative Disks (`disko`) & Secrets (`agenix`):** Bare-metal/VM NixOS partitioning with `disko` and opt-in encrypted secrets with `agenix`.
- **Auto-Loading Nix Overlays:** Drop any `*.nix` file in [`overlays/`](overlays/), stage it with `git add`, and it applies automatically.
- **Continuous Integration:** Every commit is verified on both NixOS (`ubuntu-latest`) and macOS (`macos-latest`) runners via GitHub Actions.

---

## Quickstart: Migrate Your Mac or Linux Machine to Nix

### Prerequisites

Install Nix with flakes enabled:
- **macOS / Linux:** [Determinate Nix Installer](https://determinate.systems/nix-installer/) *(recommended)* or the [official Nix installer](https://nixos.org/download/) (add `experimental-features = nix-command flakes` to `/etc/nix/nix.conf` if using the official installer).
- **macOS:** Install Xcode Command Line Tools (`xcode-select --install`).

> [!NOTE]
> `nix run .#apply` detects the **Determinate Systems installer** on macOS and sets `hosts.darwin.determinateNix = true` in [`user.nix`](user.nix). If you edit `user.nix` by hand, set it yourself.

> [!IMPORTANT]
> **Already running NixOS?** Copy your existing hardware config in before you switch, so this repository uses your current disks instead of the `disko` layout:
> ```sh
> cp /etc/nixos/hardware-configuration.nix hosts/nixos/
> git add hosts/nixos/hardware-configuration.nix
> ```
> Also match the bootloader and `system.stateVersion` in [`hosts/nixos/default.nix`](hosts/nixos/default.nix) to your current system.

---

### Option 1: Set Up With an AI Coding Agent (Recommended, ~5 min)

Works with **Claude Code**, **OpenAI Codex**, **Cursor**, **Antigravity**, **Gemini CLI**, **OpenCode**, and any agent that reads `AGENTS.md`.

1. **Create your personal Nix repository:**
   - Click **"Use this template"** (or **Fork**) on GitHub and clone it, **or**
   - Initialize directly via `nix flake init`:
     ```sh
     mkdir -p ~/nixos-config && cd ~/nixos-config
     nix flake init -t github:dustinlyons/nixos-config
     git init && git add .
     ```

2. **Open your coding agent** in that directory and run:
   > *"Read `AGENTS.md` and run the `migrate-machine` skill to audit this machine and configure my personal Nix setup."*

Your agent will perform a read-only audit of your current environment (Homebrew formulas/casks, shell rc, git identity, CLI tools), propose a clean migration plan, update `user.nix`, run `nix run .#verify` and `nix run .#diff`, and wait for your approval before running `nix run .#build-switch`.

---

### Option 2: Manual Setup (4 Steps)

Prefer editing by hand? No AI tool is required.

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

4. **Apply your configuration:**
   ```sh
   nix run .#build-switch
   ```

> [!TIP]
> Pre-existing dotfiles (such as `~/.zshrc`) are backed up automatically with a `.hm-bak` suffix instead of aborting Home Manager activation.

---

## Choosing Software (`user.nix`)

[`user.nix`](user.nix) is the only file you edit to change what is installed (or run `nix run .#apply`, or ask your coding agent). Everything works on both macOS and NixOS:

| Key in `user.nix` | What it holds | Default |
|---|---|---|
| `tools.shell` | `"zsh"`, `"fish"`, `"nushell"` | `"zsh"` |
| `tools.multiplexer` | `"tmux"`, `"zellij"`, `"none"` | `"tmux"` |
| `packages.common` | nixpkgs names installed on macOS and NixOS | `[ "vim" ]` |
| `packages.linux` | nixpkgs names installed on NixOS only | `[ "pciutils" "usbutils" ]` |
| `packages.darwin` | nixpkgs names installed on macOS only | `[ "dockutil" ]` |
| `packages.casks` | Homebrew casks for macOS GUI apps | `[ ]` |

Package names are nixpkgs attributes (`nix search nixpkgs <term>`). Some names have built-in setup: `vim`, `neovim`, `emacs`, `helix`, `zoxide` and `atuin` also enable their Home Manager config, `ghostty` picks the right build per OS, and `zed`, `cursor`, `aider` and `antigravity` map to their differently named nixpkgs packages. Patches and overrides go in [`overlays/`](overlays/). The name-to-package logic lives in [`lib/packages.nix`](lib/packages.nix), and you should not need to edit it.

> [!NOTE]
> `tools.editors`, `tools.agents`, `tools.terminals` and `tools.cli` from earlier versions still work but print a deprecation warning. Move those names into `packages.common`.

---

## NixOS Desktop Environments (KDE Plasma 6, GNOME, Hyprland, Niri)

By default, NixOS installs a clean, minimal CLI/server base (`features.desktop = "none"`). Switch to a full Wayland desktop by editing one line in [`user.nix`](user.nix) (or asking your agent):

| `features.desktop` | Desktop / Compositor | Included Stack |
|---|---|---|
| `"none"` | Minimal CLI / Server *(default)* | OpenSSH, NetworkManager, Zsh, Docker (opt-in) |
| `"kde"` | **KDE Plasma 6** (Wayland) | Plasma 6, SDDM (Wayland), PipeWire audio, fonts |
| `"gnome"` | **GNOME** (Wayland) | GNOME, GDM, PipeWire audio, fonts |
| `"hyprland"` | **Hyprland** (Wayland tiling WM) | Hyprland, SDDM, Waybar, Wofi, Mako, Alacritty, `grim`, `slurp`, `wl-clipboard` |
| `"niri"` | **Niri** (Scrollable-tiling Wayland WM) | Niri, SDDM, Waybar, Fuzzel, Mako, Alacritty, `swaylock`, `xwayland-satellite` |

---

## Declarative macOS Setup (`nix-darwin`, Homebrew Casks & Dock)

- **Packages & GUI applications:** nixpkgs packages go in `packages.common` / `packages.darwin`, and Homebrew Casks go in `packages.casks`, all in [`user.nix`](user.nix). Mac App Store apps (`masApps`) live in [`modules/darwin/default.nix`](modules/darwin/default.nix).
- **macOS Defaults & Dock:** Keyboard repeat, Finder, Trackpad, and Dock settings live in [`modules/darwin/default.nix`](modules/darwin/default.nix). Declarative Dock icon management is opt-in via `hosts.darwin.manageDock = true` in [`user.nix`](user.nix).
- **Intel Macs (`x86_64-darwin`):** `nixpkgs` 26.11+ dropped `x86_64-darwin`. On Intel Macs, pin `inputs.nixpkgs.url = "github:NixOS/nixpkgs/nixpkgs-26.05-darwin";` in [`flake.nix`](flake.nix) and add `"x86_64-darwin"` to `darwinSystems`.

---

## Encrypted Secrets (`agenix`) & Bare-Metal NixOS Install (`disko`)

### Declarative Encrypted Secrets (`agenix`)
Set `features.secrets = true;` in [`user.nix`](user.nix), uncomment the `secrets` input in [`flake.nix`](flake.nix), and declare `.age` secrets in [`modules/shared/secrets.nix`](modules/shared/secrets.nix), or prompt your agent to run the [`setup-secrets`](.agents/skills/setup-secrets/SKILL.md) skill.

### Fresh Bare-Metal / VM NixOS Installation (`disko`)

Follow these step-by-step instructions to install NixOS from scratch onto a PC or VM:

#### 1. Boot the NixOS Minimal ISO
Download and burn the latest [NixOS Minimal ISO](https://nixos.org/download/#nixos-iso) to a USB drive (or attach it to a new VM) and boot into the installer:
- Choose **64-bit Intel/AMD (`x86_64`)** for standard PCs and Intel VMs.
- Choose **64-bit ARM (`aarch64`)** for Apple Silicon Mac VMs.

> [!IMPORTANT]
> For Nvidia GPUs, select the `nomodeset` boot option in the installer menu if you encounter a blank screen.

#### 2. Initialize the flake and inspect your disks
In the live ISO shell, `git` is not preinstalled and flakes are not enabled yet. Open a temporary shell with `git`, initialize your config, and check your target disk name with `lsblk`:

```sh
nix-shell -p git
mkdir -p ~/nixos-config && cd ~/nixos-config
nix --extra-experimental-features 'nix-command flakes' flake init -t github:dustinlyons/nixos-config
git init && git add .
lsblk -nd --output NAME,SIZE
```

*(If you already forked this repo on GitHub, clone your fork instead of running `nix flake init`.)*

#### 3. Configure `user.nix`
Run the interactive setup script to set your username, git identity, hostname, boot disk (for example `nvme0n1` or `sda`, without `/dev/`), desktop environment, and tools, then stage `user.nix`:

```sh
nix --extra-experimental-features 'nix-command flakes' run .#apply
git add user.nix
```

#### 4. Optional: Setup `agenix` secrets
If you enabled `features.secrets = true` in `user.nix`, place or generate your SSH keys before installing (`nix --extra-experimental-features 'nix-command flakes' run .#keys -- create` or `check`) and make sure your `secrets` input is uncommented and locked in `flake.nix`.

#### 5. Partition disk and install NixOS

> [!CAUTION]
> This command uses [`disko`](hosts/nixos/disk-config.nix) to wipe and format the disk configured in `user.nix` (`hosts.nixos.disk`) with a GPT EFI + ext4 layout. Double-check `hosts.nixos.disk` before proceeding.

```sh
nix --extra-experimental-features 'nix-command flakes' run .#install
```

The installer will ask you to type `ERASE <disk>` to confirm, format and mount the disk, copy your flake to `/mnt/etc/nixos`, run `nixos-install`, and prompt you to set a `root` password. When it finishes, accept the prompt to reboot (and remove the installation USB/ISO).

#### 6. First boot: set your user password
Because user passwords are not stored in plaintext in this repository, set your user password on first boot:

1. If you chose a desktop profile (`kde`, `gnome`, `hyprland`, or `niri`) and land on a graphical login screen, press `Ctrl-Alt-F2` (or `Fn-Ctrl-Option-F2` on a Mac) to switch to a terminal session.
2. Log in as `root` using the password you created during installation.
3. Set your user password:
   ```sh
   passwd <your-username>
   ```
4. Log out (`exit`), return to the login screen with `Ctrl-Alt-F1` or `Ctrl-Alt-F7` if on a desktop, and log in as your normal user.

#### 7. Next steps after logging in
Your flake was copied to `/etc/nixos`. Copy it to your home directory (or clone your GitHub fork) so you and your coding agent can edit it without `sudo`:

```sh
cp -r /etc/nixos ~/nixos-config && cd ~/nixos-config
sudo chown -R "$USER":users ~/nixos-config
nix run .#verify
```

From there, make changes by hand or with your coding agent, verify with `nix run .#verify` and `nix run .#diff`, and apply updates with `nix run .#build-switch`.

---

## CLI Commands Reference

All commands are generated via `pkgs.writeShellApplication` in [`lib/mkApps.nix`](lib/mkApps.nix) (always executable, with no manual `chmod +x` step):

| Command | Description | Mutates system? |
|---|---|---|
| `nix run .#verify` | Checks untracked `.nix` files, runs `statix` + `deadnix`, and dry-builds your OS closure | No |
| `nix run .#diff` | Dry-builds and shows a package/version diff (`nvd diff`) against `/run/current-system` | No |
| `nix run .#build` | Dry-builds the OS closure into `./result` | No |
| `nix run .#build-switch` | Builds, previews diff, and activates the new generation | Yes |
| `nix run .#apply` | Updates `user.nix` interactively or via flags (`nix run .#apply -- --help`) | Repo only |
| `nix run .#rollback` | Rolls back to the previous macOS or NixOS generation | Yes |
| `nix run .#clean` | Garbage-collects generations older than 14 days (pass e.g. `30d`) and optimizes store | Yes |
| `nix run .#keys -- create\|check` | Creates or verifies `~/.ssh/id_ed25519` and `~/.ssh/id_ed25519_agenix` | `~/.ssh` only |
| `nix run .#install` | Bare-metal / VM NixOS installer using `disko` (NixOS live ISO only) | Destructive |
| `nix run .#test` | Runs isolated integration tests for templates, `apply`, `verify`, and `keys` | No |
| `nix fmt` | Formats all `.nix` files with `nixfmt` | Repo only |
| `nix flake check` | Runs pure checks (`statix`, `deadnix`, `nixfmt`) and validates flake outputs | No |

---

## Project Structure

```text
.
├── AGENTS.md                        # Vendor-neutral agent invariants, process & skill index
├── CLAUDE.md                        # Pointer to AGENTS.md for Claude Code
├── .agents/skills/                  # Bundled agent playbooks (SKILL.md)
│   ├── migrate-machine/             # Audit existing Mac/Linux & migrate to Nix
│   ├── add-software/                # Add nixpkgs, Homebrew casks, HM programs, services
│   ├── upgrade-and-debug/           # Safe flake updates, eval traces, rollback
│   └── setup-secrets/               # Wire agenix + private nix-secrets safely
├── flake.nix                        # Single-source flake (darwin + nixos + apps + checks + template)
├── user.nix                         # Central user, host, and feature configuration
├── lib/
│   ├── mkApps.nix                   # Cross-platform CLI harness (verify, diff, build-switch, ...)
│   ├── packages.nix                 # Resolves `packages` names in user.nix to packages
│   └── mkChecks.nix                 # Pure flake checks (statix, deadnix, nixfmt)
├── hosts/
│   ├── darwin/default.nix           # macOS system configuration (Apple Silicon)
│   └── nixos/
│       ├── default.nix              # NixOS system configuration (x86_64 & aarch64)
│       └── disk-config.nix          # Declarative disko GPT/ext4 disk layout
├── modules/
│   ├── shared/
│   │   ├── default.nix              # nixpkgs config + auto-loading overlays
│   │   ├── home-manager.nix         # Shared shell, editor, multiplexer, git, direnv, ssh
│   │   ├── files.nix                # Extra shared dotfiles
│   │   └── secrets.nix              # Opt-in agenix secrets (features.secrets)
│   ├── darwin/                      # macOS defaults, Homebrew integration, optional declarative Dock
│   └── nixos/
│       ├── default.nix              # Linux services (OpenSSH, GnuPG, optional Docker)
│       ├── home-manager.nix         # Linux Home Manager entrypoint
│       └── desktop/                 # Opt-in Wayland desktops: kde, gnome, hyprland, niri
└── overlays/                        # Drop any *.nix file here to auto-apply an overlay
```

---

## Frequently Asked Questions (FAQ)

### Can I use this without an AI coding agent?
Yes. Every file is plain, readable Nix with zero framework magic. Use `nix run .#apply`, edit [`user.nix`](user.nix) directly (and [`modules/`](modules/) for system settings), and run `nix run .#verify` -> `nix run .#build-switch`.

### Which AI coding agents are supported?
Any coding agent that can read files and run terminal commands, including **Claude Code** (`CLAUDE.md` -> `AGENTS.md`), **OpenAI Codex**, **Cursor**, **Antigravity**, **Gemini CLI**, **OpenCode**, and **Windsurf**. All instructions and skills use open, vendor-neutral `AGENTS.md` and `SKILL.md` conventions.

### How do I migrate my existing macOS Homebrew setup to Nix?
Initialize the template, open your coding agent, and ask it to run the [`migrate-machine`](.agents/skills/migrate-machine/SKILL.md) skill. It reads `brew list --formula`, `brew list --cask`, and your existing shell/git settings, maps CLI tools to `nixpkgs` and GUI apps to `packages.casks` in `user.nix`, and runs `nix run .#verify` + `nix run .#diff` before touching your system.

### Will this overwrite my `~/.zshrc` or wipe my macOS Dock?
No. Home Manager automatically backs up conflicting dotfiles with a `.hm-bak` suffix, and declarative macOS Dock management is disabled by default (`hosts.darwin.manageDock = false` in [`user.nix`](user.nix)).

---

## Testimonials

![Screenshot 2024-10-31 at 9 32 38 AM](https://github.com/user-attachments/assets/0fb34422-adcb-41e3-b6a8-dcfebf0f40b8)

![Screenshot 2024-10-31 at 11 07 07 AM](https://github.com/user-attachments/assets/53873d42-de6e-4368-9184-c9b71b6ebd01)

![Screenshot 2024-10-31 at 9 33 27 AM](https://github.com/user-attachments/assets/eaf19ca6-2fb9-4536-98b6-8df70aa04039)

![Screenshot 2024-10-31 at 11 00 11 AM](https://github.com/user-attachments/assets/8f306a62-5a89-4f10-ab08-c151e7951c27)

![Screenshot 2025-01-28 at 1 56 59 PM](https://github.com/user-attachments/assets/14d29d81-53b1-4e0e-b8f7-189677e3a36c)

---

## Contributing & Feedback

- **Real-World Production Example:** Want to see a full personal homelab built with NixOS + macOS (workstations, Home Assistant, Jenkins, GitHub runners, and backups)? Check out [dustinlyons/nix-homelab](https://github.com/dustinlyons/nix-homelab).
- **Questions & Ideas:** Open a thread in [GitHub Discussions](https://github.com/dustinlyons/nixos-config/discussions).
- **Pull Requests:** Every contribution edits one clean codebase at the root. Run `nix run .#verify` before opening a PR.

## License

Released under the [BSD-3-Clause License](LICENSE).

## Support

If this project has been useful, consider supporting it:

<a href="https://www.buymeacoffee.com/dustinlyons1" target="_blank"><img src="https://cdn.buymeacoffee.com/buttons/v2/default-orange.png" alt="Buy Me A Coffee" height="41" width="174"></a>

I maintain this framework in my spare time. I also build software for music and performing arts schools to manage scheduling, billing, and student records. If you know a teacher or studio owner, feel free to share [Conductly](https://conductly.com).

## Stars

> "All we have to decide is what to do with the time that is given us." - J.R.R. Tolkien

[![Star History Chart](https://star-history.dera.page/svg?repos=dustinlyons/nixos-config&type=Date)](https://star-history.dera.page/#dustinlyons/nixos-config&Date)
