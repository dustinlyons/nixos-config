---
name: migrate-machine
description: Audit the user's current macOS or Linux machine and migrate its user info, packages, GUI apps, and shell/git settings into this Nix configuration safely.
---

# Migrate an Existing Machine to Nix

Use this skill when a user wants to personalize this starter repository for their current Mac or Linux machine.

## Step 1: Read-Only Discovery

Inspect the host **without modifying anything**:

1. **System & identity:**
   - OS and architecture (`uname -s`, `uname -m`)
   - Username (`whoami`), hostname (`scutil --get LocalHostName` on macOS or `hostname` on Linux)
   - Existing git identity (`git config --get user.name`, `git config --get user.email`)
   - Public SSH keys (`ls ~/.ssh/*.pub` — **never read private key contents**)
2. **Installed software:**
   - **macOS:** `brew list --formula` and `brew list --cask` (if Homebrew is installed), plus `/Applications` listing.
   - **Linux:** check existing desktop environment (`$XDG_CURRENT_DESKTOP`), package manager history if helpful, and common user tools in `$PATH`.
3. **Shell & dotfiles:**
   - Check whether `~/.zshrc`, `~/.bashrc`, `~/.gitconfig`, `~/.tmux.conf`, or `~/.config/` have custom aliases, PATH exports, or tool hooks the user will want preserved.

## Step 2: Propose a Migration Plan

Present a short, scannable summary to the user before editing files:
- Proposed `user.nix` values (`username`, `fullName`, `email`, `hostname`, `desktop`, and `tools` selections: `shell`, `multiplexer`, `editors`, `agents`, `terminals`, `cli`).
- Which discovered tools belong in:
  - `modules/shared/packages.nix` (cross-platform CLI tools available in `nixpkgs`)
  - `modules/darwin/packages.nix` or `modules/nixos/packages.nix` (OS-specific `nixpkgs` packages)
  - `modules/darwin/casks.nix` (macOS GUI apps via Homebrew Cask)
  - `modules/shared/home-manager.nix` (aliases, env vars, git/zsh/tmux/vim settings)
- Flag anything that will be managed by Home Manager (noting `backupFileExtension = "hm-bak"` preserves originals).
- Ask the user to confirm or trim the list (avoid blindly dumping 200 transitive Homebrew dependencies).

## Step 3: Apply Changes Cleanly

1. Update `user.nix` (either edit directly or run `nix run .#apply -- --yes ...`).
2. Add verified `nixpkgs` attribute names to `modules/shared/packages.nix` (or OS-specific `packages.nix`). Verify uncertain package names first with:
   ```bash
   nix search nixpkgs <name>
   ```
3. Add confirmed macOS GUI casks to `modules/darwin/casks.nix`.
4. Port custom shell aliases/exports cleanly into `modules/shared/home-manager.nix`.
5. Stage any new files (`git add`).

## Step 4: Verify and Diff

Run the non-destructive verification harness:

```bash
nix run .#verify
nix run .#diff
```

Fix any `statix`, `deadnix`, or build errors until `nix run .#verify` exits 0.

## Step 5: Hand Off to User

Summarize what changed and show the `nix run .#diff` output. Ask the user for explicit confirmation before running:

```bash
nix run .#build-switch
```

Remind macOS users of the common first-time `nix-darwin` `/etc` check: if `darwin-rebuild` reports pre-existing `/etc/zshrc` or `/etc/bashrc`, back them up with a `.before-nix-darwin` suffix before re-running `build-switch`.
