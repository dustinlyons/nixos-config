# AGENTS.md

Guidelines for coding agents working in this Nix Flakes repository (macOS + NixOS).

---

## Invariants

1. **Human-in-the-loop for system mutations:** Never run `nix run .#build-switch`, `nix run .#rollback`, `nix run .#clean`, `nix run .#install`, `disko`, `darwin-rebuild switch`, or `nixos-rebuild switch` without explicit user confirmation.
2. **Git-track before Nix evaluates:** Nix flakes ignore untracked files. Stage every new file (`git add`) before running any `nix` command.
3. **No raw secrets in the repo:** Never commit unencrypted secrets, private keys, or API tokens, and never ask the user to paste raw secrets into chat. Encrypted `.age` secrets belong in a separate private `nix-secrets` repository managed via `agenix`.
4. **Never hand-edit `flake.lock`:** Always use `nix flake update` (or `nix flake update <input>`).
5. **Single source of truth for user/host settings and installed software:** Keep identity, hostnames, single-value tool choices (`tools.shell`, `tools.multiplexer`), feature toggles (`desktop`, `secrets`, `docker`, `manageDock`), and every installed package or cask (`packages.common`, `packages.linux`, `packages.darwin`, `packages.casks`) in `user.nix`. To install software, add its nixpkgs name to the right `packages` list; never add hand-written package lists to modules. `lib/packages.nix` is the only resolver from names to packages. Do not duplicate settings across modules.
6. **No duplicate wrapped binaries:** Tools configured via Home Manager (`programs.vim`, `programs.neovim`, `programs.emacs`, `programs.helix`, `programs.tmux`, `programs.zellij`, `programs.git`, `programs.fzf`, `programs.starship`, `programs.direnv`, `programs.zoxide`, `programs.atuin`) must not also be installed as raw packages, or `buildEnv` will fail on subpath collisions. `lib/packages.nix` lists them in `homeManagedNames` and skips them when resolving `packages`; selecting one of those names in `user.nix` enables its Home Manager module. Keep that list in sync with `modules/shared/home-manager.nix`, and never add one of those tools to `basePackages`.
7. **Preserve existing dotfiles:** Home Manager uses `backupFileExtension = "hm-bak"`, and you should still warn the user before taking over an existing customized shell or git config.
8. **Auto-loading overlays:** Any `*.nix` file dropped in `overlays/` (and staged with `git add`) is loaded automatically. Do not wire overlays manually.
9. **Existing NixOS installs keep their own disks:** Never switch a machine that was not installed with `nix run .#install` until its `hardware-configuration.nix` is in `hosts/nixos/`. That file replaces the `disko` layout.

---

## Process (Definition of Done)

Follow this loop for every configuration change:

```bash
# 1. Stage any new files
git add <new-files>

# 2. Run the non-destructive verification harness
#    (untracked .nix check + statix + deadnix + dry build)
nix run .#verify

# 3. Preview exact package/version changes against the running system
nix run .#diff
```

Only after `nix run .#verify` exits `0` and you have shared the `nix run .#diff` output with the user should you ask whether they want to apply changes with `nix run .#build-switch`.

Other helper commands:
- `nix flake check`: runs pure checks (`statix`, `deadnix`, `nixfmt`) and validates flake outputs.
- `nix run .#test`: runs isolated integration tests for templates, `apply`, `verify`, `keys`, and the star message.
- `nix fmt`: formats Nix files with `nixfmt`.
- `nix run .#apply`: populates `user.nix` interactively or via flags (`nix run .#apply -- --help`).

---

## Skills

Read the matching playbook in `.agents/skills/` before running these workflows:

- `.agents/skills/migrate-machine/SKILL.md`: audit an existing Mac/Linux host and migrate it into this config
- `.agents/skills/add-software/SKILL.md`: add packages, Homebrew casks, Home Manager programs, services, or desktops
- `.agents/skills/upgrade-and-debug/SKILL.md`: update flake inputs, diagnose eval/build failures, or roll back
- `.agents/skills/setup-secrets/SKILL.md`: wire `agenix` and a private `nix-secrets` repository safely
