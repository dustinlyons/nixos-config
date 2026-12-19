---
name: upgrade-and-debug
description: Safely update flake inputs, diagnose Nix evaluation or build failures, handle nixpkgs/nix-darwin breaking changes, or roll back to a working generation.
---

# Upgrade Inputs and Debug Nix Failures

Use this skill when updating `flake.lock` or troubleshooting a broken Nix evaluation, lint check, or build.

## Upgrading Flake Inputs Safely

1. Ensure the working tree is clean (`git status`) so `flake.lock` can be reverted cleanly if needed.
2. Update either all inputs or a single targeted input:
   ```bash
   # All inputs
   nix flake update

   # Single input (safer when chasing one package update)
   nix flake update nixpkgs
   ```
3. Run the verification harness **before** switching:
   ```bash
   nix run .#verify
   nix run .#diff
   ```
4. If verification fails and cannot be fixed cleanly right away, revert the lockfile:
   ```bash
   git checkout -- flake.lock
   ```

## Debugging Failures Systematically

1. **Untracked file error (`path '...' does not exist`):**
   - Check `git status`. Stage any new `.nix` or config files with `git add`.
2. **Evaluation / option error (`The option '...' does not exist` or renamed option):**
   - Re-run with `--show-trace` to locate the exact module and line:
     ```bash
     nix eval --show-trace .#nixosConfigurations.$(uname -m)-linux.config.system.build.toplevel.drvPath
     ```
     (or `.#darwinConfigurations.$(uname -m | sed 's/arm64/aarch64/')-darwin.system.drvPath` on macOS).
   - Check for deprecated `nix-darwin`, `home-manager`, or `nixpkgs` renames and update the module accordingly.
3. **Lint failures (`statix` / `deadnix`):**
   - Run `statix check .` and `deadnix .` directly to see exact file/line diagnostics.
4. **Build failure in a single upstream package:**
   - Check whether the package is broken on `nixos-unstable`, has a renamed attribute (`nix search nixpkgs <name>`), or needs a temporary overlay in `overlays/`.
5. **Runtime regression after switching:**
   - Roll back cleanly with user confirmation:
     ```bash
     nix run .#rollback
     ```

Never hand-edit `flake.lock`, and never run `nix run .#build-switch` until `nix run .#verify` succeeds.
