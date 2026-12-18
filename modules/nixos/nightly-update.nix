{ config, pkgs, user, ... }:

# Nightly unattended NixOS flake update for `felix`:
#   1. Verifies ~/src/nixos-config is clean and on `main` (skips if WIP exists).
#   2. Drops to `dustin` to run `nix flake update` + `nix flake prefetch-inputs`.
#   3. Test-builds `.#<host>` in a temp dir BEFORE committing. If build fails,
#      reverts `flake.lock` (when changed), notifies the desktop, and exits without
#      touching the system.
#   4. Compares the built `.#<host>` store path against `/run/current-system`. If
#      `flake.lock` is unchanged and the built system matches `/run/current-system`,
#      exits cleanly without switching.
#   5. Commits `flake.lock` as `dustin` when it changed (never pushes), then runs
#      `nixos-rebuild switch --flake .#<host>` as root whenever the built system
#      differs from `/run/current-system`.
#
# Run manually anytime:   sudo systemctl start nixos-nightly-update
# View logs:              journalctl -u nixos-nightly-update -e
let
  host = config.networking.hostName;
  repo = "/home/${user}/src/nixos-config";

  nightlyUpdate = pkgs.writeShellApplication {
    name = "nixos-nightly-update";
    runtimeInputs = with pkgs; [
      coreutils
      git
      gnugrep
      libnotify
      nix
      nixos-rebuild
      openssh
      util-linux
    ];
    text = ''
      set -euo pipefail

      exec 9>/run/nixos-nightly-update.lock
      if ! flock -n 9; then
        echo "Another nixos-nightly-update run is already in progress; exiting."
        exit 0
      fi

      uid="$(id -u "${user}")"
      user_home="/home/${user}"
      ssh_sock=""
      for candidate in \
        "/run/user/$uid/gcr/ssh" \
        "/run/user/$uid/ssh-agent.socket" \
        "/run/user/$uid/openssh_agent" \
        "/run/user/$uid/gnupg/S.gpg-agent.ssh"; do
        if [ -S "$candidate" ]; then
          ssh_sock="$candidate"
          break
        fi
      done

      as_user() {
        local env_args=(
          "HOME=$user_home"
          "USER=${user}"
          "XDG_RUNTIME_DIR=/run/user/$uid"
          "DBUS_SESSION_BUS_ADDRESS=unix:path=/run/user/$uid/bus"
          "PATH=$PATH:/etc/profiles/per-user/${user}/bin:/run/current-system/sw/bin"
        )
        if [ -n "$ssh_sock" ]; then
          env_args+=("SSH_AUTH_SOCK=$ssh_sock")
        fi
        runuser -u "${user}" -- env "''${env_args[@]}" "$@"
      }

      notify() {
        local urgency="$1"
        local title="$2"
        local body="$3"
        as_user notify-send --urgency="$urgency" --app-name="NixOS Update" "$title" "$body" || true
      }

      if [ ! -d "${repo}/.git" ]; then
        echo "Repo not found at ${repo}; skipping."
        exit 0
      fi

      cd "${repo}"

      branch="$(as_user git rev-parse --abbrev-ref HEAD)"
      if [ "$branch" != "main" ]; then
        echo "Skipping nightly update: repo is on branch '$branch' (expected 'main')."
        exit 0
      fi

      if [ -n "$(as_user git status --porcelain --untracked-files=no)" ]; then
        echo "Skipping nightly update: tracked working tree changes present in ${repo}."
        exit 0
      fi

      revert_lock() {
        as_user git checkout -- flake.lock 2>/dev/null || true
      }

      build_dir="$(as_user mktemp -d /tmp/nixos-nightly-build.XXXXXX)"
      trap 'rm -rf "$build_dir"' EXIT

      lock_changed=0
      echo "Running nix flake update in ${repo}..."
      if ! as_user nix --extra-experimental-features 'nix-command flakes' flake update; then
        revert_lock
        notify critical "NixOS nightly update failed" "nix flake update failed; flake.lock reverted. See: journalctl -u nixos-nightly-update"
        exit 1
      fi

      if ! as_user git diff --quiet -- flake.lock; then
        lock_changed=1
      else
        echo "flake.lock unchanged; checking whether local main differs from /run/current-system..."
      fi

      echo "Prefetching flake inputs as ${user}..."
      if ! as_user nix --extra-experimental-features 'nix-command flakes' flake prefetch-inputs; then
        if [ "$lock_changed" -eq 1 ]; then
          revert_lock
          notify critical "NixOS nightly update failed" "flake prefetch-inputs failed; flake.lock reverted."
        else
          notify critical "NixOS nightly update failed" "flake prefetch-inputs failed. See: journalctl -u nixos-nightly-update"
        fi
        exit 1
      fi

      echo "Test-building .#${host}..."
      if ! (cd "$build_dir" && as_user nixos-rebuild build --flake "${repo}#${host}"); then
        if [ "$lock_changed" -eq 1 ]; then
          revert_lock
          notify critical "NixOS nightly build failed" "Build of .#${host} failed; flake.lock reverted. See: journalctl -u nixos-nightly-update"
        else
          notify critical "NixOS nightly build failed" "Build of .#${host} failed on main. See: journalctl -u nixos-nightly-update"
        fi
        exit 1
      fi

      if [ ! -e "$build_dir/result" ]; then
        if [ "$lock_changed" -eq 1 ]; then
          revert_lock
        fi
        notify critical "NixOS nightly build failed" "Build of .#${host} produced no result link. See: journalctl -u nixos-nightly-update"
        exit 1
      fi

      built_system="$(readlink -f "$build_dir/result")"
      current_system="$(readlink -f /run/current-system)"
      today="$(date +%Y-%m-%d)"

      if [ "$lock_changed" -eq 0 ] && [ "$built_system" = "$current_system" ]; then
        echo "flake.lock unchanged and .#${host} already matches /run/current-system ($current_system); already up to date."
        exit 0
      fi

      if [ "$lock_changed" -eq 1 ]; then
        echo "Build succeeded! Committing flake.lock..."
        as_user git add flake.lock
        as_user git commit -m "chore: nightly flake update ($today)"
      fi

      if [ "$built_system" = "$current_system" ]; then
        echo "flake.lock committed; .#${host} already matches /run/current-system ($current_system), skipping switch."
        notify normal "NixOS flake.lock updated ($today)" "Flake inputs updated and committed; running system was already up to date."
        exit 0
      fi

      echo "Switching to new generation (.#${host}: $current_system -> $built_system)..."
      if ! nixos-rebuild switch --flake "${repo}#${host}"; then
        if [ "$lock_changed" -eq 1 ]; then
          notify critical "NixOS nightly switch failed" "flake.lock committed, but nixos-rebuild switch failed. See: journalctl -u nixos-nightly-update"
        else
          notify critical "NixOS nightly switch failed" "nixos-rebuild switch failed for .#${host}. See: journalctl -u nixos-nightly-update"
        fi
        exit 1
      fi

      if [ "$lock_changed" -eq 1 ]; then
        notify normal "NixOS updated ($today)" "Flake updated, committed, and switched to the new generation."
      else
        notify normal "NixOS updated ($today)" "Switched to new generation from local main."
      fi
      echo "Nightly update and switch completed successfully."
    '';
  };
in
{
  systemd.services.nixos-nightly-update = {
    description = "Nightly nix flake update, test-build, commit, and nixos-rebuild switch";
    after = [ "network-online.target" ];
    wants = [ "network-online.target" ];
    serviceConfig = {
      Type = "oneshot";
      ExecStart = "${nightlyUpdate}/bin/nixos-nightly-update";
      TimeoutStartSec = "60min";
      Nice = 10;
      IOSchedulingClass = "idle";
    };
  };

  systemd.timers.nixos-nightly-update = {
    description = "Run nightly NixOS flake update and switch at 04:30";
    wantedBy = [ "timers.target" ];
    timerConfig = {
      OnCalendar = "04:30";
      RandomizedDelaySec = "10m";
      Persistent = false;
    };
  };
}
