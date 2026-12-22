{
  pkgs,
  lib,
  system,
  userConfig,
}:

let
  isDarwin = pkgs.stdenv.hostPlatform.isDarwin;
  isLinux = pkgs.stdenv.hostPlatform.isLinux;

  # Current software selections, used as `apply` defaults so re-running it keeps them.
  userPackages = userConfig.packages or { };
  commonPackages = userPackages.common or [ ];
  legacyTools = lib.concatMap (k: userConfig.tools.${k} or [ ]) [
    "editors"
    "agents"
    "terminals"
    "cli"
  ];

  buildTarget =
    if isDarwin then
      ".#darwinConfigurations.${system}.system"
    else
      ".#nixosConfigurations.${system}.config.system.build.toplevel";

  # Shared shell snippet: catch untracked .nix files before Nix evaluates the flake.
  checkUntrackedNix = ''
    if git rev-parse --is-inside-work-tree >/dev/null 2>&1; then
      untracked="$(git ls-files --others --exclude-standard -- '*.nix')"
      if [ -n "$untracked" ]; then
        echo "ERROR: Untracked .nix files detected (Nix flakes ignore untracked files):" >&2
        echo "$untracked" >&2
        echo "Run 'git add <file>' and try again." >&2
        exit 1
      fi
    fi
  '';

  # Shared shell snippet: refuse to switch to a config whose boot disks do not exist here.
  checkBootDisks = ''
    boot_disks="$(nix --extra-experimental-features 'nix-command flakes' eval --raw \
      ".#nixosConfigurations.${system}.config.fileSystems" --apply \
      'fs: builtins.concatStringsSep "\n" (builtins.filter (d: builtins.substring 0 5 d == "/dev/") (map (m: toString ((builtins.getAttr m fs).device or "")) (builtins.filter (m: builtins.hasAttr m fs) [ "/" "/nix" "/boot" ])))')"
    while IFS= read -r device; do
      if [ -n "$device" ] && [ ! -e "$device" ]; then
        echo "ERROR: This configuration boots from $device, which does not exist on this machine." >&2
        echo "Switching could leave it unable to boot. If NixOS was already installed here, run:" >&2
        echo "  cp /etc/nixos/hardware-configuration.nix hosts/nixos/" >&2
        echo "  git add hosts/nixos/hardware-configuration.nix" >&2
        exit 1
      fi
    done <<< "$boot_disks"
  '';

  # Shared shell snippet: nix-darwin must not manage Nix when Determinate Nix does.
  checkDeterminate = lib.optionalString (!(userConfig.hosts.darwin.determinateNix or false)) ''
    if [ -e /usr/local/bin/determinate-nixd ]; then
      echo "ERROR: Determinate Nix is installed, but user.nix does not say so." >&2
      echo "Set hosts.darwin.determinateNix = true in user.nix (or run 'nix run .#apply') and try again." >&2
      exit 1
    fi
  '';

  # Prints once per user account, after the first successful switch. Recording that it
  # was shown comes first, so a failure to record it means no message rather than repeats.
  starMessage = pkgs.writeShellApplication {
    name = "star-message";
    runtimeInputs = [ pkgs.coreutils ];
    text = ''
      marker="$HOME/.local/state/nixos-config/star-message-shown"
      if [ ! -e "$marker" ] && mkdir -p "$(dirname "$marker")" 2>/dev/null && touch "$marker" 2>/dev/null; then
        echo ""
        echo "Enjoying this config? Star it: https://github.com/dustinlyons/nixos-config"
      fi
    '';
  };

  mkShellApp =
    {
      name,
      description,
      runtimeInputs ? [ ],
      text,
    }:
    let
      app = pkgs.writeShellApplication {
        inherit name text;
        runtimeInputs = [
          pkgs.coreutils
          pkgs.git
          pkgs.nix
        ]
        ++ runtimeInputs;
      };
    in
    {
      type = "app";
      program = "${app}/bin/${name}";
      meta = {
        inherit description;
      };
    };

  verifyApp = mkShellApp {
    name = "verify";
    description = "Verify git tracking, statix, deadnix, and dry-build the host configuration";
    runtimeInputs = with pkgs; [
      deadnix
      statix
    ];
    text = ''
      echo "==> Checking git tracking for .nix files..."
      ${checkUntrackedNix}

      echo "==> Linting with statix..."
      statix check . --ignore hardware-configuration.nix

      echo "==> Checking for unused bindings with deadnix..."
      deadnix --fail . --exclude ./hosts/nixos/hardware-configuration.nix

      echo "==> Dry-building ${buildTarget}..."
      nix --extra-experimental-features 'nix-command flakes' build --no-link "${buildTarget}"

      echo ""
      echo "OK: All verification checks passed for ${system}."
    '';
  };

  buildApp = mkShellApp {
    name = "build";
    description = "Dry-build the current platform system closure";
    text = ''
      ${checkUntrackedNix}
      echo "==> Building ${buildTarget}..."
      nix --extra-experimental-features 'nix-command flakes' build "${buildTarget}" -o result
      echo "Built: $(readlink -f result)"
    '';
  };

  diffApp = mkShellApp {
    name = "diff";
    description = "Dry-build and show nvd closure diff against /run/current-system";
    runtimeInputs = with pkgs; [ nvd ];
    text = ''
      ${checkUntrackedNix}
      tmpdir="$(mktemp -d)"
      trap 'rm -rf "$tmpdir"' EXIT

      echo "==> Building ${buildTarget} for diff..."
      nix --extra-experimental-features 'nix-command flakes' build "${buildTarget}" -o "$tmpdir/result"

      if [ -e /run/current-system ]; then
        echo "==> Closure diff (/run/current-system -> new build):"
        nvd diff /run/current-system "$tmpdir/result"
      else
        echo "No /run/current-system found (first-time installation). Built closure:"
        readlink -f "$tmpdir/result"
      fi
    '';
  };

  buildSwitchApp = mkShellApp {
    name = "build-switch";
    description = "Build, preview diff, and activate the new system generation";
    runtimeInputs = with pkgs; [ nvd ];
    text =
      if isDarwin then
        ''
          ${checkUntrackedNix}
          ${checkDeterminate}
          tmpdir="$(mktemp -d)"
          trap 'rm -rf "$tmpdir"' EXIT

          echo "==> Building ${buildTarget}..."
          nix --extra-experimental-features 'nix-command flakes' build "${buildTarget}" -o "$tmpdir/result"

          if [ -e /run/current-system ]; then
            echo "==> Changes to be applied:"
            nvd diff /run/current-system "$tmpdir/result" || true
          fi

          echo "==> Switching macOS generation..."
          if command -v darwin-rebuild >/dev/null 2>&1; then
            sudo darwin-rebuild switch --flake ".#${system}" "$@"
          else
            sudo "$tmpdir/result/sw/bin/darwin-rebuild" switch --flake ".#${system}" "$@"
          fi
          ${lib.getExe starMessage} || true
        ''
      else
        ''
          ${checkUntrackedNix}
          ${checkBootDisks}
          tmpdir="$(mktemp -d)"
          trap 'rm -rf "$tmpdir"' EXIT

          echo "==> Building ${buildTarget}..."
          nix --extra-experimental-features 'nix-command flakes' build "${buildTarget}" -o "$tmpdir/result"

          if [ -e /run/current-system ]; then
            echo "==> Changes to be applied:"
            nvd diff /run/current-system "$tmpdir/result" || true
          fi

          echo "==> Switching NixOS generation..."
          sudo nixos-rebuild switch --flake ".#${system}" "$@"
          ${lib.getExe starMessage} || true
        '';
  };

  rollbackApp = mkShellApp {
    name = "rollback";
    description = "Roll back to the previous macOS or NixOS generation";
    text =
      if isDarwin then
        ''
          echo "==> Rolling back macOS generation..."
          sudo darwin-rebuild switch --rollback
        ''
      else
        ''
          echo "==> Rolling back NixOS generation..."
          sudo nixos-rebuild switch --rollback
        '';
  };

  cleanApp = mkShellApp {
    name = "clean";
    description = "Garbage-collect old Nix generations and optimize the Nix store";
    text = ''
      days="''${1:-14d}"
      echo "==> Garbage-collecting Nix generations older than $days..."
      nix-collect-garbage --delete-older-than "$days"
      ${lib.optionalString isLinux ''
        if [ -e /etc/NIXOS ]; then
          sudo nix-collect-garbage --delete-older-than "$days"
        fi
      ''}
      echo "==> Optimizing Nix store..."
      nix store optimise
    '';
  };

  applyApp = mkShellApp {
    name = "apply";
    description = "Configure user.nix interactively or via flags";
    runtimeInputs =
      with pkgs;
      [
        gnugrep
        nixfmt
      ]
      ++ lib.optionals isLinux [ iproute2 ];
    text = ''
      if [ ! -f user.nix ]; then
        echo "ERROR: Run this command from the repository root (user.nix not found)." >&2
        exit 1
      fi

      username="$(whoami)"
      if [ "$username" = "root" ] || [ "$username" = "nixos" ]; then
        username="${userConfig.username}"
      fi
      full_name="$(git config --get user.name 2>/dev/null || echo "${userConfig.fullName}")"
      email="$(git config --get user.email 2>/dev/null || echo "${userConfig.email}")"
      darwin_host="${userConfig.hosts.darwin.hostname}"
      nixos_host="${userConfig.hosts.nixos.hostname}"
      interface="${userConfig.hosts.nixos.interface}"
      disk="${userConfig.hosts.nixos.disk}"
      timezone="${userConfig.hosts.nixos.timeZone}"
      desktop="${userConfig.features.desktop}"
      shell_choice="${userConfig.tools.shell}"
      multiplexer="${userConfig.tools.multiplexer}"
      packages="${lib.concatStringsSep "," (commonPackages ++ legacyTools)}"
      linux_packages="${lib.concatStringsSep "," (userPackages.linux or [ ])}"
      darwin_packages="${lib.concatStringsSep "," (userPackages.darwin or [ ])}"
      casks="${lib.concatStringsSep "," (userPackages.casks or [ ])}"
      secrets="${lib.boolToString userConfig.features.secrets}"
      docker="${lib.boolToString userConfig.features.docker}"
      manage_dock="${lib.boolToString userConfig.hosts.darwin.manageDock}"
      determinate_nix="${lib.boolToString (userConfig.hosts.darwin.determinateNix or false)}"
      ssh_keys_nix=${lib.escapeShellArg "[ ${lib.concatMapStringsSep " " lib.strings.escapeNixString (userConfig.sshKeys or [ ])} ]"}
      non_interactive=0

      ${lib.optionalString isLinux ''
        detected_iface="$(ip -o -4 route show to default 2>/dev/null | awk '{print $5}' | head -n1 || true)"
        if [ -n "$detected_iface" ]; then
          interface="$detected_iface"
        fi
      ''}

      ${lib.optionalString isDarwin ''
        detected_host="$(scutil --get LocalHostName 2>/dev/null || hostname -s || true)"
        if [ -n "$detected_host" ]; then
          darwin_host="$detected_host"
        fi
        if [ -e /usr/local/bin/determinate-nixd ]; then
          determinate_nix=true
        fi
      ''}

      while [ $# -gt 0 ]; do
        case "$1" in
          --username) username="$2"; shift 2 ;;
          --name) full_name="$2"; shift 2 ;;
          --email) email="$2"; shift 2 ;;
          --hostname)
            ${if isDarwin then ''darwin_host="$2"'' else ''nixos_host="$2"''}
            shift 2 ;;
          --interface) interface="$2"; shift 2 ;;
          --disk) disk="$2"; shift 2 ;;
          --timezone) timezone="$2"; shift 2 ;;
          --desktop) desktop="$2"; shift 2 ;;
          --shell) shell_choice="$2"; shift 2 ;;
          --multiplexer) multiplexer="$2"; shift 2 ;;
          --packages) packages="$2"; shift 2 ;;
          --linux-packages) linux_packages="$2"; shift 2 ;;
          --darwin-packages) darwin_packages="$2"; shift 2 ;;
          --casks) casks="$2"; shift 2 ;;
          --secrets) secrets="$2"; shift 2 ;;
          --yes|-y) non_interactive=1; shift ;;
          --help|-h)
            cat <<'EOF'
      Usage: nix run .#apply [options]

      Updates user.nix with your personal, host, and software selections.

      Options:
        --username <user>        System username
        --name <full name>       Git user.name
        --email <email>          Git user.email
        --hostname <host>        Hostname for current OS
        --interface <iface>      NixOS primary network interface
        --disk <disk>            NixOS boot disk (e.g. nvme0n1, sda)
        --timezone <tz>          NixOS timezone (e.g. America/New_York)
        --desktop <profile>      none | kde | gnome | hyprland | niri
        --shell <shell>          zsh | fish | nushell
        --multiplexer <mux>      tmux | zellij | none
        --packages <list|none>   Comma-separated nixpkgs names for macOS and NixOS
                                 (e.g. neovim,claude-code,ghostty,lazygit,ripgrep)
        --linux-packages <list|none>   NixOS-only nixpkgs names
        --darwin-packages <list|none>  macOS-only nixpkgs names
        --casks <list|none>      Homebrew casks (macOS)
        --secrets <bool>         true | false
        -y, --yes                Non-interactive mode (accept defaults/flags)
      EOF
            exit 0
            ;;
          *)
            echo "Unknown option: $1 (try --help)" >&2
            exit 1
            ;;
        esac
      done

      prompt_val() {
        local label="$1"
        local current="$2"
        local reply=""
        read -r -p "$label [$current]: " reply
        echo "''${reply:-$current}"
      }

      if [ "$non_interactive" -eq 0 ]; then
        echo "==> Configure user.nix (press Enter to keep default)"
        username="$(prompt_val "Username" "$username")"
        full_name="$(prompt_val "Full name (git)" "$full_name")"
        email="$(prompt_val "Email (git)" "$email")"
        ${
          if isDarwin then
            ''
              darwin_host="$(prompt_val "macOS hostname" "$darwin_host")"
            ''
          else
            ''
              nixos_host="$(prompt_val "NixOS hostname" "$nixos_host")"
              interface="$(prompt_val "Primary network interface" "$interface")"
              disk="$(prompt_val "Install boot disk (without /dev/)" "$disk")"
              timezone="$(prompt_val "Time zone" "$timezone")"
              desktop="$(prompt_val "NixOS desktop (none|kde|gnome|hyprland|niri)" "$desktop")"
            ''
        }
        shell_choice="$(prompt_val "Shell (zsh|fish|nushell)" "$shell_choice")"
        multiplexer="$(prompt_val "Multiplexer (tmux|zellij|none)" "$multiplexer")"
        packages="$(prompt_val "Packages for all machines (comma-separated nixpkgs names or 'none')" "${"packages:-none"}")"
      fi

      case "$desktop" in
        none|kde|gnome|hyprland|niri) ;;
        *)
          echo "ERROR: Invalid desktop '$desktop'. Expected: none, kde, gnome, hyprland, or niri." >&2
          exit 1
          ;;
      esac

      case "$shell_choice" in
        zsh|fish|nushell) ;;
        *)
          echo "ERROR: Invalid shell '$shell_choice'. Expected: zsh, fish, or nushell." >&2
          exit 1
          ;;
      esac

      case "$multiplexer" in
        tmux|zellij|none) ;;
        *)
          echo "ERROR: Invalid multiplexer '$multiplexer'. Expected: tmux, zellij, or none." >&2
          exit 1
          ;;
      esac

      for b in "$secrets" "$docker" "$manage_dock"; do
        if [ "$b" != "true" ] && [ "$b" != "false" ]; then
          echo "ERROR: Boolean flags must be 'true' or 'false' (got '$b')." >&2
          exit 1
        fi
      done

      format_nix_list() {
        local category="$1"
        local raw="$2"
        if [ -z "$raw" ] || [ "$raw" = "none" ]; then
          echo "[ ]"
          return 0
        fi
        local out="["
        local IFS=","
        for item in $raw; do
          item="$(echo "$item" | tr -d '[:space:]')"
          [ -z "$item" ] && continue
          case "$item" in
            *[!A-Za-z0-9._+-]*|-*)
              echo "ERROR: Invalid $category entry '$item'. Use a nixpkgs attribute name (letters, digits, . _ + -)." >&2
              exit 1
              ;;
          esac
          out="$out \"$item\""
        done
        echo "$out ]"
      }

      packages_nix="$(format_nix_list "packages" "$packages")"
      linux_packages_nix="$(format_nix_list "linux-packages" "$linux_packages")"
      darwin_packages_nix="$(format_nix_list "darwin-packages" "$darwin_packages")"
      casks_nix="$(format_nix_list "casks" "$casks")"

      darwin_system="${if isDarwin then system else userConfig.hosts.darwin.system}"
      nixos_system="${if isLinux then system else userConfig.hosts.nixos.system}"

      cat > user.nix <<EOF
      # Central configuration for your user, hosts, tools, packages, and optional features.
      # Edit this file directly, run \`nix run .#apply\`, or ask your coding agent to configure it.
      {
        username = "$username";
        fullName = "$full_name";
        email = "$email";

        # Public SSH keys authorized on NixOS hosts (e.g. "ssh-ed25519 AAAA...").
        sshKeys = $ssh_keys_nix;

        hosts = {
          darwin = {
            hostname = "$darwin_host";
            system = "$darwin_system";
            manageDock = $manage_dock;
            # true when Nix was installed with the Determinate installer.
            determinateNix = $determinate_nix;
          };

          nixos = {
            hostname = "$nixos_host";
            system = "$nixos_system";
            interface = "$interface";
            disk = "$disk";
            timeZone = "$timezone";
          };
        };

        tools = {
          shell = "$shell_choice";
          multiplexer = "$multiplexer";
        };

        packages = {
          common = $packages_nix;
          linux = $linux_packages_nix;
          darwin = $darwin_packages_nix;
          casks = $casks_nix;
        };

        features = {
          desktop = "$desktop";
          secrets = $secrets;
          docker = $docker;
        };
      }
      EOF

      nixfmt user.nix
      echo ""
      echo "Updated user.nix. Next step: git add user.nix && nix run .#verify"
    '';
  };

  keysApp = mkShellApp {
    name = "keys";
    description = "Create or verify SSH/agenix keys in ~/.ssh";
    runtimeInputs = with pkgs; [ openssh ];
    text = ''
      cmd="''${1:-help}"
      ssh_dir="$HOME/.ssh"
      mkdir -p "$ssh_dir"
      chmod 700 "$ssh_dir"

      case "$cmd" in
        create)
          for key in id_ed25519 id_ed25519_agenix; do
            target="$ssh_dir/$key"
            if [ -f "$target" ]; then
              echo "Exists: $target (skipping)"
            else
              echo "Generating $target..."
              ssh-keygen -t ed25519 -f "$target" -C "${userConfig.email}"
              chmod 600 "$target"
              chmod 644 "$target.pub"
            fi
          done
          echo ""
          echo "Public keys:"
          cat "$ssh_dir/id_ed25519.pub"
          cat "$ssh_dir/id_ed25519_agenix.pub"
          ;;
        check)
          missing=0
          for key in id_ed25519 id_ed25519_agenix; do
            if [ -f "$ssh_dir/$key" ]; then
              echo "OK: $ssh_dir/$key"
            else
              echo "MISSING: $ssh_dir/$key"
              missing=1
            fi
          done
          exit "$missing"
          ;;
        *)
          cat <<'EOF'
      Usage: nix run .#keys -- <command>

      Commands:
        create   Generate ~/.ssh/id_ed25519 and ~/.ssh/id_ed25519_agenix if missing
        check    Verify required SSH/agenix keys exist in ~/.ssh
      EOF
          ;;
      esac
    '';
  };

  installApp = mkShellApp {
    name = "install";
    description = "Partition disk with disko and install NixOS from the live ISO";
    text = ''
      if [ ! -e /etc/NIXOS ]; then
        echo "ERROR: nix run .#install must be run inside the NixOS live installer environment." >&2
        exit 1
      fi

      ${checkUntrackedNix}

      if [ -e hosts/nixos/hardware-configuration.nix ]; then
        echo "ERROR: hosts/nixos/hardware-configuration.nix describes an existing installation's disks." >&2
        echo "Remove it and stage the removal to install with the disko layout." >&2
        exit 1
      fi

      echo "WARNING: This will partition and erase /dev/${userConfig.hosts.nixos.disk} using disko"
      echo "and install NixOS for host '${userConfig.hosts.nixos.hostname}' (user: '${userConfig.username}')."
      read -r -p "Type 'ERASE ${userConfig.hosts.nixos.disk}' to continue: " confirm
      if [ "$confirm" != "ERASE ${userConfig.hosts.nixos.disk}" ]; then
        echo "Cancelled."
        exit 1
      fi

      echo "==> Running disko against hosts/nixos/disk-config.nix..."
      sudo nix --extra-experimental-features 'nix-command flakes' run \
        github:nix-community/disko -- --mode zap_create_mount ./hosts/nixos/disk-config.nix

      echo "==> Copying flake to /mnt/etc/nixos..."
      sudo mkdir -p /mnt/etc/nixos
      sudo cp -r . /mnt/etc/nixos
      sudo chown -R root:root /mnt/etc/nixos
      cd /mnt/etc/nixos

      echo "==> Running nixos-install --flake .#${system}..."
      sudo nixos-install --flake ".#${system}" "$@"
      sudo chmod -R 775 /mnt/etc/nixos

      echo ""
      echo "Installation complete!"
      echo "Next steps after reboot:"
      echo "  1. Log in as 'root' (press Ctrl-Alt-F2 at a graphical login screen if needed)."
      echo "  2. Set your user password: passwd ${userConfig.username}"
      echo "  3. Log in as '${userConfig.username}'."
      echo ""
      read -r -p "Reboot now? (y/N): " reboot_choice
      case "$reboot_choice" in
        y|Y|yes|YES) sudo reboot ;;
        *) echo "Reboot skipped. Run 'sudo reboot' when ready." ;;
      esac
    '';
  };

  testApp = mkShellApp {
    name = "test";
    description = "Run isolated integration tests for templates, apply, verify, keys, and the star message";
    runtimeInputs = with pkgs; [
      gnugrep
      gnused
    ];
    text = ''
      repo_root="$(pwd)"
      if [ ! -f "$repo_root/flake.nix" ] || [ ! -f "$repo_root/user.nix" ]; then
        echo "ERROR: Run nix run .#test from the repository root." >&2
        exit 1
      fi

      tmpdir="$(mktemp -d)"
      trap 'rm -rf "$tmpdir"' EXIT

      pass() { echo "  PASS: $1"; }
      fail() { echo "  FAIL: $1" >&2; exit 1; }

      echo "==> 1. Testing nix flake init (default & #starter templates)..."
      mkdir -p "$tmpdir/default-repo" "$tmpdir/starter-repo"
      (
        cd "$tmpdir/default-repo"
        nix --extra-experimental-features 'nix-command flakes' flake init -t "$repo_root" >/dev/null
        for required in AGENTS.md CLAUDE.md flake.nix user.nix lib/mkApps.nix .agents/skills/migrate-machine/SKILL.md; do
          [ -f "$required" ] || fail "default template missing $required"
        done
      )
      pass "default template initializes complete repository"

      (
        cd "$tmpdir/starter-repo"
        nix --extra-experimental-features 'nix-command flakes' flake init -t "$repo_root#starter" >/dev/null
        for required in AGENTS.md CLAUDE.md flake.nix user.nix; do
          [ -f "$required" ] || fail "#starter template missing $required"
        done
      )
      pass "#starter alias initializes complete repository"

      echo "==> 2. Testing apply CLI (valid flags + validation errors)..."
      (
        cd "$tmpdir/default-repo"
        git init -q
        git config user.name "Test Runner"
        git config user.email "test@example.com"
        test_key="ssh-ed25519 AAAATEST alice@example.com"
        sed -i "s|sshKeys = \[ \];|sshKeys = [ \"$test_key\" ];|" user.nix
        git add -A

        nix --extra-experimental-features 'nix-command flakes' run .#apply -- \
          --yes \
          --username "alice" \
          --name "Alice Example" \
          --email "alice@example.com" \
          --hostname "testbox" \
          --desktop "niri" \
          --shell "fish" \
          --multiplexer "zellij" \
          --packages "vim,neovim,emacs,claude-code,codex,antigravity,ghostty,lazygit,zoxide,python3Packages.pip" \
          --casks "raycast" >/dev/null

        actual_user="$(nix --extra-experimental-features 'nix-command flakes' eval --raw --file user.nix username)"
        actual_desktop="$(nix --extra-experimental-features 'nix-command flakes' eval --raw --file user.nix features.desktop)"
        actual_shell="$(nix --extra-experimental-features 'nix-command flakes' eval --raw --file user.nix tools.shell)"
        actual_mux="$(nix --extra-experimental-features 'nix-command flakes' eval --raw --file user.nix tools.multiplexer)"
        actual_packages="$(nix --extra-experimental-features 'nix-command flakes' eval --json --file user.nix packages.common)"
        actual_casks="$(nix --extra-experimental-features 'nix-command flakes' eval --json --file user.nix packages.casks)"

        actual_keys="$(nix --extra-experimental-features 'nix-command flakes' eval --json --file user.nix sshKeys)"

        [ "$actual_keys" = "[\"$test_key\"]" ] || fail "apply did not preserve sshKeys: $actual_keys"
        [ "$actual_user" = "alice" ] || fail "expected username=alice, got $actual_user"
        [ "$actual_desktop" = "niri" ] || fail "expected desktop=niri, got $actual_desktop"
        [ "$actual_shell" = "fish" ] || fail "expected shell=fish, got $actual_shell"
        [ "$actual_mux" = "zellij" ] || fail "expected multiplexer=zellij, got $actual_mux"
        [ "$actual_packages" = '["vim","neovim","emacs","claude-code","codex","antigravity","ghostty","lazygit","zoxide","python3Packages.pip"]' ] || fail "unexpected packages: $actual_packages"
        [ "$actual_casks" = '["raycast"]' ] || fail "unexpected casks: $actual_casks"

        if nix --extra-experimental-features 'nix-command flakes' run .#apply -- --yes --desktop "bogus-wm" >/dev/null 2>&1; then
          fail "apply accepted invalid --desktop value"
        fi

        if nix --extra-experimental-features 'nix-command flakes' run .#apply -- --yes --packages "not a package!" >/dev/null 2>&1; then
          fail "apply accepted invalid --packages value"
        fi

        if nix --extra-experimental-features 'nix-command flakes' run .#apply -- --yes --shell "csh" >/dev/null 2>&1; then
          fail "apply accepted invalid --shell value"
        fi
      )
      pass "apply updates user.nix cleanly and rejects invalid inputs"

      echo "==> 3. Testing verify catches untracked .nix files..."
      (
        cd "$tmpdir/default-repo"
        echo "{ }" > untracked-test.nix
        out=""
        if out="$(nix --extra-experimental-features 'nix-command flakes' run .#verify 2>&1)"; then
          fail "verify succeeded despite untracked .nix file"
        fi
        echo "$out" | grep -q "Untracked .nix files detected" || fail "verify did not report untracked .nix files"
        rm -f untracked-test.nix
      )
      pass "verify rejects untracked .nix files"

      echo "==> 4. Testing keys check in isolated HOME..."
      fake_home="$tmpdir/home"
      mkdir -p "$fake_home/.ssh"
      if HOME="$fake_home" nix --extra-experimental-features 'nix-command flakes' run "$repo_root#keys" -- check >/dev/null 2>&1; then
        fail "keys check passed when keys were missing"
      fi
      touch "$fake_home/.ssh/id_ed25519" "$fake_home/.ssh/id_ed25519_agenix"
      HOME="$fake_home" nix --extra-experimental-features 'nix-command flakes' run "$repo_root#keys" -- check >/dev/null
      pass "keys check detects missing and present keys accurately"

      echo "==> 5. Testing the build-switch star message prints only once..."
      star_home="$tmpdir/star-home"
      mkdir -p "$star_home"
      first="$(HOME="$star_home" ${lib.getExe starMessage})"
      second="$(HOME="$star_home" ${lib.getExe starMessage})"
      echo "$first" | grep -q "github.com/dustinlyons/nixos-config" || fail "star message did not print the first time"
      [ -z "$second" ] || fail "star message printed again: $second"
      touch "$tmpdir/not-a-directory"
      unwritable="$(HOME="$tmpdir/not-a-directory" ${lib.getExe starMessage})"
      [ -z "$unwritable" ] || fail "star message printed without recording that it was shown"
      pass "star message prints once and stays silent when it cannot be recorded"

      echo ""
      echo "OK: All integration tests passed."
    '';
  };
in
{
  verify = verifyApp;
  build = buildApp;
  diff = diffApp;
  build-switch = buildSwitchApp;
  apply = applyApp;
  rollback = rollbackApp;
  clean = cleanApp;
  keys = keysApp;
  test = testApp;
}
// lib.optionalAttrs isLinux {
  install = installApp;
}
