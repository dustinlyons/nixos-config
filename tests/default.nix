# Pure Nix checks for the v2 framework (run via `nix flake check`).
{
  self,
  inputs,
  pkgs,
  lib,
}:

let
  baseUserConfig = import ../user.nix;

  evalNixos =
    overrides:
    let
      userConfig = lib.recursiveUpdate baseUserConfig overrides;
    in
    inputs.nixpkgs.lib.nixosSystem {
      system = "x86_64-linux";
      specialArgs = {
        inherit inputs userConfig;
      };
      modules = [
        inputs.disko.nixosModules.disko
        inputs.home-manager.nixosModules.home-manager
        inputs.agenix.nixosModules.default
        {
          home-manager = {
            useGlobalPkgs = true;
            useUserPackages = true;
            backupFileExtension = "hm-bak";
            extraSpecialArgs = {
              inherit inputs userConfig;
            };
            users.${userConfig.username} = import ../modules/nixos/home-manager.nix;
          };
        }
        ../hosts/nixos
      ];
    };

  evalDarwin =
    overrides:
    let
      userConfig = lib.recursiveUpdate baseUserConfig overrides;
    in
    inputs.darwin.lib.darwinSystem {
      system = "aarch64-darwin";
      specialArgs = {
        inherit inputs userConfig;
      };
      modules = [
        inputs.home-manager.darwinModules.home-manager
        inputs.nix-homebrew.darwinModules.nix-homebrew
        inputs.agenix.darwinModules.default
        {
          nix-homebrew = {
            enable = true;
            user = userConfig.username;
            taps = {
              "homebrew/homebrew-core" = inputs.homebrew-core;
              "homebrew/homebrew-cask" = inputs.homebrew-cask;
              "homebrew/homebrew-bundle" = inputs.homebrew-bundle;
            };
            mutableTaps = false;
            autoMigrate = true;
          };
        }
        ../hosts/darwin
      ];
    };

  failedAssertions = cfg: builtins.filter (a: !a.assertion) cfg.config.assertions;
  pkgBaseName = p: p.pname or (builtins.parseDrvName (p.name or "")).name;
  hasPackageNamed = pkgName: pkgList: builtins.any (p: pkgBaseName p == pkgName) pkgList;
  countPackagesNamed =
    pkgName: pkgList: builtins.length (builtins.filter (p: pkgBaseName p == pkgName) pkgList);

  # Evaluate all NixOS feature profiles + Darwin variants and verify invariants.
  nixosNone = evalNixos { };
  nixosKde = evalNixos {
    features = {
      desktop = "kde";
      aiTools = true;
    };
  };
  nixosGnome = evalNixos {
    features = {
      desktop = "gnome";
      aiTools = true;
    };
  };
  nixosHyprland = evalNixos {
    features = {
      desktop = "hyprland";
      aiTools = true;
    };
  };
  nixosNiri = evalNixos {
    features = {
      desktop = "niri";
      aiTools = true;
    };
  };
  nixosNoDocker = evalNixos { features.docker = false; };
  nixosInvalidDesktop = evalNixos { features.desktop = "invalid-wm"; };
  nixosMissingSecrets = evalNixos { features.secrets = true; };

  darwinDefault = evalDarwin { };
  darwinCustomized = evalDarwin {
    hosts.darwin.manageDock = true;
    features.aiTools = true;
  };
  darwinMissingSecrets = evalDarwin { features.secrets = true; };

  testCases = [
    # Default NixOS profile (desktop = "none", aiTools = false, docker = true, secrets = false)
    {
      name = "nixos-default-no-failed-assertions";
      pass = failedAssertions nixosNone == [ ];
    }
    {
      name = "nixos-default-no-desktop-pipewire";
      pass = !nixosNone.config.services.pipewire.enable;
    }
    {
      name = "nixos-default-docker-enabled";
      pass = nixosNone.config.virtualisation.docker.enable;
    }
    {
      name = "nixos-default-hm-backup-extension";
      pass = nixosNone.config.home-manager.backupFileExtension == "hm-bak";
    }
    {
      name = "nixos-default-ai-tools-disabled";
      pass =
        !(hasPackageNamed "claude-code" nixosNone.config.home-manager.users.user.home.packages)
        && !(hasPackageNamed "codex" nixosNone.config.home-manager.users.user.home.packages)
        && !(hasPackageNamed "opencode" nixosNone.config.home-manager.users.user.home.packages);
    }
    {
      name = "nixos-no-duplicate-vim-in-home-packages";
      pass = countPackagesNamed "vim" nixosNone.config.home-manager.users.user.home.packages == 1;
    }

    # NixOS desktop profiles + aiTools = true
    {
      name = "nixos-kde-enables-plasma6-and-pipewire";
      pass =
        failedAssertions nixosKde == [ ]
        && nixosKde.config.services.desktopManager.plasma6.enable
        && nixosKde.config.services.displayManager.sddm.wayland.enable
        && nixosKde.config.services.pipewire.enable;
    }
    {
      name = "nixos-kde-enables-ai-tools";
      pass =
        hasPackageNamed "claude-code" nixosKde.config.home-manager.users.user.home.packages
        && hasPackageNamed "codex" nixosKde.config.home-manager.users.user.home.packages
        && hasPackageNamed "opencode" nixosKde.config.home-manager.users.user.home.packages;
    }
    {
      name = "nixos-gnome-enables-gnome-and-gdm";
      pass =
        failedAssertions nixosGnome == [ ]
        && nixosGnome.config.services.desktopManager.gnome.enable
        && nixosGnome.config.services.displayManager.gdm.enable
        && nixosGnome.config.services.pipewire.enable;
    }
    {
      name = "nixos-hyprland-enables-hyprland-and-wayland";
      pass =
        failedAssertions nixosHyprland == [ ]
        && nixosHyprland.config.programs.hyprland.enable
        && nixosHyprland.config.services.displayManager.sddm.wayland.enable
        && nixosHyprland.config.services.pipewire.enable;
    }
    {
      name = "nixos-niri-enables-niri-and-wayland";
      pass =
        failedAssertions nixosNiri == [ ]
        && nixosNiri.config.programs.niri.enable
        && nixosNiri.config.services.displayManager.sddm.wayland.enable
        && nixosNiri.config.services.pipewire.enable;
    }
    {
      name = "nixos-docker-toggle-off";
      pass =
        !nixosNoDocker.config.virtualisation.docker.enable
        && !(builtins.elem "docker" nixosNoDocker.config.users.users.user.extraGroups);
    }

    # Negative assertion tests (invalid desktop, secrets without flake input)
    {
      name = "nixos-invalid-desktop-triggers-assertion";
      pass = builtins.any (a: lib.hasInfix "Invalid features.desktop 'invalid-wm'" a.message) (
        failedAssertions nixosInvalidDesktop
      );
    }
    {
      name = "nixos-secrets-without-input-triggers-assertion";
      pass = builtins.any (a: lib.hasInfix "features.secrets is enabled" a.message) (
        failedAssertions nixosMissingSecrets
      );
    }

    # Darwin profiles & invariants
    {
      name = "darwin-default-no-failed-assertions";
      pass = failedAssertions darwinDefault == [ ];
    }
    {
      name = "darwin-default-dock-opt-in-off";
      pass = !darwinDefault.config.local.dock.enable;
    }
    {
      name = "darwin-default-hm-backup-extension";
      pass = darwinDefault.config.home-manager.backupFileExtension == "hm-bak";
    }
    {
      name = "darwin-default-ai-tools-disabled";
      pass = !(hasPackageNamed "claude-code" darwinDefault.config.home-manager.users.user.home.packages);
    }
    {
      name = "darwin-customized-dock-and-ai-tools-enabled";
      pass =
        failedAssertions darwinCustomized == [ ]
        && darwinCustomized.config.local.dock.enable
        && hasPackageNamed "claude-code" darwinCustomized.config.home-manager.users.user.home.packages
        && hasPackageNamed "codex" darwinCustomized.config.home-manager.users.user.home.packages
        && hasPackageNamed "opencode" darwinCustomized.config.home-manager.users.user.home.packages;
    }
    {
      name = "darwin-secrets-without-input-triggers-assertion";
      pass = builtins.any (a: lib.hasInfix "features.secrets is enabled" a.message) (
        failedAssertions darwinMissingSecrets
      );
    }
  ];

  failedTests = builtins.filter (t: !t.pass) testCases;
  passedNames = lib.concatMapStringsSep "\n" (t: "PASS: ${t.name}") testCases;
  failedNames = lib.concatMapStringsSep ", " (t: t.name) failedTests;
in
{
  statix =
    pkgs.runCommand "check-statix"
      {
        nativeBuildInputs = [ pkgs.statix ];
      }
      ''
        statix check ${self}
        touch $out
      '';

  deadnix =
    pkgs.runCommand "check-deadnix"
      {
        nativeBuildInputs = [ pkgs.deadnix ];
      }
      ''
        deadnix --fail ${self}
        touch $out
      '';

  nixfmt =
    pkgs.runCommand "check-nixfmt"
      {
        nativeBuildInputs = [
          pkgs.findutils
          pkgs.nixfmt
        ];
      }
      ''
        find ${self} -name '*.nix' -exec nixfmt --check {} +
        touch $out
      '';

  eval-matrix =
    assert lib.assertMsg (failedTests == [ ]) "Failed Nix evaluation test(s): ${failedNames}";
    pkgs.runCommand "check-eval-matrix" { } ''
      cat > $out <<'EOF'
      ${passedNames}
      EOF
      cat $out
    '';

  agent-skills =
    pkgs.runCommand "check-agent-skills"
      {
        nativeBuildInputs = [ pkgs.gnugrep ];
      }
      ''
        set -euo pipefail
        root="${self}"

        for f in AGENTS.md CLAUDE.md; do
          test -s "$root/$f" || { echo "Missing or empty $f" >&2; exit 1; }
        done

        skill_count=0
        for skill_dir in "$root"/.agents/skills/*; do
          [ -d "$skill_dir" ] || continue
          skill_name="$(basename "$skill_dir")"
          skill_file="$skill_dir/SKILL.md"
          test -s "$skill_file" || { echo "Missing SKILL.md in $skill_dir" >&2; exit 1; }

          grep -qE "^name:[[:space:]]+$skill_name\$" "$skill_file" || {
            echo "Skill $skill_file missing matching 'name: $skill_name' frontmatter" >&2
            exit 1
          }
          grep -qE "^description:[[:space:]]+.+" "$skill_file" || {
            echo "Skill $skill_file missing 'description:' frontmatter" >&2
            exit 1
          }
          grep -q ".agents/skills/$skill_name/SKILL.md" "$root/AGENTS.md" || {
            echo "Skill $skill_name not referenced in AGENTS.md" >&2
            exit 1
          }
          grep -q ".agents/skills/$skill_name/SKILL.md" "$root/CLAUDE.md" || {
            echo "Skill $skill_name not referenced in CLAUDE.md" >&2
            exit 1
          }
          skill_count=$((skill_count + 1))
        done

        if [ "$skill_count" -lt 4 ]; then
          echo "Expected at least 4 bundled skills, found $skill_count" >&2
          exit 1
        fi

        echo "PASS: Verified AGENTS.md, CLAUDE.md, and $skill_count bundled skills." > $out
      '';
}
