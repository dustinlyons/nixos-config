{
  description = "General Purpose Configuration for macOS and NixOS";
  inputs = {
    nixpkgs.url = "github:nixos/nixpkgs/nixos-unstable";
    flake-utils.url = "github:numtide/flake-utils";
    home-manager.url = "github:nix-community/home-manager";
    agenix.url = "github:ryantm/agenix";
    claude-desktop = {
      url = "github:k3d3/claude-desktop-linux-flake";
      inputs = {
        nixpkgs.follows = "nixpkgs";
        flake-utils.follows = "flake-utils";
      };
    };
    claude-code = {
      url = "github:sadjow/claude-code-nix";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    antigravity-nix = {
      url = "github:jacopone/antigravity-nix";
      inputs.nixpkgs.follows = "nixpkgs";
      inputs.flake-utils.follows = "flake-utils";
    };
    plasma-manager = {
      url = "github:nix-community/plasma-manager";
      inputs.nixpkgs.follows = "nixpkgs";
      inputs.home-manager.follows = "home-manager";
    };
    darwin = {
      url = "github:LnL7/nix-darwin/master";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    nix-homebrew = {
      url = "github:zhaofengli-wip/nix-homebrew";
    };
    homebrew-bundle = {
      url = "github:homebrew/homebrew-bundle";
      flake = false;
    };
    homebrew-core = {
      url = "github:homebrew/homebrew-core";
      flake = false;
    };
    homebrew-cask = {
      url = "github:homebrew/homebrew-cask";
      flake = false;
    };
    disko = {
      url = "github:nix-community/disko";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    secrets = {
      url = "git+ssh://git@github.com/dustinlyons/nix-secrets.git";
      flake = false;
    };
    claude-config = {
      url = "git+ssh://git@github.com/dustinlyons/claude-config.git";
      flake = false;
    };
    chaotic = {
      url = "github:chaotic-cx/nyx/nyxpkgs-unstable";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    emacs-overlay = {
      url = "github:nix-community/emacs-overlay";
      inputs.nixpkgs.follows = "nixpkgs";
    };
  };
  outputs = { self, darwin, claude-desktop, claude-code, antigravity-nix, emacs-overlay, nix-homebrew, homebrew-bundle, homebrew-core, homebrew-cask, home-manager, plasma-manager, nixpkgs, flake-utils, disko, agenix, secrets, claude-config, chaotic } @inputs:
    let
      user = "dustin";
      linuxSystems = [ "x86_64-linux" "aarch64-linux" ];
      darwinSystems = [ "aarch64-darwin" "x86_64-darwin" ];
      forAllSystems = f: nixpkgs.lib.genAttrs (linuxSystems ++ darwinSystems) f;
      devShell = system: let pkgs = nixpkgs.legacyPackages.${system}; in {
        default = with pkgs; mkShell {
          nativeBuildInputs = with pkgs; [ bashInteractive git age age-plugin-yubikey nixos-anywhere ];
          shellHook = with pkgs; ''
            export EDITOR=vim
          '';
        };
      };
      mkApp = scriptName: system:
        let
          pkgs = nixpkgs.legacyPackages.${system};
          isLinux = pkgs.stdenv.hostPlatform.isLinux;
          askpass = pkgs.writeShellScript "nixos-sudo-askpass" ''
            export XDG_RUNTIME_DIR="''${XDG_RUNTIME_DIR:-/run/user/$(id -u)}"
            if [ -z "''${WAYLAND_DISPLAY:-}" ]; then
              for sock in "$XDG_RUNTIME_DIR"/wayland-*; do
                case "$sock" in
                  *.lock) continue ;;
                  *) [ -S "$sock" ] && export WAYLAND_DISPLAY="$(basename "$sock")" && break ;;
                esac
              done
            fi
            export DISPLAY="''${DISPLAY:-:0}"
            export DBUS_SESSION_BUS_ADDRESS="''${DBUS_SESSION_BUS_ADDRESS:-unix:path=$XDG_RUNTIME_DIR/bus}"
            exec ${pkgs.kdePackages.ksshaskpass}/bin/ksshaskpass "$@"
          '';
        in {
          type = "app";
          program = "${(pkgs.writeScriptBin scriptName ''
            #!/usr/bin/env bash
            # /run/wrappers/bin first so sudo is NixOS's setuid wrapper, not the
            # non-setuid store binary in /run/current-system/sw/bin.
            PATH=/run/wrappers/bin:${pkgs.git}/bin:$PATH
            ${nixpkgs.lib.optionalString isLinux ''export SUDO_ASKPASS="''${SUDO_ASKPASS:-${askpass}}"''}
            echo "Running ${scriptName} for ${system}"
            exec ${self}/apps/${system}/${scriptName} "$@"
          '')}/bin/${scriptName}";
        };
      mkLinuxApps = system: {
        "apply" = mkApp "apply" system;
        "build-switch" = mkApp "build-switch" system;
        "build-switch-emacs" = mkApp "build-switch-emacs" system;
        "clean" = mkApp "clean" system;
        "copy-keys" = mkApp "copy-keys" system;
        "create-keys" = mkApp "create-keys" system;
        "check-keys" = mkApp "check-keys" system;
        "install" = mkApp "install" system;
        "install-with-secrets" = mkApp "install-with-secrets" system;
      } // nixpkgs.lib.optionalAttrs (system == "x86_64-linux") {
        "install-dell-laptop" = mkApp "install-dell-laptop" system;
      };
      mkDarwinApps = system: {
        "apply" = mkApp "apply" system;
        "build" = mkApp "build" system;
        "build-switch" = mkApp "build-switch" system;
        "clean" = mkApp "clean" system;
        "copy-keys" = mkApp "copy-keys" system;
        "create-keys" = mkApp "create-keys" system;
        "check-keys" = mkApp "check-keys" system;
        "rollback" = mkApp "rollback" system;
      };
      mkNixosHost = { system ? "x86_64-linux", hostModule }:
        nixpkgs.lib.nixosSystem {
          inherit system;
          specialArgs = inputs // { inherit user; };
          modules = [
            disko.nixosModules.disko
            chaotic.nixosModules.default
            home-manager.nixosModules.home-manager
            {
              home-manager = {
                sharedModules = [ plasma-manager.homeModules.plasma-manager ];
                useGlobalPkgs = true;
                useUserPackages = true;
                # Move a pre-existing dotfile aside rather than aborting the
                # whole switch when home-manager wants to write over it.
                backupFileExtension = "hm-bak";
                users.${user} = { config, pkgs, lib, ... }:
                  import ./modules/nixos/home-manager.nix { inherit config pkgs lib inputs; };
              };
            }
            hostModule
          ];
        };
      felixHost = mkNixosHost { hostModule = ./hosts/nixos/felix; };
    in
    {
      templates = {
        starter = {
          path = ./templates/starter;
          description = "Starter configuration without secrets";
        };
        starter-with-secrets = {
          path = ./templates/starter-with-secrets;
          description = "Starter configuration with secrets";
        };
      };
      devShells = forAllSystems devShell;
      apps = nixpkgs.lib.genAttrs linuxSystems mkLinuxApps // nixpkgs.lib.genAttrs darwinSystems mkDarwinApps;
      darwinConfigurations = nixpkgs.lib.genAttrs darwinSystems (system:
        darwin.lib.darwinSystem {
          inherit system;
          specialArgs = inputs // { inherit user; };
          modules = [
            home-manager.darwinModules.home-manager
            nix-homebrew.darwinModules.nix-homebrew
            {
              nix-homebrew = {
                inherit user;
                enable = true;
                taps = {
                  "homebrew/homebrew-core" = homebrew-core;
                  "homebrew/homebrew-cask" = homebrew-cask;
                  "homebrew/homebrew-bundle" = homebrew-bundle;
                };
                mutableTaps = false;
                autoMigrate = true;
              };
            }
            ./hosts/darwin
          ];
        }
      );
      nixosConfigurations = {
        # Named host configurations
        felix = felixHost;
        dell-laptop = mkNixosHost { hostModule = ./hosts/nixos/dell-laptop; };
        dell-laptop-vm = mkNixosHost { hostModule = ./hosts/nixos/dell-laptop/vm.nix; };
        garfield = mkNixosHost { hostModule = ./hosts/nixos/garfield; };

        # Legacy platform-keyed aliases (kept for scripts/docs targeting .#x86_64-linux)
        x86_64-linux = felixHost;
        aarch64-linux = mkNixosHost {
          system = "aarch64-linux";
          hostModule = ./hosts/nixos/dell-laptop;
        };
      };
    };
}
