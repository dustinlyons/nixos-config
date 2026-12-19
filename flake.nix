{
  description = "Agent-Ready Nix Configuration Framework for macOS and NixOS";

  inputs = {
    nixpkgs.url = "github:nixos/nixpkgs/nixos-unstable";

    home-manager = {
      url = "github:nix-community/home-manager";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    darwin = {
      url = "github:LnL7/nix-darwin/master";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    nix-homebrew.url = "github:zhaofengli-wip/nix-homebrew";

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

    agenix = {
      url = "github:ryantm/agenix";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    # Optional: Uncomment when enabling `features.secrets = true` in user.nix
    # (or ask your coding agent to run the `setup-secrets` skill).
    # secrets = {
    #   url = "git+ssh://git@github.com/<your-github-user>/nix-secrets.git";
    #   flake = false;
    # };
  };

  outputs =
    {
      self,
      nixpkgs,
      home-manager,
      darwin,
      nix-homebrew,
      homebrew-bundle,
      homebrew-core,
      homebrew-cask,
      disko,
      agenix,
      ...
    }@inputs:
    let
      userConfig = import ./user.nix;

      linuxSystems = [
        "x86_64-linux"
        "aarch64-linux"
      ];
      darwinSystems = [
        "aarch64-darwin"
      ];
      allSystems = linuxSystems ++ darwinSystems;
      forAllSystems = nixpkgs.lib.genAttrs allSystems;

      mkDarwinHost =
        {
          system,
          extraModules ? [ ],
        }:
        darwin.lib.darwinSystem {
          inherit system;
          specialArgs = {
            inherit inputs userConfig;
          };
          modules = [
            home-manager.darwinModules.home-manager
            nix-homebrew.darwinModules.nix-homebrew
            agenix.darwinModules.default
            {
              nix-homebrew = {
                enable = true;
                user = userConfig.username;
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
          ]
          ++ extraModules;
        };

      mkNixosHost =
        {
          system,
          extraModules ? [ ],
        }:
        nixpkgs.lib.nixosSystem {
          inherit system;
          specialArgs = {
            inherit inputs userConfig;
          };
          modules = [
            disko.nixosModules.disko
            home-manager.nixosModules.home-manager
            agenix.nixosModules.default
            {
              home-manager = {
                useGlobalPkgs = true;
                useUserPackages = true;
                backupFileExtension = "hm-bak";
                extraSpecialArgs = {
                  inherit inputs userConfig;
                };
                users.${userConfig.username} = import ./modules/nixos/home-manager.nix;
              };
            }
            ./hosts/nixos
          ]
          ++ extraModules;
        };

      darwinHostsByArch = nixpkgs.lib.genAttrs darwinSystems (system: mkDarwinHost { inherit system; });
      nixosHostsByArch = nixpkgs.lib.genAttrs linuxSystems (system: mkNixosHost { inherit system; });
    in
    {
      # Single-source template: `nix flake init -t github:dustinlyons/nixos-config`
      # (with `#starter` kept as a zero-duplication backwards-compatible alias).
      templates = rec {
        default = {
          path = ./.;
          description = "Agent-ready Nix configuration framework for macOS and NixOS";
        };
        starter = default;
      };

      formatter = forAllSystems (
        system:
        let
          pkgs = nixpkgs.legacyPackages.${system};
        in
        pkgs.writeShellApplication {
          name = "nixfmt-tree";
          runtimeInputs = [
            pkgs.findutils
            pkgs.nixfmt
          ];
          text = ''
            if [ "$#" -gt 0 ]; then
              exec nixfmt "$@"
            fi
            find . -name '*.nix' -not -path './.git/*' -exec nixfmt {} +
          '';
        }
      );

      devShells = forAllSystems (
        system:
        let
          pkgs = nixpkgs.legacyPackages.${system};
        in
        {
          default = pkgs.mkShell {
            packages = with pkgs; [
              age
              deadnix
              git
              nixfmt
              nvd
              statix
            ];
          };
        }
      );

      apps = forAllSystems (
        system:
        import ./lib/mkApps.nix {
          inherit system userConfig;
          inherit (nixpkgs) lib;
          pkgs = nixpkgs.legacyPackages.${system};
        }
      );

      checks = forAllSystems (
        system:
        import ./lib/mkChecks.nix {
          inherit self inputs;
          inherit (nixpkgs) lib;
          pkgs = nixpkgs.legacyPackages.${system};
        }
      );

      darwinConfigurations = darwinHostsByArch // {
        ${userConfig.hosts.darwin.hostname} = darwinHostsByArch.${userConfig.hosts.darwin.system};
      };

      nixosConfigurations = nixosHostsByArch // {
        ${userConfig.hosts.nixos.hostname} = nixosHostsByArch.${userConfig.hosts.nixos.system};
      };
    };
}
