{
  inputs,
  userConfig,
  ...
}:

let
  user = userConfig.username;
in
{
  home-manager = {
    useGlobalPkgs = true;
    useUserPackages = true;
    backupFileExtension = "hm-bak";
    extraSpecialArgs = {
      inherit inputs userConfig;
    };

    users.${user} =
      {
        config,
        pkgs,
        lib,
        ...
      }:
      {
        home = {
          enableNixpkgsReleaseCheck = false;
          inherit (import ../../lib/packages.nix { inherit pkgs lib userConfig; }) packages;
          file = import ../shared/files.nix {
            inherit
              config
              pkgs
              lib
              userConfig
              ;
          };
          stateVersion = "26.11";
        };

        programs = import ../shared/home-manager.nix {
          inherit
            config
            pkgs
            lib
            userConfig
            ;
        };
        manual.manpages.enable = false;
      };
  };
}
