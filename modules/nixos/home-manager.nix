{
  config,
  pkgs,
  lib,
  userConfig,
  ...
}:

{
  home = {
    enableNixpkgsReleaseCheck = false;
    packages = import ./packages.nix { inherit pkgs lib userConfig; };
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
}
