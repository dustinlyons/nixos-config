{ config, lib, pkgs, antigravity-nix, claude-code, emacs-overlay, ... }:

{
  options.workstation.cider.enable = lib.mkEnableOption "Cider Apple Music client (fetched from garfield LAN AppImage host)";

  config = {
    nixpkgs = {
      config = {
        allowUnfree = true;
        #cudaSupport = true;
        #cudaCapabilities = ["8.0"];
        allowBroken = true;
        allowInsecure = false;
        allowUnsupportedSystem = true;
      };

      overlays =
        # Apply each overlay found in the /overlays directory
        let
          path = ../../overlays;
          hostname =
            if (config.networking.hostName or null) == null
            then ""
            else config.networking.hostName;
          excludeForHost = {
            "garfield" = [ "obsidian-appimage.nix" "curseforge-appimage.nix" "eden-appimage.nix" ];
          };
          excludedFiles =
            (excludeForHost.${hostname} or [ ])
            ++ lib.optionals (!config.workstation.cider.enable) [ "cider-appimage.nix" ];
        in with builtins;
        map (n: import (path + ("/" + n)))
            (filter (n:
              (match ".*\\.nix" n != null ||
               pathExists (path + ("/" + n + "/default.nix")))
              && !(elem n excludedFiles))
                    (attrNames (readDir path)))

        ++ [
          emacs-overlay.overlays.default
          claude-code.overlays.default
          antigravity-nix.overlays.default
        ];
    };
  };
}
