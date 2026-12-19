{
  pkgs,
  lib,
  userConfig,
  ...
}:

let
  validDesktops = [
    "none"
    "kde"
    "gnome"
    "hyprland"
    "niri"
  ];
  desktop = userConfig.features.desktop;
  hasDesktop = desktop != "none";
in
{
  imports = [
    ./kde.nix
    ./gnome.nix
    ./hyprland.nix
    ./niri.nix
  ];

  config = lib.mkMerge [
    {
      assertions = [
        {
          assertion = builtins.elem desktop validDesktops;
          message = "Invalid features.desktop '${desktop}' in user.nix. Expected one of: ${lib.concatStringsSep ", " validDesktops}.";
        }
      ];
    }
    (lib.mkIf hasDesktop {
      hardware.graphics.enable = true;
      programs.dconf.enable = true;

      # PipeWire audio stack
      security.rtkit.enable = true;
      services.pulseaudio.enable = false;
      services.pipewire = {
        enable = true;
        alsa.enable = true;
        alsa.support32Bit = true;
        pulse.enable = true;
      };

      fonts.packages = with pkgs; [
        jetbrains-mono
        noto-fonts
        noto-fonts-color-emoji
      ];
    })
  ];
}
