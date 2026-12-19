{
  pkgs,
  lib,
  userConfig,
  ...
}:

lib.mkIf (userConfig.features.desktop == "niri") {
  services.displayManager.sddm = {
    enable = true;
    wayland.enable = true;
  };

  programs.niri.enable = true;

  environment.sessionVariables.NIXOS_OZONE_WL = "1";

  environment.systemPackages = with pkgs; [
    alacritty
    fuzzel
    mako
    swaylock
    waybar
    wl-clipboard
    xwayland-satellite
  ];
}
