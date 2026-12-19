{
  pkgs,
  lib,
  userConfig,
  ...
}:

lib.mkIf (userConfig.features.desktop == "hyprland") {
  services.displayManager.sddm = {
    enable = true;
    wayland.enable = true;
  };

  programs.hyprland = {
    enable = true;
    xwayland.enable = true;
  };

  environment.sessionVariables.NIXOS_OZONE_WL = "1";

  environment.systemPackages = with pkgs; [
    alacritty
    grim
    mako
    slurp
    waybar
    wl-clipboard
    wofi
  ];
}
