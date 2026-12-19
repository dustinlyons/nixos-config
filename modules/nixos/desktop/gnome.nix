{
  lib,
  userConfig,
  ...
}:

lib.mkIf (userConfig.features.desktop == "gnome") {
  services.displayManager.gdm.enable = true;
  services.desktopManager.gnome.enable = true;
}
