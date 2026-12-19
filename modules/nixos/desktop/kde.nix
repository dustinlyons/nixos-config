{
  lib,
  userConfig,
  ...
}:

lib.mkIf (userConfig.features.desktop == "kde") {
  services.displayManager.sddm = {
    enable = true;
    wayland.enable = true;
  };
  services.desktopManager.plasma6.enable = true;
}
