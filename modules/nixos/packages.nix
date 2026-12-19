{
  pkgs,
  lib,
  userConfig,
  ...
}:

let
  sharedPackages = import ../shared/packages.nix { inherit pkgs lib userConfig; };
in
sharedPackages
++ (with pkgs; [
  # Add Linux-specific nixpkgs packages here:
  pciutils
  usbutils
])
