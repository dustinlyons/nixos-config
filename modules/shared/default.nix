{ lib, ... }:

let
  overlaysPath = ../../overlays;
  overlayEntries = builtins.readDir overlaysPath;
  autoOverlays = lib.pipe overlayEntries [
    (lib.filterAttrs (
      name: type:
      (type == "regular" && lib.hasSuffix ".nix" name)
      || (type == "directory" && builtins.pathExists (overlaysPath + "/${name}/default.nix"))
    ))
    builtins.attrNames
    (builtins.sort builtins.lessThan)
    (map (name: import (overlaysPath + "/${name}")))
  ];
in
{
  nixpkgs = {
    config = {
      allowUnfree = true;
    };
    overlays = autoOverlays;
  };
}
