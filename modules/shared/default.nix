{
  pkgs,
  lib,
  userConfig,
  ...
}:

let
  resolved = import ../../lib/packages.nix { inherit pkgs lib userConfig; };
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

  validShells = [
    "zsh"
    "fish"
    "nushell"
  ];
  validMultiplexers = [
    "tmux"
    "zellij"
    "none"
  ];
in
{
  assertions = [
    {
      assertion = builtins.elem userConfig.tools.shell validShells;
      message = "Invalid tools.shell '${userConfig.tools.shell}' in user.nix. Expected one of: ${lib.concatStringsSep ", " validShells}.";
    }
    {
      assertion = builtins.elem userConfig.tools.multiplexer validMultiplexers;
      message = "Invalid tools.multiplexer '${userConfig.tools.multiplexer}' in user.nix. Expected one of: ${lib.concatStringsSep ", " validMultiplexers}.";
    }
    {
      assertion = resolved.unknown == [ ];
      message = "Unknown package name(s) in user.nix packages: ${lib.concatStringsSep ", " resolved.unknown}. Use a nixpkgs attribute name (search with `nix search nixpkgs <term>`).";
    }
  ];

  warnings = lib.optional (resolved.legacy != [ ]) ''
    user.nix sets tools.editors/agents/terminals/cli, which is deprecated. Move these names into packages.common: ${lib.concatStringsSep ", " resolved.legacy}.
  '';

  nixpkgs = {
    config = {
      allowUnfree = true;
    };
    overlays = autoOverlays;
  };
}
