{
  lib,
  userConfig,
  ...
}:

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
  validEditors = [
    "vim"
    "neovim"
    "emacs"
    "helix"
    "vscode"
    "zed"
    "cursor"
    "antigravity-ide"
  ];
  validAgents = [
    "claude-code"
    "codex"
    "antigravity"
    "opencode"
    "aider"
  ];
  validTerminals = [
    "ghostty"
    "alacritty"
    "kitty"
    "wezterm"
  ];
  validCli = [
    "lazygit"
    "jujutsu"
    "zoxide"
    "atuin"
  ];

  invalidIn = valid: chosen: builtins.filter (x: !(builtins.elem x valid)) chosen;
  badEditors = invalidIn validEditors userConfig.tools.editors;
  badAgents = invalidIn validAgents userConfig.tools.agents;
  badTerminals = invalidIn validTerminals userConfig.tools.terminals;
  badCli = invalidIn validCli userConfig.tools.cli;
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
      assertion = badEditors == [ ];
      message = "Invalid tools.editors entry in user.nix: ${lib.concatStringsSep ", " badEditors}. Expected subset of: ${lib.concatStringsSep ", " validEditors}.";
    }
    {
      assertion = badAgents == [ ];
      message = "Invalid tools.agents entry in user.nix: ${lib.concatStringsSep ", " badAgents}. Expected subset of: ${lib.concatStringsSep ", " validAgents}.";
    }
    {
      assertion = badTerminals == [ ];
      message = "Invalid tools.terminals entry in user.nix: ${lib.concatStringsSep ", " badTerminals}. Expected subset of: ${lib.concatStringsSep ", " validTerminals}.";
    }
    {
      assertion = badCli == [ ];
      message = "Invalid tools.cli entry in user.nix: ${lib.concatStringsSep ", " badCli}. Expected subset of: ${lib.concatStringsSep ", " validCli}.";
    }
  ];

  nixpkgs = {
    config = {
      allowUnfree = true;
    };
    overlays = autoOverlays;
  };
}
