{
  pkgs,
  lib,
  userConfig,
}:

let
  # Core cross-platform CLI & developer tools installed on both macOS and NixOS.
  # Note: Tools configured by Home Manager (`git`, `vim`, `tmux`, `fzf`, `starship`, `direnv`)
  # are installed via `modules/shared/home-manager.nix` so their wrapped versions do not collide.
  basePackages = with pkgs; [
    # Core CLI utilities
    bat
    coreutils
    curl
    eza
    fd
    gh
    htop
    jq
    ripgrep
    tree
    unzip
    wget
    zip

    # Development & Nix tooling
    age
    deadnix
    difftastic
    nixfmt
    nvd
    openssh
    statix
  ];

  # Opt-in AI coding agents & agent-friendly dev tools (enabled via `features.aiTools = true` in user.nix).
  # For bleeding-edge releases ahead of nixpkgs, you can also add upstream flakes in flake.nix
  # (e.g. github:sadjow/claude-code-nix or github:jacopone/antigravity-nix).
  aiPackages = with pkgs; [
    claude-code
    codex
    opencode
  ];
in
basePackages ++ lib.optionals userConfig.features.aiTools aiPackages
