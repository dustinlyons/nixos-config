{
  pkgs,
  lib,
  userConfig,
}:

let
  inherit (userConfig) tools;
  isDarwin = pkgs.stdenv.hostPlatform.isDarwin;

  # Core cross-platform CLI & developer tools installed on both macOS and NixOS.
  # Note: Tools configured by Home Manager (`git`, `vim`, `neovim`, `emacs`, `helix`,
  # `tmux`, `zellij`, `fzf`, `starship`, `direnv`, `zoxide`, `atuin`) are managed in
  # `modules/shared/home-manager.nix` so wrapped binaries do not collide.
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

  # GUI editors / IDEs (CLI editors like vim, neovim, emacs, helix live in home-manager.nix)
  editorPackages = {
    inherit (pkgs) vscode antigravity-ide;
    zed = pkgs.zed-editor;
    cursor = pkgs.code-cursor;
  };

  # Coding agents selected via `tools.agents` in user.nix
  agentPackages = {
    inherit (pkgs) claude-code codex opencode;
    antigravity = pkgs.antigravity-cli;
    aider = pkgs.aider-chat;
  };

  # Terminals selected via `tools.terminals` in user.nix
  terminalPackages = {
    inherit (pkgs) alacritty kitty wezterm;
    ghostty = if isDarwin then pkgs.ghostty-bin else pkgs.ghostty;
  };

  # Extra CLI tools without a required Home Manager shell hook (`zoxide` & `atuin` live in home-manager.nix)
  cliPackages = {
    inherit (pkgs) lazygit jujutsu;
  };

  pick = mapping: names: lib.concatMap (n: lib.optional (mapping ? ${n}) mapping.${n}) names;
in
basePackages
++ (pick editorPackages tools.editors)
++ (pick agentPackages tools.agents)
++ (pick terminalPackages tools.terminals)
++ (pick cliPackages tools.cli)
