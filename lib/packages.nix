# Resolves the software lists in `user.nix` (`packages.*`) into concrete packages.
#
# This is the only place that turns names into packages. To install something, add its
# name to `packages` in user.nix; you should not need to edit this file.
#
# Returns:
#   packages  - list of derivations to install on the current platform
#   unknown   - requested names that do not exist in nixpkgs (reported by an assertion)
#   has       - `has "neovim"` is true when that name is selected on this platform
#   casks     - Homebrew casks (macOS only)
#   legacy    - entries still set via the deprecated `tools.editors/agents/terminals/cli`
{
  pkgs,
  lib,
  userConfig,
}:

let
  isDarwin = pkgs.stdenv.hostPlatform.isDarwin;

  selected = {
    common = [ ];
    linux = [ ];
    darwin = [ ];
    casks = [ ];
  }
  // (userConfig.packages or { });

  # Deprecated category lists from before `packages` existed; still honored with a warning.
  legacy = lib.concatMap (k: userConfig.tools.${k} or [ ]) [
    "editors"
    "agents"
    "terminals"
    "cli"
  ];

  names = lib.unique (
    selected.common ++ legacy ++ (if isDarwin then selected.darwin else selected.linux)
  );

  # Always installed. These are not user choices, so they do not appear in user.nix.
  # Do not add anything from `homeManagedNames` here (see AGENTS.md invariant 6).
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

  # Names whose nixpkgs attribute differs from the name users write, or differs by platform.
  aliases = {
    aider = pkgs.aider-chat;
    antigravity = pkgs.antigravity-cli;
    cursor = pkgs.code-cursor;
    ghostty = if isDarwin then pkgs.ghostty-bin else pkgs.ghostty;
    zed = pkgs.zed-editor;
  };

  # Names configured through Home Manager `programs.<name>` in modules/shared/home-manager.nix.
  # Home Manager installs the wrapped binary, so a raw package here would collide in buildEnv.
  # Selecting one of these names enables its Home Manager module instead of installing a package.
  homeManagedNames = [
    "atuin"
    "direnv"
    "emacs"
    "fzf"
    "git"
    "helix"
    "neovim"
    "starship"
    "tmux"
    "vim"
    "zellij"
    "zoxide"
  ];

  lookup = name: aliases.${name} or (lib.attrByPath (lib.splitString "." name) null pkgs);

  installable = builtins.filter (n: !(builtins.elem n homeManagedNames)) names;
in
{
  packages = lib.unique (
    basePackages ++ map lookup (builtins.filter (n: lookup n != null) installable)
  );
  unknown = builtins.filter (n: lookup n == null) installable;
  has = name: builtins.elem name names;
  inherit (selected) casks;
  inherit legacy;
}
