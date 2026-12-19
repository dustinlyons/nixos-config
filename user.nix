# Central configuration for your user, hosts, tools, and optional features.
# Edit this file directly, run `nix run .#apply`, or ask your coding agent to configure it.
{
  username = "user";
  fullName = "Your Name";
  email = "you@example.com";

  # Public SSH keys authorized on NixOS hosts (e.g. "ssh-ed25519 AAAA...").
  sshKeys = [ ];

  hosts = {
    darwin = {
      hostname = "macbook";
      # Architecture for the named host alias ("aarch64-darwin"; Intel Macs require nixpkgs-26.05-darwin).
      system = "aarch64-darwin";
      # Set to true to let Nix declaratively manage your macOS Dock entries in modules/darwin/default.nix.
      manageDock = false;
    };

    nixos = {
      hostname = "nixos";
      # Default architecture for the named host alias ("x86_64-linux" or "aarch64-linux").
      system = "x86_64-linux";
      # Primary network interface (used if you enable per-interface DHCP; NetworkManager is on by default).
      interface = "eth0";
      # Target disk for `nix run .#install` (disko), e.g. "nvme0n1" or "sda" (without /dev/).
      disk = "nvme0n1";
      timeZone = "America/New_York";
    };
  };

  # Pick the tools you want installed and configured (empty list [] = none).
  tools = {
    # Shell: "zsh" | "fish" | "nushell"
    shell = "zsh";

    # Terminal multiplexer: "tmux" | "zellij" | "none"
    multiplexer = "tmux";

    # Editors & IDEs:
    #   "vim" | "neovim" | "emacs" | "helix" | "vscode" | "zed" | "cursor" | "antigravity-ide"
    editors = [ "vim" ];

    # Coding agents:
    #   "claude-code" | "codex" | "antigravity" | "opencode" | "aider"
    agents = [ ];

    # Terminals:
    #   "ghostty" | "alacritty" | "kitty" | "wezterm"
    terminals = [ ];

    # Extra CLI power tools:
    #   "lazygit" | "jujutsu" | "zoxide" | "atuin"
    cli = [ ];
  };

  features = {
    # NixOS desktop environment profile:
    #   "none"     - Minimal CLI / server-friendly base (default)
    #   "kde"      - KDE Plasma 6 (Wayland)
    #   "gnome"    - GNOME (Wayland)
    #   "hyprland" - Hyprland dynamic tiling compositor (Wayland)
    #   "niri"     - Niri scrollable-tiling compositor (Wayland)
    desktop = "none";

    # Enable declarative secrets management with agenix (requires uncommenting the `secrets` input in flake.nix).
    secrets = false;

    # Enable Docker daemon on NixOS.
    docker = true;
  };
}
