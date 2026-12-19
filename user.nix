# Central configuration for your user, hosts, and optional features.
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

  features = {
    # NixOS desktop environment profile:
    #   "none"     - Minimal CLI / server-friendly base (default)
    #   "kde"      - KDE Plasma 6 (Wayland)
    #   "gnome"    - GNOME (Wayland)
    #   "hyprland" - Hyprland dynamic tiling compositor (Wayland)
    #   "niri"     - Niri scrollable-tiling compositor (Wayland)
    desktop = "none";

    # Include AI coding agents and agent-friendly CLI tooling in modules/shared/packages.nix.
    aiTools = false;

    # Enable declarative secrets management with agenix (requires uncommenting the `secrets` input in flake.nix).
    secrets = false;

    # Enable Docker daemon on NixOS.
    docker = true;
  };
}
