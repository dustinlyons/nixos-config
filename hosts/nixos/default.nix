{
  pkgs,
  lib,
  userConfig,
  ...
}:

let
  user = userConfig.username;
  shellPkg =
    {
      inherit (pkgs) zsh fish nushell;
    }
    .${userConfig.tools.shell};
in
{
  # A machine that already runs NixOS keeps its own disks: copy its
  # /etc/nixos/hardware-configuration.nix next to this file and it replaces the disko layout,
  # which only matches disks formatted by `nix run .#install`.
  imports = [
    (
      if builtins.pathExists ./hardware-configuration.nix then
        ./hardware-configuration.nix
      else
        ./disk-config.nix
    )
    ../../modules/shared
    ../../modules/shared/secrets.nix
    ../../modules/nixos
    ../../modules/nixos/desktop
  ];

  # Bootloader (UEFI systemd-boot)
  boot = {
    loader = {
      systemd-boot = {
        enable = true;
        configurationLimit = 20;
      };
      efi.canTouchEfiVariables = true;
    };
    initrd.availableKernelModules = [
      "xhci_pci"
      "ahci"
      "nvme"
      "usbhid"
      "usb_storage"
      "sd_mod"
    ];
    kernelPackages = pkgs.linuxPackages_latest;
  };

  networking = {
    hostName = userConfig.hosts.nixos.hostname;
    networkmanager.enable = true;
  };

  time.timeZone = userConfig.hosts.nixos.timeZone;

  nix = {
    settings = {
      experimental-features = [
        "nix-command"
        "flakes"
      ];
      auto-optimise-store = true;
      allowed-users = [ user ];
      trusted-users = [
        "@wheel"
        user
      ];
      substituters = [
        "https://cache.nixos.org"
        "https://nix-community.cachix.org"
      ];
      trusted-public-keys = [
        "cache.nixos.org-1:6NCHdD59X431o0gWypbMrAURkbJ16ZPMQFGspcDShjY="
        "nix-community.cachix.org-1:mB9FSh9qf2dCimDSUo8Zy7bkq5CX+/rkCWyvRCYg3Fs="
      ];
    };

    gc = {
      automatic = true;
      dates = "weekly";
      options = "--delete-older-than 30d";
    };
  };

  programs.zsh.enable = userConfig.tools.shell == "zsh";
  programs.fish.enable = userConfig.tools.shell == "fish";

  users.users.${user} = {
    isNormalUser = true;
    description = userConfig.fullName;
    shell = shellPkg;
    extraGroups = [
      "wheel"
      "networkmanager"
    ]
    ++ lib.optionals userConfig.features.docker [ "docker" ];
    openssh.authorizedKeys.keys = userConfig.sshKeys;
  };

  environment.systemPackages = with pkgs; [
    git
    vim
  ];

  system.stateVersion = "26.11";
}
