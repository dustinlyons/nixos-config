{ config, lib, pkgs, ... }:

# Portable Dell laptop workstation (`dell-laptop`):
#   - Inherits the shared KDE Plasma 6 + Wayland + Emacs + dev toolchain baseline
#     from modules/nixos/workstation.nix
#   - Declarative Disko layout: 2 GB /boot, LUKS2 root, encrypted hibernation swap
#   - Installable from an empty disk via `nixos-anywhere --flake .#dell-laptop`
#   - Zero LAN-only build dependencies (Cider disabled; Obsidian fetched from GitHub)
#   - No desktop-only hardware (RX 9070 EDID, /mnt/windows) or always-on servers
{
  imports = [
    ../../../modules/nixos/workstation.nix
    ./disk-config.nix
  ];

  networking.hostName = "dell-laptop";

  # Off-LAN safe: do not pull Cider from garfield's LAN AppImage server.
  workstation.cider.enable = false;

  boot = {
    loader.systemd-boot = {
      # 2 GB /boot comfortably fits 10+ generations for clean rollbacks.
      configurationLimit = 10;
    };

    # Include NVMe, Thunderbolt, USB/SD, and virtio drivers so the same config
    # boots both bare-metal Dell hardware and Phase 4 QEMU/KVM restore drills.
    initrd.availableKernelModules = [
      "nvme"
      "xhci_pci"
      "thunderbolt"
      "usb_storage"
      "sd_mod"
      "rtsx_pci_sdmmc"
      "ahci"
      "virtio_pci"
      "virtio_blk"
      "virtio_scsi"
    ];
    initrd.kernelModules = [ "dm-snapshot" ];
    kernelModules = [ "kvm-intel" "kvm-amd" "uinput" ];
  };

  hardware = {
    enableAllFirmware = true;
    cpu.intel.updateMicrocode = lib.mkDefault config.hardware.enableRedistributableFirmware;
    cpu.amd.updateMicrocode = lib.mkDefault config.hardware.enableRedistributableFirmware;
  };

  # Laptops always lock at login (never auto-login).
  services.displayManager.autoLogin.enable = false;

  # Laptop power management, firmware updates, touchpad & SSD TRIM.
  services = {
    power-profiles-daemon.enable = true;
    thermald.enable = true;
    fwupd.enable = true;
    fstrim.enable = true;
    libinput.enable = true;

    logind.settings.Login = {
      HandleLidSwitch = "suspend-then-hibernate";
      HandleLidSwitchExternalPower = "suspend";
      HandlePowerKey = "hibernate";
    };
  };

  systemd.sleep.settings.Sleep = {
    HibernateDelaySec = "45m";
  };
}
