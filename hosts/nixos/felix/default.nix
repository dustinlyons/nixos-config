{ config, lib, pkgs, user, ... }:

# Primary desktop workstation (`felix`): AM5 / RX 9070 / PG278Q monitor,
# Windows dual-boot mount, Steam/WoW gaming, always-on Conductly/Atlas dev
# services, lead scraper, and nightly restic backups to garfield + GCS.
{
  imports = [
    ../../../modules/shared/atlas-logs-secrets.nix
    ../../../modules/nixos/workstation.nix

    # Always-on dev environments in tmux on login
    ../../../modules/nixos/systemd.nix

    # WoW chat-log watcher, WoW tooling, auction house collector & Atlas Request sync
    ../../../modules/nixos/wow-chat-watch.nix
    ../../../modules/nixos/wow.nix
    ../../../modules/nixos/margin.nix
    ../../../modules/nixos/atlas-wow.nix

    # Lead pipeline (~/src/scraper): Postgres + the `leads` user service
    ../../../modules/nixos/leads.nix

    # Atlas 3.0 (~/src/atlas): the nine always-on user services
    ../../../modules/nixos/atlas.nix

    # Meshy -> Blender -> Unity pipeline: Unity Hub + Unity CLI + nix-ld + Blender
    ../../../modules/nixos/game-dev.nix

    # Nightly restic backups of ~ to garfield and Google Cloud Storage, with database
    # dumps, freshness checks and a monthly restore test
    ../../../modules/nixos/offsite-backup.nix

    # Privileged root-only GCS -> sanitized local Conductly DB snapshot loader
    ../../../modules/nixos/atlas-db-snapshot-loader.nix

    # Single Jenkins controller + local high-throughput agent (WoW-gated) — ATL-495
    ../../../modules/nixos/jenkins-controller.nix
    ../../../modules/nixos/jenkins-agent.nix
    ../../../modules/nixos/jenkins-wow-gate.nix

    # Nightly unattended nix flake update -> build -> commit -> nixos-rebuild switch
    ../../../modules/nixos/nightly-update.nix
  ];

  networking.hostName = "felix";

  # Cider is served from garfield's LAN AppImage host; opt-in on LAN workstations.
  workstation.cider.enable = true;

  # Hardware & boot configuration for felix
  boot = {
    loader.systemd-boot = {
      configurationLimit = 1; # ESP is only 96M -- can't fit more than one generation (~41M each)
      # Nov 2026: three hard resets in one day with nothing in the journal; keep memtest ready.
      memtest86.enable = true;
    };

    initrd.availableKernelModules = [ "nvme" "xhci_pci" "ahci" "usb_storage" "usbhid" "sd_mod" ];
    initrd.kernelModules = [ ];
    # ntsync: kernel NT sync primitives; Proton uses /dev/ntsync when present
    kernelModules = [ "kvm-amd" "uinput" "ntsync" ];
    kernelParams = [
      # Essential parameters for ASUS PG278Q monitor with RX 9070 GPU
      "amdgpu.dc=1"                           # Force display core (required for RDNA 4 GPUs)
      "drm.edid_firmware=DP-2:edid/PG278Q.bin" # Force EDID for ASUS PG278Q monitor
      "video=DP-2:2560x1440@60e"              # Force CVT timing to ensure proper display
      # GPU stability parameters
      "amdgpu.gpu_recovery=1"                 # Enable GPU recovery after timeouts
      "amdgpu.runpm=0"                        # Disable runtime power management for stability
    ];
  };

  fileSystems = {
    "/" = {
      device = "/dev/disk/by-uuid/27bb6e75-80f8-4072-8974-83f5a45cbe48";
      fsType = "ext4";
    };

    "/boot" = {
      device = "/dev/disk/by-uuid/8AC5-E75B";
      fsType = "vfat";
      options = [ "fmask=0077" "dmask=0077" ];
    };

    # Windows partition mount
    "/mnt/windows" = {
      device = "/dev/nvme0n1p3";
      fsType = "ntfs-3g";
      options = [
        "defaults"
        "uid=1000"
        "gid=100"
        "umask=0022"
        "nofail"
      ];
    };
  };

  swapDevices = [ ];

  hardware = {
    # BIOS 3072 ships microcode 0x0a601209; load AMD's current microcode early from initrd.
    cpu.amd.updateMicrocode = true;
    # Log machine-check / memory-controller errors to a persistent sqlite db (ras-mc-ctl --errors).
    rasdaemon.enable = true;

    # Xbox One / Series X|S controllers, incl. the Xbox Wireless Adapter dongle.
    xone.enable = true;

    # Custom EDID firmware for ASUS PG278Q ROG Swift
    firmware = with pkgs; [
      (runCommand "pg278q-edid" { } ''
        mkdir -p $out/lib/firmware/edid
        cp ${../firmware/edid/PG278Q.bin} $out/lib/firmware/edid/PG278Q.bin
        cp ${../firmware/edid/PG278Q.bin} $out/lib/firmware/edid/DP-2.bin
      '')
    ];
  };

  services = {
    xserver.videoDrivers = [ "amdgpu" ];

    displayManager.autoLogin = {
      enable = true;
      inherit user;
    };

    # Tailscale, so the phone can reach Atlas (`tailscale serve`) from anywhere.
    tailscale = {
      enable = true;
      openFirewall = true; # UDP port for direct connections
      extraSetFlags = [
        "--operator=${user}" # `tailscale serve` without sudo
        "--accept-dns=false" # keep the LAN resolver
        # Tailscale's own iptables rules accept everything on tailscale0 and
        # bypass the default-deny firewall. Off keeps
        # the NixOS firewall in charge; `tailscale serve` still works.
        "--netfilter-mode=off"
      ];
    };

    # Let the logged-in user open /dev/ntsync (root-only by default)
    udev.extraRules = ''
      KERNEL=="ntsync", MODE="0660", TAG+="uaccess"
    '';

    # Single Jenkins controller on felix (ATL-495): localhost :8080, LAN proxy :8081
    # for garfield-worker, Tailscale Serve HTTPS :8444. Built-in node uses 0 executors;
    # felix-worker handles builds unless WoW is running, with garfield-worker as overflow.
    jenkinsController = {
      enable = true;
      port = 8080;
      lanProxyPort = 8081;
      tailscaleHttpsPort = 8444;
    };

    jenkinsAgent = {
      enable = true;
      agentName = "felix-worker";
      controllerUrl = "http://127.0.0.1:8080";
      cpuQuota = "1800%"; # Leave 6 of 24 threads for Atlas + desktop responsiveness
      memoryHigh = "40G";
      memoryMax = "48G";
      oomScoreAdj = 300;
    };

    jenkinsWowGate = {
      enable = true;
      agentName = "felix-worker";
      controllerUrl = "http://127.0.0.1:8080";
    };
  };

  # Atlas on the tailnet: the web app at /, its live updates (Reverb) at /app.
  # Only the HMAC-signed Sentry webhook path is exposed publicly via Funnel on :10000.
  systemd.services.atlas-tailscale-serve = {
    description = "Serve Atlas on the tailnet and funnel Sentry webhook";
    after = [ "tailscaled.service" "tailscaled-set.service" ];
    wants = [ "tailscaled.service" ];
    wantedBy = [ "multi-user.target" ];
    path = [ config.services.tailscale.package ];
    script = ''
      tailscale serve --bg 8030
      tailscale serve --bg --set-path /app http://127.0.0.1:8031/app
      tailscale funnel --bg --https=10000 --set-path /api/webhooks/sentry/v1 http://127.0.0.1:8030/api/webhooks/sentry/v1
    '';
    serviceConfig = {
      Type = "oneshot";
      RemainAfterExit = true;
      Restart = "on-failure"; # until felix is signed in to Tailscale
      RestartSec = 10;
    };
  };

  # Gaming support
  programs = {
    steam = {
      enable = true;
      remotePlay.openFirewall = true;
      dedicatedServer.openFirewall = true;
      # GE-Proton 11-7+ fixes Warcraft III's false "check your VPN" login error.
      extraCompatPackages = [ pkgs.proton-ge-bin ];
    };
    gamemode.enable = true;
  };

  # Symlink for Windows partition access
  systemd.tmpfiles.rules = [
    "L+ /home/${user}/windows - - - - /mnt/windows"
  ];
}
