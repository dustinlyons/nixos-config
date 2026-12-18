{ config, lib, pkgs, modulesPath, user, agenix, ... }:

let
  myEmacs = import ../../../modules/shared/emacs.nix { inherit pkgs; };
in

{
  imports = [
    (modulesPath + "/installer/scan/not-detected.nix")
    ./hardware-configuration.nix

    # Import shared configuration (tmux, zsh, home-manager, etc.)
    ../../../modules/shared

    # Import garfield-specific packages
    {
      environment.systemPackages = import ../../../modules/nixos/garfield-packages.nix { inherit pkgs; };
    }

    # GitHub Runner module for lab CI
    ../../../modules/nixos/github-runner.nix

    # Home Assistant for camera monitoring and automation
    ../../../modules/nixos/home-assistant.nix

    # n8n workflow automation for GTM pipeline
    ../../../modules/nixos/n8n.nix

    # Jenkins overflow/fallback SSH build agent launched by felix's controller (ATL-495).
    # Note: old standalone Jenkins controller (jenkins.nix) retired after cutover to felix.
    ../../../modules/nixos/jenkins-agent.nix

    # LAN-only HTTP host for AppImage binaries (fetched by other hosts at build time)
    ../../../modules/nixos/appimage-host.nix

    # Nightly off-box backup of the state nixos-rebuild cannot recreate
    # (n8n workflows + database, Home Assistant .storage).
    ../../../modules/nixos/backups.nix

    # sftp-only target for felix's nightly restic backup (/srv/restic/felix)
    ../../../modules/nixos/restic-target.nix

    # agenix for garfield's non-reproducible system secrets
    # (n8n encryption key, GitHub runner registration).
    agenix.nixosModules.default
    ../../../modules/nixos/garfield-secrets.nix

    # Note: atlas devenv migrated to felix (2026-06-27); import removed so a
    # rebuild won't restart it here. It was also masked at runtime on garfield.
    # Note: systemd.nix module excluded for this host
  ];

  # Hardware Configuration - use dedicated hardware-configuration.nix
  # (imported above)

  # Networking with VLAN support for GitHub runners
  networking = {
    hostName = "garfield";
    networkmanager.enable = false;  # Disabled for manual VLAN control
    useNetworkd = true;  # Use systemd-networkd for VLAN support
    firewall = {
      enable = true;
      allowedTCPPorts = []; # Per-service ports managed below with source restrictions
      # Allow SSH and Home Assistant only from the LAN subnets and the
      # remote-access VPN. Without this, ports 22/8123 are open to any source
      # IP — reachable from the Internet if the UDM forwards them.
      #
      # 192.168.1.0/24 is the UDM's remote-user VPN range ("WireGuard Server
      # 1", the network behind Teleport), added 2026-09-10. The UDM already
      # routed Vpn -> Internal, so these two services were unreachable over
      # the VPN purely because this host dropped the packets — including the
      # `ssh -L` tunnel that jenkins.nix suggests as a fallback, which could
      # never have worked from off-LAN. See the vpnCidrs note in jenkins.nix
      # for why allowing this range does not weaken the WAN threat model.
      extraCommands = ''
        iptables -A nixos-fw -p tcp --dport 22 -s 10.0.10.0/24 -j nixos-fw-accept
        iptables -A nixos-fw -p tcp --dport 22 -s 192.168.0.0/24 -j nixos-fw-accept
        iptables -A nixos-fw -p tcp --dport 22 -s 127.0.0.0/8 -j nixos-fw-accept
        iptables -A nixos-fw -p tcp --dport 22 -s 192.168.1.0/24 -j nixos-fw-accept
        iptables -A nixos-fw -p tcp --dport 8123 -s 10.0.10.0/24 -j nixos-fw-accept
        iptables -A nixos-fw -p tcp --dport 8123 -s 192.168.0.0/24 -j nixos-fw-accept
        iptables -A nixos-fw -p tcp --dport 8123 -s 127.0.0.0/8 -j nixos-fw-accept
        iptables -A nixos-fw -p tcp --dport 8123 -s 192.168.1.0/24 -j nixos-fw-accept
      '';
      extraStopCommands = ''
        iptables -D nixos-fw -p tcp --dport 22 -s 10.0.10.0/24 -j nixos-fw-accept 2>/dev/null || true
        iptables -D nixos-fw -p tcp --dport 22 -s 192.168.0.0/24 -j nixos-fw-accept 2>/dev/null || true
        iptables -D nixos-fw -p tcp --dport 22 -s 127.0.0.0/8 -j nixos-fw-accept 2>/dev/null || true
        iptables -D nixos-fw -p tcp --dport 22 -s 192.168.1.0/24 -j nixos-fw-accept 2>/dev/null || true
        iptables -D nixos-fw -p tcp --dport 8123 -s 10.0.10.0/24 -j nixos-fw-accept 2>/dev/null || true
        iptables -D nixos-fw -p tcp --dport 8123 -s 192.168.0.0/24 -j nixos-fw-accept 2>/dev/null || true
        iptables -D nixos-fw -p tcp --dport 8123 -s 127.0.0.0/8 -j nixos-fw-accept 2>/dev/null || true
        iptables -D nixos-fw -p tcp --dport 8123 -s 192.168.1.0/24 -j nixos-fw-accept 2>/dev/null || true
      '';
    };

    # ADDRESSING — this host is on DHCP, and that is deliberate now.
    #
    # This block used to declare VLAN sub-interfaces on `eno0` (10.0.10.2 on
    # VLAN 10, 10.0.20.2 on VLAN 20) with a matching static default gateway.
    # None of it ever took effect: there is no `eno0` on this machine. The
    # single NIC enumerates as `eno1`, systemd-networkd had nothing to attach
    # the VLANs to, and the box has been reachable this whole time only
    # because hardware-configuration.nix leaves `networking.useDHCP` on.
    #
    # Removed rather than corrected (2026-08-31). The declared addresses were
    # never the ones in use, so "fixing" them to eno0.10 would have moved a
    # working host onto an untested static configuration during the one
    # exercise — disaster recovery — where that is least welcome. What runs
    # today is one DHCP interface at 10.0.10.134, a lease from the UDM.
    #
    # Consequence worth knowing before a rebuild on new hardware: the address
    # comes from the UDM, not from this file. New hardware means a new MAC and
    # a new lease, so either give the replacement a reservation for
    # 10.0.10.134 or expect to re-point the UDM's forwards and its static DNS
    # record. Nothing in this repo binds to that address any more — see the
    # listen/hosts notes in appimage-host.nix and jenkins.nix — so services
    # will start regardless; they just won't be where the network expects.
    nameservers = [ "10.0.10.1" "1.1.1.1" ];
  };

  # Set your time zone.
  time.timeZone = "America/Kentucky/Louisville";

  # Select internationalisation properties.
  i18n.defaultLocale      = "en_US.UTF-8";
  i18n.extraLocaleSettings = {
    LC_ADDRESS        = "en_US.UTF-8";
    LC_IDENTIFICATION = "en_US.UTF-8";
    LC_MEASUREMENT    = "en_US.UTF-8";
    LC_MONETARY       = "en_US.UTF-8";
    LC_NAME           = "en_US.UTF-8";
    LC_NUMERIC        = "en_US.UTF-8";
    LC_PAPER          = "en_US.UTF-8";
    LC_TELEPHONE      = "en_US.UTF-8";
    LC_TIME           = "en_US.UTF-8";
  };

  # Programs configuration - Steam disabled for this host
  programs = {
    zsh.enable = true;
    firefox.enable = true;
  };

  # Console configuration for virtual terminals
  console.useXkbConfig = true;

  # Services configuration
  services = {
    # GitHub Runners Configuration
    github-runners-lab = {
      enable = true;
      # Cap concurrent CI jobs at 2 box-wide (pest / playwright / preview
      # deploys, all selecting `[self-hosted, ci]`). 2 keeps the box from being
      # overwhelmed.
      runnerCount = 2;
      # Plus one deploy-only runner (`[self-hosted, deploy]`) that CI can never
      # occupy, so staging/production deploys start immediately instead of
      # queueing behind a multi-hour playwright run. Cheap to co-locate: deploys
      # are SSH/rsync-bound and finish in under 15 minutes.
      deployRunnerCount = 1;
      # Memory caps (ATL-331). The box has 15 GiB and also runs the Jenkins
      # full suite (Jenkins JVM ~1.4 GiB + 4 Pest workers + MariaDB), n8n,
      # Home Assistant and KDE, which together need ~6 GiB. PHPStan alone runs
      # 4 workers at up to ~1.6 GiB each, so two unbounded lint jobs used to
      # take ~6 GiB on top of that and OOM-kill processes (10 kills in 36h on
      # 2026-12-13/14). 4 GiB RAM per CI job keeps both CI slots plus the
      # suite inside physical memory. memorySwap is RAM + swap: up to 4 GiB
      # more in zram, since a 4-worker PHPStan run can reach ~6 GiB and should
      # slow down there rather than be killed inside its own container.
      ciLimits = {
        memory = "4g";
        memorySwap = "8g";
      };
      deployLimits = {
        memory = "2g";
        memorySwap = "3g";
      };
      organization = "conductly";
    };

    emacs = {
      enable = true;
      package = myEmacs;
    };

    # X11 configuration - Nvidia graphics
    xserver = {
     enable = true;
     videoDrivers = ["nvidia"];
     xkb = {
       layout = "us";
       options = "ctrl:nocaps";
     };
    };

    displayManager = {
      sddm.enable = true;
      # No auto-login on the server (off since 2026-09-11). With it on, a
      # keyboard plugged into this box landed in a wheel session — and this
      # host runs Jenkins, n8n and Home Assistant. Nothing here depends on a
      # graphical session: the nightly backup runs as root and uses the SSH key
      # file, Emacs is a system service, and systemd.nix's user services are
      # not imported on this host.
      autoLogin.enable = false;
    };

    desktopManager.plasma6.enable = true;

    # Enable CUPS to print documents.
    printing.enable = true;

    # Enable sound with PipeWire
    pulseaudio.enable = false;

    pipewire = {
      enable = true;
      alsa = {
        enable = true;
        support32Bit = true;
      };
      pulse.enable = true;
    };

    # Enable the OpenSSH daemon.
    # openFirewall disabled — port 22 is opened with LAN source restrictions
    # in the firewall.extraCommands above instead of globally.
    openssh = {
      enable = true;
      openFirewall = false;
      # Keys only. fail2ban (n8n.nix) still watches sshd, but there is nothing
      # for it to brute-force once passwords are off.
      settings = {
        PasswordAuthentication = false;
        KbdInteractiveAuthentication = false;
      };
    };

    # Bluetooth
    blueman.enable = true;
  };

  # Define a user account
  users.users.${user} = {
    isNormalUser = true;
    description  = "Dustin Lyons";
    extraGroups  = [ "networkmanager" "wheel" ];
    shell = pkgs.zsh;
  };

  # Allow unfree packages
  nixpkgs.config.allowUnfree = true;

  # Note: chaotic.mesa-git.enable disabled for this host

  # Environment variables for Nvidia/Wayland
  environment.sessionVariables = {
    # Enable Nvidia Wayland support
    NIXOS_OZONE_WL = "1";
    # Nvidia Wayland environment variables
    GBM_BACKEND = "nvidia-drm";
    __GLX_VENDOR_LIBRARY_NAME = "nvidia";
    WLR_NO_HARDWARE_CURSORS = "1";
    # Electron apps (like VS Code) on Wayland
    ELECTRON_OZONE_PLATFORM_HINT = "wayland";
  };

  # List packages installed in system profile
  environment.systemPackages = with pkgs; [
    vim
    git
    myEmacs
    wl-clipboard     # Wayland clipboard utilities
    wayland-utils    # Wayland utilities
    lm_sensors       # Hardware monitoring sensors
    btop             # Modern resource monitor
    
    # Nvidia utilities
    nvidia-container-toolkit  # For containerized GPU workloads
  ];

  # Hardware platform
  nixpkgs.hostPlatform = lib.mkDefault "x86_64-linux";

  # Hardware support
  hardware = {
    bluetooth = {
      enable = true;
      powerOnBoot = true;
    };

    graphics = {
      enable = true;
      enable32Bit = true;
    };

    nvidia = {
      # Use the latest production driver
      modesetting.enable = true;
      
      # Power management (experimental)
      powerManagement.enable = false;
      powerManagement.finegrained = false;
      
      # Use the open source version of the kernel module (for RTX 20 series and newer)
      # Only available from driver 515.43.04+
      open = false;
      
      # Enable the Nvidia settings menu
      nvidiaSettings = true;
      
      # Use the latest stable driver package
      package = config.boot.kernelPackages.nvidiaPackages.stable;
    };

    # Intel CPU microcode updates
    cpu.intel.updateMicrocode = lib.mkDefault config.hardware.enableRedistributableFirmware;
  };

  # Bootloader
  boot = {
    loader.systemd-boot = {
      enable             = true;
      configurationLimit = 42;
      # Non-ECC memory faults (CON-2185): keep memtest86+ one reboot away.
      memtest86.enable   = true;
    };
    loader.efi.canTouchEfiVariables = true;
    kernelPackages = pkgs.linuxPackages_latest;

    # Force a full e2fsck of the root fs at every boot, answering yes to all
    # repairs. Added 2026-11-01: the non-ECC memory faults (CON-2185) reached
    # on-disk metadata — ext4 inode #21112174 (Jenkins workspace
    # node_modules/lz-string) fails its directory-block checksum and every
    # conductly-ci build since #388 dies in `npm ci` with errno -74. `yes`
    # rather than `preen`: preen refuses non-trivial repairs and drops a
    # headless box into emergency mode. Remove both once errors_count under
    # /sys/fs/ext4/nvme0n1p2/ reads 0 after a reboot.
    kernelParams = [ "fsck.mode=force" "fsck.repair=yes" ];

    # zram tuning (same as workstation.nix): swapping to compressed RAM is
    # cheap, so prefer it over dropping page cache, and skip readahead.
    kernel.sysctl = {
      "vm.swappiness" = 180;
      "vm.page-cluster" = 0;
    };
  };

  # Swap (ATL-331). The box had none, so when PR lint jobs overlapped a full
  # Jenkins run it thrashed page cache for 15-20 minutes and then OOM-killed
  # PHPStan and Pest workers. zram (compressed RAM, ~3x for PHP heaps) absorbs
  # short overlaps; the disk swapfile is a lower-priority backstop so a burst
  # beyond that slows down instead of killing a test run.
  zramSwap = {
    enable = true;
    algorithm = "zstd";
    memoryPercent = 50;
    priority = 100;
  };
  swapDevices = [
    {
      device = "/var/lib/swapfile";
      size = 8 * 1024; # MiB
      priority = 10;
    }
  ];

  # Don't require a password for `reboot`. nixos-rebuild used to be listed
  # here too; removed 2026-09-11 — it evaluates and activates arbitrary Nix,
  # so a passwordless entry for it is a passwordless root shell for anyone
  # holding a wheel session. `nix run .#build-switch` now prompts once.
  security.sudo = {
    enable     = true;
    extraRules = [
      {
        commands = [
          {
            command = "${pkgs.systemd}/bin/reboot";
            options = [ "NOPASSWD" ];
          }
        ];
        groups = [ "wheel" ];
      }
    ];
  };

  # Fonts
  fonts.packages = import ../../../modules/shared/fonts.nix { inherit pkgs; };

  # Configure Nix settings for flakes
  nix = {
    nixPath = [
      "nixos-config=/home/${user}/.local/share/src/nixos-config:/etc/nixos"
    ];
    settings = {
      allowed-users       = [ "${user}" ];
      trusted-users       = [ "@admin" "${user}" "root" ];
      substituters        = [
        "https://nix-community.cachix.org"
        "https://cache.nixos.org"
      ];
      trusted-public-keys = [
        "cache.nixos.org-1:6NCHdD59X431o0gWypbMrAURkbJ16ZPMQFGspcDShjY="
        "nix-community.cachix.org-1:mB9FSh9qf2dCimDSUo8Zy7bkq5CX+/rkCWyvRCYg3Fs="
      ];
      experimental-features = [ "nix-command" "flakes" ];
    };
    package      = pkgs.nix;
    extraOptions = ''
      experimental-features = nix-command flakes
    '';
  };

  # Secondary/overflow Jenkins SSH build agent launched from felix's controller (ATL-495).
  # Controller initiates SSH (Client VLAN -> Server VLAN) so garfield needs no reverse firewall hole.
  services.jenkinsAgent = {
    enable = true;
    sshMode = true;
    agentName = "garfield-worker";
    authorizedKeys = [
      "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAILx9gqtFtQS0XqyIWhHE5fmz9kgI2PrF+Q4yaJpPTCEA jenkins-controller@felix-to-garfield-worker"
    ];
  };

  system.stateVersion = "25.05";
}
