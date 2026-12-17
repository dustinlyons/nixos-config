{ config, lib, pkgs, ... }:

with lib;

let
  cfg = config.services.jenkinsController;

  lanCidrs = [
    "10.0.10.0/24"    # Server VLAN (garfield)
    "192.168.0.0/24"  # Client VLAN (felix, workstations)
    "192.168.1.0/24"  # UDM WireGuard / Teleport VPN
    "127.0.0.1/32"    # Localhost
  ];

  allowRules = concatMapStringsSep "\n" (cidr: "allow ${cidr};") lanCidrs;
in
{
  options.services.jenkinsController = {
    enable = mkEnableOption "Jenkins CI controller (LAN-only proxy + optional Tailscale Serve HTTPS)";

    port = mkOption {
      type = types.port;
      default = 8080;
      description = "Localhost HTTP port Jenkins listens on (127.0.0.1:<port>).";
    };

    lanProxyPort = mkOption {
      type = types.port;
      default = 8081;
      description = ''
        LAN-only nginx reverse proxy port for remote agents (e.g. garfield-worker)
        and LAN clients. Strictly firewalled to LAN/VPN CIDRs with no WAN forward.
      '';
    };

    tailscaleHttpsPort = mkOption {
      type = types.nullOr types.port;
      default = 8444;
      description = ''
        Optional tailnet-only HTTPS port exposed via `tailscale serve --bg --https=<port>`
        for trusted browser/agent access over Tailscale. Set to null to disable.
      '';
    };

    javaHeap = mkOption {
      type = types.str;
      default = "2g";
      description = "Maximum JVM heap (-Xmx) for the Jenkins controller.";
    };
  };

  config = mkIf cfg.enable {
    services.jenkins = {
      enable = true;
      listenAddress = "127.0.0.1";
      port = cfg.port;
      extraGroups = [ "docker" ];

      packages = [
        pkgs.bashInteractive
        pkgs.coreutils
        pkgs.findutils
        pkgs.diffutils
        pkgs.gnugrep
        pkgs.gnused
        pkgs.gawk
        pkgs.gnutar
        pkgs.gzip
        pkgs.bzip2
        pkgs.xz
        pkgs.zip
        pkgs.unzip
        pkgs.which
        pkgs.git
        pkgs.openssh
        pkgs.curl
        pkgs.wget
        config.services.jenkins.javaPackage
        pkgs.nodejs
        pkgs.php83
        pkgs.php83Packages.composer
        pkgs.nix
        pkgs.docker
      ];

      extraJavaOptions = [ "-Xmx${cfg.javaHeap}" ];
      withCLI = true;
    };

    virtualisation.docker.enable = mkDefault true;

    nix.settings.allowed-users = [ "jenkins" ];

    # Keep docker supplementary group intact (upstream sets PrivateUsers=true).
    systemd.services.jenkins.serviceConfig = {
      PrivateUsers = mkForce false;
      Restart = "on-failure";
      RestartSec = "10s";
    };

    # LAN-only reverse proxy for remote agents (garfield-worker) and LAN clients.
    services.nginx = {
      enable = mkDefault true;
      recommendedProxySettings = mkDefault true;
      virtualHosts."jenkins-controller-lan" = {
        listen = [
          { addr = "0.0.0.0"; port = cfg.lanProxyPort; }
        ];
        extraConfig = ''
          add_header X-Content-Type-Options "nosniff" always;
          client_max_body_size 100m;
        '';
        locations."/" = {
          proxyPass = "http://127.0.0.1:${toString cfg.port}";
          proxyWebsockets = true;
          extraConfig = ''
            ${allowRules}
            deny all;

            proxy_request_buffering off;
            proxy_read_timeout 90s;
            proxy_set_header X-Forwarded-Port $server_port;
          '';
        };
      };
    };

    networking.firewall = {
      extraCommands = concatMapStringsSep "\n"
        (cidr: "iptables -A nixos-fw -p tcp --dport ${toString cfg.lanProxyPort} -s ${cidr} -j nixos-fw-accept")
        lanCidrs;

      extraStopCommands = concatMapStringsSep "\n"
        (cidr: "iptables -D nixos-fw -p tcp --dport ${toString cfg.lanProxyPort} -s ${cidr} -j nixos-fw-accept 2>/dev/null || true")
        lanCidrs;
    };

    systemd.services.jenkins-tailscale-serve = mkIf (cfg.tailscaleHttpsPort != null && config.services.tailscale.enable) {
      description = "Serve Jenkins controller over Tailscale HTTPS";
      after = [ "tailscaled.service" "tailscaled-set.service" "jenkins.service" ];
      wants = [ "tailscaled.service" ];
      wantedBy = [ "multi-user.target" ];
      path = [ config.services.tailscale.package ];
      script = ''
        tailscale serve --bg --https=${toString cfg.tailscaleHttpsPort} http://127.0.0.1:${toString cfg.port}
      '';
      serviceConfig = {
        Type = "oneshot";
        RemainAfterExit = true;
        Restart = "on-failure";
        RestartSec = 10;
      };
    };
  };
}
