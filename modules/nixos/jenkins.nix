{ config, pkgs, lib, ... }:

let
  domain = "jenkins.dlyons.dev";

  # The port the web UI is served on. Deliberately NOT 443 — see the topology
  # note below. There is no lanIp binding any more: this host's address is a
  # DHCP lease, so the comments below name it as the fact it is rather than
  # pretending the config sets it.
  lanPort = 8443;

  # Same LAN allowlist n8n.nix uses. Kept local rather than shared because the
  # two modules are independently importable; if a third service needs it,
  # promote it to a shared module then.
  lanCidrs = [
    "10.0.10.0/24"    # Server VLAN
    "192.168.0.0/24"  # Client VLAN
    "127.0.0.1/32"    # Localhost
  ];

  # Remote-access VPN peers. The UDM's "WireGuard Server 1" (the network behind
  # Teleport, which is WireGuard underneath) leases 192.168.1.6-254 to
  # connected clients, and the UDM's own zone firewall already permits
  # Vpn -> Internal for everything. So until 2026-09-10 the only thing stopping
  # a VPN client from reaching Jenkins was this host: the iptables rule below
  # dropped the SYN before nginx ever saw it, which is why the browser hung
  # rather than showing an error.
  #
  # Kept separate from lanCidrs rather than appended to it, for two reasons.
  # It is a different trust domain — an authenticated remote peer, not a device
  # physically on the LAN — and n8n.nix has its own copy of lanCidrs that
  # deliberately does not grant VPN access.
  #
  # Safe to allow even under the threat model described below: no port forward
  # or NAT rule translates a WAN request into this range, so unlike a LAN CIDR
  # it cannot be spoofed from the internet. Reaching it requires a WireGuard
  # handshake against the UDM.
  vpnCidrs = [
    "192.168.1.0/24"  # UDM remote-user VPN (Teleport / WireGuard Server 1)
  ];

  allowedCidrs = lanCidrs ++ vpnCidrs;
  allowRules = lib.concatMapStringsSep "\n" (cidr: "allow ${cidr};") allowedCidrs;
in
{
  # ========================================
  # Jenkins CI
  # ========================================
  # Web UI: https://jenkins.dlyons.dev:8443 (LAN only)
  #
  # Network topology:
  #   Lab clients -> garfield :8443 -> nginx (SNI: jenkins.dlyons.dev)
  #                                      -> 127.0.0.1:8080 (jenkins)
  #   Let's Encrypt -> UDM :80 -> garfield :80 -> ACME challenge only
  #
  # WHY 8443 AND NOT 443 — this is the whole security model, do not "simplify"
  # it back to 443. The UDM forwards WAN 80/443 to this host for
  # hooks.dlyons.dev, and it source-NATs what it forwards: a request off the
  # internet arrives at nginx with a *LAN* source address. nginx's allow/deny
  # matches on that address, so an `allow 192.168.0.0/24; deny all;` rule
  # accepts the entire internet. This was live for ~10 minutes on 2026-08-27 —
  # the unlocked setup wizard was publicly reachable and served its robots.txt
  # to an off-network fetch — before the vhost moved here.
  #
  # No UDM forward targets THIS HOST on 8443, so the NAT boundary is what
  # keeps Jenkins off the internet — the same protection Home Assistant on
  # :8123 already relies on (see the firewall block in garfield/default.nix).
  #
  # CORRECTION 2026-09-10 — two claims above no longer hold. Re-verify before
  # relying on either.
  #
  # 1. The source-NAT premise is wrong on the UDM's current firmware.
  #    Forwarded WAN requests arrive at nginx with their REAL public
  #    source address, not a LAN one: garfield's nginx journal shows clients
  #    like 66.249.69.195 and 3.92.26.80 denied by rule on the :80/:443
  #    vhosts, and no real_ip/proxy_protocol directive is rewriting them. So
  #    an allow/deny ACL does discriminate against internet traffic. What
  #    actually broke on 2026-08-27 was therefore something else — most likely
  #    that dlyons.dev is the default vhost and answered before any per-VLAN
  #    rule applied. Treat the incident as real and the explanation as
  #    unproven.
  #
  # 2. The "Unifi Portal" forward (WAN 8443 -> 192.168.1.1:443) is now
  #    DISABLED on the UDM, so nothing forwards WAN 8443 at all. The
  #    unforwarded-port protection below still holds — it holds harder, in
  #    fact — but an off-network fetch no longer lands on UniFi's
  #    CN=unifi.local certificate, so that test no longer proves anything.
  #
  # Either way the conclusion is unchanged: no UDM forward targets this host
  # on 8443, and that is what keeps Jenkins off the internet. Keep it that way.
  #
  # The allow/deny rules below are a second layer, and per correction 1 they
  # are a more meaningful one than this comment used to claim: source
  # addresses reaching this port are genuine, so they do constrain who can
  # connect.
  #
  # LAN NAME RESOLUTION: `jenkins.dlyons.dev` resolves publicly to the WAN
  # address, so a client must be told to resolve it to 10.0.10.134 instead or
  # the browser tries the WAN address on a port nothing forwards and hangs.
  # Two things provide it: garfield itself via the networking.hosts entry
  # below, and every other LAN client via a static DNS record on the UDM
  # (added 2026-08-30 — Settings -> search "Local DNS"). If that record is
  # lost, use https://10.0.10.134:8443 and accept the name mismatch, or
  # tunnel: ssh -L 8080:127.0.0.1:8080 garfield
  #
  # VPN clients get that record only if they resolve through the UDM. The
  # WireGuard server's DHCP DNS is unset (dhcpd_dns_enabled = false), so
  # whether a Teleport client picks up 192.168.1.1 as its resolver or keeps
  # its own depends on the client and on split- vs full-tunnel mode. If the
  # name fails from the VPN but https://10.0.10.134:8443 works, that is the
  # cause — set the VPN network's DNS server to 10.0.10.1 on the UDM.
  #
  # PREREQUISITE — public DNS: `jenkins.dlyons.dev` must keep an A record
  # pointing at the WAN address (the same one dlyons.dev and hooks.dlyons.dev
  # resolve to). Let's Encrypt reaches the :80 vhost below over that
  # record to issue and renew via http-01. Note this also publishes the
  # hostname to Certificate Transparency logs, so treat the name as public
  # knowledge — obscurity is not part of the model above.
  #
  # nginx itself (enable, ACME terms, the access log, fail2ban jails) is
  # configured alongside n8n in n8n.nix; this adds two more virtualHosts,
  # which the module system merges in. Ports 80/443 are already open
  # (n8n.nix); 8443 is opened per-CIDR below.
  #
  # State lives in /var/lib/jenkins and is NOT reproducible by nixos-rebuild —
  # jobs, plugins, credentials, and build history all live there. Back it up.

  services.jenkins = {
    enable = true;

    # Localhost only — nginx terminates TLS and enforces the LAN ACL.
    listenAddress = "127.0.0.1";
    port = 8080;

    # Docker builds. Docker is already enabled on this host for the GitHub
    # runners; this makes the socket usable from `agent { docker { ... } }`
    # pipelines. Note this is root-equivalent on the box — the same tradeoff
    # the lab-ci user already takes in github-runner.nix.
    extraGroups = [ "docker" ];

    # Toolchain on the jenkins process PATH. Jobs inherit this, so freestyle
    # steps and `sh` pipeline steps can call these without a tool installer.
    packages = [
      # Shell + archive basics. The jenkins module sets PATH to exactly this
      # list, so without coreutils et al. even `sh 'ls'` fails.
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

      # SCM + network
      pkgs.git
      pkgs.openssh
      pkgs.curl
      pkgs.wget

      # Same JDK Jenkins itself runs on, so agents and JVM build tools don't
      # pull a second jdk closure into the system.
      config.services.jenkins.javaPackage

      # Language toolchains
      pkgs.nodejs
      pkgs.php83
      pkgs.php83Packages.composer

      # Flake builds (`nix build`, `nix run`). Requires the allowed-users entry
      # below or the daemon refuses the connection.
      pkgs.nix

      # The Docker Pipeline plugin shells out to the `docker` CLI.
      pkgs.docker
    ];

    # Cap the heap. Garfield is a shared box — 3 GitHub runners, n8n,
    # PostgreSQL, and Home Assistant all live here — and the JVM's default
    # MaxRAMPercentage would let Jenkins claim a quarter of system memory it
    # will never need for a lab-scale controller.
    extraJavaOptions = [ "-Xmx2g" ];

    # Puts `jenkins-cli` on PATH with JENKINS_URL preset to the local listener.
    withCLI = true;
  };

  # Docker is already enabled by github-runner.nix on this host; mkDefault so
  # this module is also correct standalone and never conflicts with that
  # module's explicit `enable = true`.
  virtualisation.docker.enable = lib.mkDefault true;

  # garfield restricts nix-daemon access to a single user (see
  # hosts/nixos/garfield/default.nix). Without this, any pipeline calling
  # `nix build` dies with "user is not allowed to connect to the Nix daemon".
  # List options merge across modules, so this appends rather than replaces.
  nix.settings.allowed-users = [ "jenkins" ];

  # The upstream module hardens the unit with PrivateUsers=true, which drops
  # the process into a user namespace where unmapped supplementary groups
  # collapse to nobody — taking the `docker` group membership with them. The
  # socket is root:docker 0660 (github-runner.nix no longer opens it to
  # everyone), so that membership is the only thing granting access; disable
  # the namespace so it is honoured. Every other hardening knob upstream sets
  # is left alone.
  systemd.services.jenkins.serviceConfig.PrivateUsers = lib.mkForce false;

  # The upstream unit sets no Restart=, so a crashed controller stays down
  # until someone notices. Restart it 10 seconds after a failure; a clean
  # `systemctl stop` is not a failure and is left alone. At one attempt every
  # 10s, systemd's default start limit (5 starts in 10s) is never reached, so
  # it keeps retrying.
  systemd.services.jenkins.serviceConfig = {
    Restart = "on-failure";
    RestartSec = "10s";
  };

  # Public :80 — ACME http-01 challenge only. No TLS, no proxy: any path other
  # than /.well-known/acme-challenge/ falls through to nginx's 404. This is
  # the one part of this service the internet is meant to reach.
  services.nginx.virtualHosts = {
    ${domain} = {
      enableACME = true;
    };

    # The actual web UI, on the non-forwarded LAN port. Separate attribute name
    # because two vhosts share one server_name on different ports.
    "${domain}-lan" = {
      serverName = domain;
      onlySSL = true;
      # Reuse the cert the :80 vhost above obtains; do not order a second one.
      useACMEHost = domain;
      listen = [
        { addr = "0.0.0.0"; port = lanPort; ssl = true; }
      ];

      extraConfig = ''
        add_header X-Content-Type-Options "nosniff" always;
        add_header Referrer-Policy "strict-origin-when-cross-origin" always;

        # Plugin .hpi uploads and build artifacts exceed nginx's 1m default.
        client_max_body_size 100m;
      '';

      locations."/" = {
        proxyPass = "http://127.0.0.1:8080";
        # Agent connections and the live console log both use WebSockets.
        proxyWebsockets = true;
        extraConfig = ''
          ${allowRules}
          deny all;

          # Jenkins streams request bodies (CLI, file parameters, agent
          # traffic); buffering them in nginx stalls those endpoints.
          proxy_request_buffering off;
          proxy_read_timeout 90s;

          # Host carries no port, so without this Jenkins redirects (e.g.
          # after Build Now) to https://jenkins.dlyons.dev/... on 443.
          proxy_set_header X-Forwarded-Port $server_port;
        '';
      };
    };
  };

  # Open 8443 to the LAN VLANs and the remote-access VPN only, matching the
  # per-service source-restricted style garfield already uses for 22 and 8123.
  # extraCommands is types.lines, so this appends to the rules in
  # garfield/default.nix rather than replacing them.
  networking = {
    firewall.extraCommands = lib.concatMapStringsSep "\n"
      (cidr: "iptables -A nixos-fw -p tcp --dport ${toString lanPort} -s ${cidr} -j nixos-fw-accept")
      allowedCidrs;

    firewall.extraStopCommands = lib.concatMapStringsSep "\n"
      (cidr: "iptables -D nixos-fw -p tcp --dport ${toString lanPort} -s ${cidr} -j nixos-fw-accept 2>/dev/null || true")
      allowedCidrs;

    # So the host serving the cert can also resolve the name it is served
    # under; without this, curl/jenkins-cli on garfield follow public DNS out
    # to the WAN address and hang on the unforwarded port.
    #
    # Points at loopback, not at this box's LAN address: that address is a
    # DHCP lease and would silently start resolving to the wrong host if the
    # lease moved. The vhost listens on 0.0.0.0:${toString lanPort} and the
    # allow list below already covers 127.0.0.1/32, so loopback reaches it and
    # presents the same certificate. Only affects name resolution *on this
    # host* — LAN clients still need the UDM's static DNS record described
    # above, which must point at whatever address this machine actually holds.
    hosts."127.0.0.1" = [ domain ];
  };
}
