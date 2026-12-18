{ config, lib, pkgs, user, ... }:

with lib;

let
  cfg = config.services.jenkinsAgent;
  agentUser = "jenkins-agent";
  agentGroup = "jenkins-agent";

  agentPackages = [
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
    cfg.javaPackage
    pkgs.nodejs
    pkgs.php83
    pkgs.php83Packages.composer
    pkgs.nix
    pkgs.docker
  ];

  # Manual + WoW-launcher CLI helper to pause/resume this Jenkins agent with zero polling.
  # Usage: jenkins-agent-ctl off [reason] | on [--if-wow] | status
  agentCtl = pkgs.writeShellScriptBin "jenkins-${cfg.agentName}" ''
    set -euo pipefail
    cmd="''${1:-status}"
    shift || true

    token_file="''${JENKINS_TOKEN_FILE:-/home/${user}/.secrets/jenkins-api-token}"
    if [ ! -r "$token_file" ]; then
      exit 0
    fi
    token="$(${pkgs.coreutils}/bin/tr -d '\r\n' < "$token_file")"
    [ -n "$token" ] || exit 0

    auth="''${JENKINS_USER:-${user}}:$token"
    node_url="${cfg.controllerUrl}/computer/${cfg.agentName}"
    wow_reason="WoW is running on felix"

    node_json="$(${pkgs.curl}/bin/curl -fsS --connect-timeout 3 --max-time 8 -u "$auth" \
      "$node_url/api/json?tree=temporarilyOffline,offline,idle,offlineCauseReason" 2>/dev/null || true)"
    if [ -z "$node_json" ]; then
      if [ "$cmd" = "status" ]; then
        echo "${cfg.agentName}: unreachable (${cfg.controllerUrl})"
      fi
      exit 0
    fi

    temp_offline="$(printf '%s' "$node_json" | ${pkgs.jq}/bin/jq -r '.temporarilyOffline // false')"
    offline="$(printf '%s' "$node_json" | ${pkgs.jq}/bin/jq -r '.offline // false')"
    idle="$(printf '%s' "$node_json" | ${pkgs.jq}/bin/jq -r '.idle // true')"
    current_reason="$(printf '%s' "$node_json" | ${pkgs.jq}/bin/jq -r '.offlineCauseReason // ""')"

    fetch_crumb() {
      local cj f v
      cj="$(${pkgs.curl}/bin/curl -fsS --connect-timeout 3 --max-time 8 -u "$auth" \
        "${cfg.controllerUrl}/crumbIssuer/api/json" 2>/dev/null || true)"
      if [ -n "$cj" ]; then
        f="$(printf '%s' "$cj" | ${pkgs.jq}/bin/jq -r '.crumbRequestField // ""')"
        v="$(printf '%s' "$cj" | ${pkgs.jq}/bin/jq -r '.crumb // ""')"
        [ -n "$f" ] && [ -n "$v" ] && printf '%s: %s' "$f" "$v"
      fi
    }

    case "$cmd" in
      status)
        if [ "$temp_offline" = "true" ]; then
          echo "${cfg.agentName}: temporarily offline (''${current_reason:-no reason})"
        elif [ "$offline" = "true" ]; then
          echo "${cfg.agentName}: offline (disconnected)"
        elif [ "$idle" = "true" ]; then
          echo "${cfg.agentName}: online (idle)"
        else
          echo "${cfg.agentName}: online (building)"
        fi
        ;;
      off)
        reason="''${1:-$wow_reason}"
        if [ "$temp_offline" = "true" ]; then
          exit 0
        fi
        crumb="$(fetch_crumb)"
        if [ -n "$crumb" ]; then
          ${pkgs.curl}/bin/curl -fsS --connect-timeout 3 --max-time 10 -u "$auth" \
            -H "$crumb" -X POST --data-urlencode "offlineMessage=$reason" \
            "$node_url/toggleOffline" >/dev/null
        else
          ${pkgs.curl}/bin/curl -fsS --connect-timeout 3 --max-time 10 -u "$auth" \
            -X POST --data-urlencode "offlineMessage=$reason" \
            "$node_url/toggleOffline" >/dev/null
        fi
        echo "${cfg.agentName}: marked offline ($reason)"
        ;;
      on)
        if [ "$temp_offline" != "true" ]; then
          exit 0
        fi
        if [ "''${1:-}" = "--if-wow" ] && [ "$current_reason" != "$wow_reason" ]; then
          exit 0
        fi
        crumb="$(fetch_crumb)"
        if [ -n "$crumb" ]; then
          ${pkgs.curl}/bin/curl -fsS --connect-timeout 3 --max-time 10 -u "$auth" \
            -H "$crumb" -X POST "$node_url/toggleOffline" >/dev/null
        else
          ${pkgs.curl}/bin/curl -fsS --connect-timeout 3 --max-time 10 -u "$auth" \
            -X POST "$node_url/toggleOffline" >/dev/null
        fi
        echo "${cfg.agentName}: back online"
        ;;
      *)
        echo "Usage: jenkins-${cfg.agentName} {status|off [reason]|on [--if-wow]}" >&2
        exit 2
        ;;
    esac
  '';
in
{
  options.services.jenkinsAgent = {
    enable = mkEnableOption "Jenkins build agent (WebSocket inbound or SSH-launched)";

    sshMode = mkOption {
      type = types.bool;
      default = false;
      description = ''
        When true, run as a controller-initiated SSH Build Agent instead of an
        outbound WebSocket daemon (no controller->LAN reverse connectivity or
        /etc/jenkins-agent/secret required).
      '';
    };

    authorizedKeys = mkOption {
      type = types.listOf types.str;
      default = [];
      description = "SSH public keys allowed to log in as jenkins-agent when sshMode = true.";
    };

    controllerUrl = mkOption {
      type = types.str;
      default = "";
      example = "http://127.0.0.1:8080";
      description = "Base URL of the Jenkins controller (used when sshMode = false).";
    };

    agentName = mkOption {
      type = types.str;
      example = "felix-worker";
      description = "Permanent node name configured in Jenkins (Manage Jenkins -> Nodes).";
    };

    secretFile = mkOption {
      type = types.str;
      default = "/etc/jenkins-agent/secret";
      description = ''
        Path to a root/jenkins-agent readable file containing the single-line agent secret.
        The service stays cleanly dormant (ConditionPathExists) until this file exists.
      '';
    };

    workDir = mkOption {
      type = types.str;
      default = "/var/lib/jenkins-agent";
      description = "Persistent remote root directory for Jenkins agent workspaces and caches.";
    };

    javaPackage = mkOption {
      type = types.package;
      default = pkgs.jdk21_headless;
      description = "Java runtime used to execute remoting agent.jar.";
    };

    cpuQuota = mkOption {
      type = types.nullOr types.str;
      default = null;
      example = "1800%";
      description = "Optional systemd CPUQuota cap (e.g. 1800% = 18 threads on a 24-thread CPU).";
    };

    memoryHigh = mkOption {
      type = types.nullOr types.str;
      default = null;
      example = "40G";
      description = "Optional systemd MemoryHigh throttling threshold.";
    };

    memoryMax = mkOption {
      type = types.nullOr types.str;
      default = null;
      example = "48G";
      description = "Optional systemd MemoryMax hard cap.";
    };

    oomScoreAdj = mkOption {
      type = types.ints.between (-1000) 1000;
      default = 300;
      description = "OOM score adjustment so build jobs yield to core system services under pressure.";
    };

    snapshotsDir = mkOption {
      type = types.nullOr types.str;
      default = null;
      example = "/var/lib/conductly-snapshots";
      description = ''
        Optional host directory of verified sanitized Conductly DB snapshots to
        expose read-only inside the agent's mount namespace at
        /var/lib/jenkins/conductly-snapshots while masking controller files in
        /var/lib/jenkins behind a read-only tmpfs.
      '';
    };
  };

  config = mkIf cfg.enable {
    virtualisation.docker.enable = mkDefault true;

    users.groups = {
      ${agentGroup} = {};
    } // optionalAttrs (cfg.snapshotsDir != null) {
      conductly-snapshots = {};
    };
    users.users.${agentUser} = {
      isSystemUser = true;
      description = "Jenkins Build Agent";
      group = agentGroup;
      extraGroups = [ "docker" ] ++ optional (cfg.snapshotsDir != null) "conductly-snapshots";
      home = cfg.workDir;
      createHome = true;
    } // optionalAttrs cfg.sshMode {
      shell = pkgs.bashInteractive;
      openssh.authorizedKeys.keys = cfg.authorizedKeys;
    };

    nix.settings.allowed-users = [ agentUser ];

    environment.systemPackages =
      optionals (!cfg.sshMode) [ agentCtl ]
      ++ optionals cfg.sshMode agentPackages;

    systemd.tmpfiles.rules =
      optionals (!cfg.sshMode) [ "d /etc/jenkins-agent 0750 root ${agentGroup} -" ]
      ++ [ "d ${cfg.workDir} 0750 ${agentUser} ${agentGroup} -" ];

    systemd.tmpfiles.settings = optionalAttrs (cfg.snapshotsDir != null) {
      "10-conductly-snapshots".${cfg.snapshotsDir}.d = {
        user = "root";
        group = "conductly-snapshots";
        mode = "0750";
      };
    };

    # Ensure the Docker bridge network Conductly's Jenkinsfiles expect (`lab-net`) exists.
    systemd.services.jenkins-agent-docker-network = {
      description = "Ensure lab-net Docker bridge exists for Jenkins builds";
      after = [ "docker.service" ];
      wants = [ "docker.service" ];
      wantedBy = [ "multi-user.target" ];
      serviceConfig = {
        Type = "oneshot";
        RemainAfterExit = true;
        ExecStart = pkgs.writeShellScript "ensure-jenkins-lab-net" ''
          set -euo pipefail
          if ! ${pkgs.docker}/bin/docker network inspect lab-net >/dev/null 2>&1; then
            ${pkgs.docker}/bin/docker network create \
              --driver bridge \
              --subnet 172.18.0.0/24 \
              lab-net
          fi
        '';
      };
    };

    systemd.services.jenkins-agent = mkIf (!cfg.sshMode) {
      description = "Jenkins inbound WebSocket agent (${cfg.agentName})";
      after = [ "network-online.target" "docker.service" "jenkins-agent-docker-network.service" ]
        ++ optional config.services.jenkins.enable "jenkins.service";
      wants = [ "network-online.target" "docker.service" "jenkins-agent-docker-network.service" ];
      wantedBy = [ "multi-user.target" ];

      unitConfig = {
        ConditionPathExists = cfg.secretFile;
      };

      path = agentPackages;

      script = ''
        set -euo pipefail
        jar="${cfg.workDir}/agent.jar"
        tmp_jar="${cfg.workDir}/agent.jar.tmp"

        # Refresh agent.jar from the controller so remoting stays in sync with Jenkins upgrades.
        if curl -fsSL --connect-timeout 10 --max-time 60 "${cfg.controllerUrl}/jnlpJars/agent.jar" -o "$tmp_jar"; then
          mv -f "$tmp_jar" "$jar"
        else
          rm -f "$tmp_jar"
          if [ ! -s "$jar" ]; then
            echo "Failed to download agent.jar from ${cfg.controllerUrl} and no cached copy exists" >&2
            exit 1
          fi
        fi

        exec java -Xmx512m -jar "$jar" \
          -url "${cfg.controllerUrl}" \
          -webSocket \
          -name "${cfg.agentName}" \
          -secret @"${cfg.secretFile}" \
          -workDir "${cfg.workDir}"
      '';

      serviceConfig = {
        User = agentUser;
        Group = agentGroup;
        WorkingDirectory = cfg.workDir;
        Restart = "always";
        RestartSec = "10s";
        OOMScoreAdjust = cfg.oomScoreAdj;
      }
      // optionalAttrs (cfg.cpuQuota != null) { CPUQuota = cfg.cpuQuota; }
      // optionalAttrs (cfg.memoryHigh != null) { MemoryHigh = cfg.memoryHigh; }
      // optionalAttrs (cfg.memoryMax != null) { MemoryMax = cfg.memoryMax; }
      // optionalAttrs (cfg.snapshotsDir != null) {
        TemporaryFileSystem = [ "/var/lib/jenkins:ro" ];
        BindReadOnlyPaths = [ "${cfg.snapshotsDir}:/var/lib/jenkins/conductly-snapshots" ];
      };
    };
  };
}
