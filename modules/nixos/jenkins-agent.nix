{ config, lib, pkgs, ... }:

with lib;

let
  cfg = config.services.jenkinsAgent;
  agentUser = "jenkins-agent";
  agentGroup = "jenkins-agent";
in
{
  options.services.jenkinsAgent = {
    enable = mkEnableOption "Jenkins inbound WebSocket build agent";

    controllerUrl = mkOption {
      type = types.str;
      example = "http://127.0.0.1:8080";
      description = "Base URL of the Jenkins controller (e.g. http://127.0.0.1:8080 or http://192.168.0.169:8081).";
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
  };

  config = mkIf cfg.enable {
    virtualisation.docker.enable = mkDefault true;

    users.groups.${agentGroup} = {};
    users.users.${agentUser} = {
      isSystemUser = true;
      description = "Jenkins Inbound Build Agent";
      group = agentGroup;
      extraGroups = [ "docker" ];
      home = cfg.workDir;
      createHome = true;
    };

    nix.settings.allowed-users = [ agentUser ];

    systemd.tmpfiles.rules = [
      "d /etc/jenkins-agent 0750 root ${agentGroup} -"
      "d ${cfg.workDir} 0750 ${agentUser} ${agentGroup} -"
    ];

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

    systemd.services.jenkins-agent = {
      description = "Jenkins inbound WebSocket agent (${cfg.agentName})";
      after = [ "network-online.target" "docker.service" "jenkins-agent-docker-network.service" ]
        ++ optional config.services.jenkins.enable "jenkins.service";
      wants = [ "network-online.target" "docker.service" "jenkins-agent-docker-network.service" ];
      wantedBy = [ "multi-user.target" ];

      unitConfig = {
        ConditionPathExists = cfg.secretFile;
      };

      path = [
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
      // optionalAttrs (cfg.memoryMax != null) { MemoryMax = cfg.memoryMax; };
    };
  };
}
