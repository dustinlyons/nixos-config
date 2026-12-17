{ config, lib, pkgs, user, ... }:

with lib;

let
  cfg = config.services.jenkinsWowGate;
in
{
  options.services.jenkinsWowGate = {
    enable = mkEnableOption "Automatically mark the local Jenkins agent offline while World of Warcraft is running";

    controllerUrl = mkOption {
      type = types.str;
      default = "http://127.0.0.1:8080";
      description = "Base URL of the Jenkins controller.";
    };

    agentName = mkOption {
      type = types.str;
      default = "felix-worker";
      description = "Jenkins permanent node name to toggle temporarily offline while WoW is running.";
    };

    jenkinsUser = mkOption {
      type = types.str;
      default = user;
      description = "Jenkins username paired with tokenFile for API authentication.";
    };

    tokenFile = mkOption {
      type = types.str;
      default = "/home/${user}/.secrets/jenkins-api-token";
      description = "Path to the Jenkins API token file.";
    };

    intervalSec = mkOption {
      type = types.ints.positive;
      default = 15;
      description = "How often (seconds) to check whether WoW is running.";
    };

    offlineReason = mkOption {
      type = types.str;
      default = "WoW is running on felix";
      description = ''
        Exact offline reason string stamped by this gate. The gate only brings the
        agent back online when its current offline reason matches this string, so
        manual offline toggles in the Jenkins UI are never overwritten.
      '';
    };
  };

  config = mkIf cfg.enable {
    systemd.services.jenkins-wow-gate = {
      description = "Sync Jenkins ${cfg.agentName} online/offline state with World of Warcraft";
      after = optional config.services.jenkins.enable "jenkins.service";
      unitConfig = {
        ConditionPathExists = cfg.tokenFile;
      };
      path = [ pkgs.coreutils pkgs.curl pkgs.jq pkgs.procps ];
      script = ''
        set -euo pipefail

        token="$(tr -d '\r\n' < "${cfg.tokenFile}")"
        if [ -z "$token" ]; then
          exit 0
        fi

        auth="${cfg.jenkinsUser}:$token"
        node_url="${cfg.controllerUrl}/computer/${cfg.agentName}"

        # If Jenkins or the node does not exist yet (e.g. before cutover), exit cleanly.
        node_json="$(curl -fsS --connect-timeout 3 --max-time 8 -u "$auth" \
          "$node_url/api/json?tree=temporarilyOffline,offlineCauseReason" 2>/dev/null || true)"
        if [ -z "$node_json" ]; then
          exit 0
        fi

        temp_offline="$(printf '%s' "$node_json" | jq -r '.temporarilyOffline // false')"
        current_reason="$(printf '%s' "$node_json" | jq -r '.offlineCauseReason // ""')"

        wow_running=0
        if pgrep -fi '(^|/)(Wow|WowClassic|WowT|Battle\.net)(\.exe)?($|[[:space:]])' >/dev/null 2>&1; then
          wow_running=1
        fi

        desired_reason="${cfg.offlineReason}"

        fetch_crumb() {
          local crumb_json field value
          crumb_json="$(curl -fsS --connect-timeout 3 --max-time 8 -u "$auth" \
            "${cfg.controllerUrl}/crumbIssuer/api/json" 2>/dev/null || true)"
          if [ -n "$crumb_json" ]; then
            field="$(printf '%s' "$crumb_json" | jq -r '.crumbRequestField // ""')"
            value="$(printf '%s' "$crumb_json" | jq -r '.crumb // ""')"
            if [ -n "$field" ] && [ -n "$value" ]; then
              printf '%s: %s' "$field" "$value"
            fi
          fi
        }

        if [ "$wow_running" -eq 1 ] && [ "$temp_offline" != "true" ]; then
          crumb_header="$(fetch_crumb)"
          if [ -n "$crumb_header" ]; then
            curl -fsS --connect-timeout 3 --max-time 10 -u "$auth" \
              -H "$crumb_header" \
              -X POST --data-urlencode "offlineMessage=$desired_reason" \
              "$node_url/toggleOffline" >/dev/null
          else
            curl -fsS --connect-timeout 3 --max-time 10 -u "$auth" \
              -X POST --data-urlencode "offlineMessage=$desired_reason" \
              "$node_url/toggleOffline" >/dev/null
          fi
          echo "Marked Jenkins node ${cfg.agentName} offline ($desired_reason)"
        elif [ "$wow_running" -eq 0 ] && [ "$temp_offline" = "true" ] && [ "$current_reason" = "$desired_reason" ]; then
          crumb_header="$(fetch_crumb)"
          if [ -n "$crumb_header" ]; then
            curl -fsS --connect-timeout 3 --max-time 10 -u "$auth" \
              -H "$crumb_header" \
              -X POST "$node_url/toggleOffline" >/dev/null
          else
            curl -fsS --connect-timeout 3 --max-time 10 -u "$auth" \
              -X POST "$node_url/toggleOffline" >/dev/null
          fi
          echo "Brought Jenkins node ${cfg.agentName} back online (WoW exited)"
        fi
      '';
      serviceConfig = {
        Type = "oneshot";
        User = user;
        Group = "users";
      };
    };

    systemd.timers.jenkins-wow-gate = {
      description = "Poll WoW process state for Jenkins ${cfg.agentName} gate";
      wantedBy = [ "timers.target" ];
      timerConfig = {
        OnBootSec = "30s";
        OnUnitActiveSec = "${toString cfg.intervalSec}s";
        AccuracySec = "5s";
      };
    };
  };
}
