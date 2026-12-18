{ pkgs, lib, user, ... }:

# ========================================
# Atlas 3.0 user services (felix)
# ========================================
# The nine always-on Atlas 3.0 services in ~/src/atlas. These were hand-written
# files in ~/.config/systemd/user/; Home Manager now writes them there as
# symlinks, so `atlas service status|stop|start|drain` (bin/atlas-service) still
# finds ~/.config/systemd/user/atlas-mariadb.service and uses the real unit
# instead of its `systemd-run` fallback.
#
#   atlas service status          all nine units, ports and running agents
#   atlas stop / atlas start      graceful stop and start in dependency order
#   journalctl --user -u atlas-web -f
#
# Most units run inside the repo's dev shell (`nix develop`). On stop, systemd
# sends SIGTERM and nix exits 143 (128 + 15); SuccessExitStatus=143 keeps a
# clean stop "inactive" instead of "failed".
#
# The router uses KillMode=process: restarting it kills only the router, not
# the agent tmux windows it launched (tmux server `atlas3-router`).
let
  home = "/home/${user}";
  repo = "${home}/src/atlas";
  nix = "/run/current-system/sw/bin/nix";
  inDevShell = cmd: "${nix} develop git+file://${repo} -c ${cmd}";

  # Same PATH the hand-written units used.
  path = lib.concatStringsSep ":" [
    "${home}/.local/bin"
    "${home}/.npm-packages/bin"
    "${home}/.nix-profile/bin"
    "${home}/.local/state/nix/profile/bin"
    "/etc/profiles/per-user/${user}/bin"
    "/run/current-system/sw/bin"
  ];

  runnerEnv = "-${home}/.secrets/atlas-runner.env";

  # Hold MariaDB's start until it accepts TCP connections, so units ordered
  # After= it (web, scheduler, PR listener) start against a live database.
  # Up to 5 minutes: on a fresh machine `nix develop` first downloads the
  # dev shell and `bin/db run` initializes the data directory.
  waitForMariadb = pkgs.writeShellScript "atlas-mariadb-wait" ''
    for _ in $(seq 1 600); do
      if (exec 3<>/dev/tcp/127.0.0.1/3308) 2>/dev/null; then
        exit 0
      fi
      sleep 0.5
    done
    echo "MariaDB did not accept connections on 127.0.0.1:3308 within 5 minutes" >&2
    exit 1
  '';

  # Common [Unit]/[Service]/[Install] for every Atlas unit; per-unit fields
  # are merged on top.
  mkAtlasService =
    { description
    , after ? [ ]
    , wants ? [ ]
    , exec
    , restartSec ? 5
    , killMode ? "control-group"
    , devShell ? true
    , pathPrefix ? [ ]
    , environment ? [ ]
    , environmentFile ? null
    , extraService ? { }
    }: {
      Unit = {
        Description = description;
        After = [ "network-online.target" ] ++ after;
      } // lib.optionalAttrs (wants != [ ]) { Wants = wants; };
      Service = {
        Type = "simple";
        WorkingDirectory = repo;
        Environment = [ "HOME=${home}" ] ++ environment
          ++ [ "PATH=${lib.concatStringsSep ":" (pathPrefix ++ [ path ])}" ];
        ExecStart = if devShell then inDevShell exec else exec;
        Restart = "always";
        RestartSec = restartSec;
        KillMode = killMode;
      }
      // lib.optionalAttrs devShell { SuccessExitStatus = "143"; }
      // lib.optionalAttrs (environmentFile != null) { EnvironmentFile = environmentFile; }
      // extraService;
      Install.WantedBy = [ "default.target" ];
    };
in
{
  # User services start at boot, before anyone logs in (also set by leads.nix).
  users.users.${user}.linger = true;

  home-manager.users.${user}.systemd.user.services = {
    atlas-mariadb = mkAtlasService {
      description = "Atlas 3.0 MariaDB (:3308)";
      exec = "${repo}/bin/db run";
      extraService = {
        ExecStartPost = "${waitForMariadb}";
        TimeoutStartSec = "6min";
      };
    };

    atlas-clickhouse = mkAtlasService {
      description = "Atlas 3.0 ClickHouse Warehouse (:8124)";
      exec = "${repo}/bin/clickhouse";
    };

    atlas-web = mkAtlasService {
      description = "Atlas 3.0 Web Console (:8030, 4 workers)";
      after = [ "atlas-mariadb.service" "atlas-clickhouse.service" ];
      wants = [ "atlas-mariadb.service" "atlas-clickhouse.service" ];
      environment = [ "PHP_CLI_SERVER_WORKERS=4" ];
      exec = "php artisan serve --host=127.0.0.1 --port=8030 --no-reload";
    };

    atlas-reverb = mkAtlasService {
      description = "Atlas 3.0 Laravel Reverb WebSockets (:8031)";
      after = [ "atlas-web.service" ];
      exec = "php artisan reverb:start --host=127.0.0.1 --port=8031";
    };

    # Runs on the user's python3, not the dev shell; /run/wrappers/bin first
    # for setuid helpers the terminals may need.
    atlas-pty = mkAtlasService {
      description = "Atlas 3.0 Runbook PTY Sidecar (:8033, xterm.js terminals)";
      after = [ "atlas-web.service" ];
      devShell = false;
      pathPrefix = [ "/run/wrappers/bin" ];
      exec = "/etc/profiles/per-user/${user}/bin/python3 ${repo}/bin/atlas-pty";
    };

    atlas-router = mkAtlasService {
      description = "Atlas 3.0 Multi-Account Agent Pool Router (:8032)";
      after = [ "atlas-web.service" ];
      wants = [ "atlas-web.service" ];
      environmentFile = runnerEnv;
      environment = [ "ATLAS_WEBHOOK_URL=http://127.0.0.1:8030/api/internal/runner/v1/events" ];
      exec = "${repo}/bin/atlas-router start";
      killMode = "process";
    };

    atlas-scheduler = mkAtlasService {
      description = "Atlas 3.0 Laravel Scheduler (Ingestion & Subscription Pipelines)";
      after = [ "atlas-mariadb.service" "atlas-clickhouse.service" "atlas-web.service" ];
      wants = [ "atlas-mariadb.service" "atlas-clickhouse.service" "atlas-web.service" ];
      exec = "php artisan schedule:work";
      restartSec = 10;
    };

    atlas-pr-listener = mkAtlasService {
      description = "Atlas 3.0 GitHub pull request listener (watches)";
      after = [ "atlas-mariadb.service" ];
      wants = [ "atlas-mariadb.service" ];
      exec = "php artisan atlas:listen-pull-requests";
      restartSec = 10;
    };

    atlas-slack = mkAtlasService {
      description = "Atlas 3.0 Slack Socket Mode Bot (@atlas)";
      after = [ "atlas-web.service" "atlas-router.service" ];
      wants = [ "atlas-web.service" "atlas-router.service" ];
      environmentFile = runnerEnv;
      # Slack member IDs allowed to message the bot (not secrets).
      environment = [ "SLACK_ALLOWED_SENDERS=U06EL4RDNSH,U072SUTF8NB" ];
      exec = "${repo}/bin/atlas-slack";
    };
  };
}
