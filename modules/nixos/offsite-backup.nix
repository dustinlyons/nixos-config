{ pkgs, lib, ... }:

# Nightly encrypted restic backups of felix's home directory to two places:
#
#   garfield  sftp to the `restic` user on garfield (/srv/restic/felix), LAN,
#             fast restores. garfield's side is modules/nixos/restic-target.nix.
#   gcs       Google Cloud Storage via restic's native `gs:` backend. The
#             offsite copy.
#
# Both repositories use the same restic password. Neither job runs until the
# files it needs exist; create them once with sudo (root:root, mode 0600):
#
#   /etc/restic/password        the restic repository password. Keep it in
#                               1Password too: without it both backups are
#                               unreadable. (Moves to agenix when felix gets
#                               agenix back, DR plan Phase 3.)
#   /etc/restic/gcs-repository  gcs only. One line: gs:<bucket>:/felix
#   /etc/restic/gcs.env         gcs only. GOOGLE_PROJECT_ID=<project-id>
#                                         GOOGLE_APPLICATION_CREDENTIALS=/etc/restic/gcs-key.json
#   /etc/restic/gcs-key.json    gcs only. Service account JSON key scoped to the bucket
#                               (roles/storage.objectAdmin on the bucket).
#
# garfield needs no extra secret: root on felix logs in with felix's SSH host
# key, which garfield's restic user accepts for sftp only.
#
# Run once by hand:   sudo systemctl start restic-backups-garfield restic-backups-gcs
# List snapshots:     sudo restic-garfield snapshots   (or restic-gcs)
# Restore one path:   sudo restic-garfield restore latest --target /tmp/r --include /home/dustin/vault
#
# Checks and alerts:
#   every run         reads back 2% of the stored data (runCheck)
#   daily, 09:00      restic-freshness: newest snapshot in each repository and
#                     the database dumps are under 36 hours old
#   monthly           restic-restore-test: restores the dumps from each
#                     repository and checks they are complete
#   any failure       backup-alert@: desktop notification on felix, and an
#                     ATL ticket in Atlas (at most one a day per unit)
#
# What is left out is either reinstallable (games, dependency folders, caches,
# app installs), kept elsewhere (Chrome and Slack sync to their own accounts),
# or a live database file whose dump is backed up instead.

let
  user = "dustin";
  home = "/home/${user}";
  conf = "/etc/restic";
  dumps = "${home}/.local/state/db-dumps";
  maxAgeHours = 36;
  repos = [ "garfield" "gcs" ];

  # Consistent copies of the live databases, taken before each backup. Runs as
  # root and drops to ${user}, who owns the MariaDB sockets and margin.db.
  # A server that is not running is skipped, not an error. A dump that fails
  # does not stop the file backup; it is recorded in FAILED, which
  # restic-freshness turns into an alert.
  dbDumps = pkgs.writeShellApplication {
    name = "felix-db-dumps";
    runtimeInputs = with pkgs; [ coreutils util-linux mariadb sqlite gnugrep ];
    text = ''
      # Both backup jobs call this; never let two runs write the same files.
      exec 9>/run/felix-db-dumps.lock
      flock 9

      as_user() { runuser -u ${user} -- "$@"; }
      as_user mkdir -p ${dumps}
      as_user rm -f ${dumps}/FAILED
      failed=()

      # $1 dump name, $2 socket, $3 database
      dump_mariadb() {
        local out=${dumps}/$1.sql
        if [ ! -S "$2" ]; then
          echo "$1: no server at $2, skipped"
          return
        fi
        if as_user mariadb-dump --socket="$2" --single-transaction --routines --events \
              --databases "$3" > "$out.tmp" \
            && tail -n 1 "$out.tmp" | grep -q 'Dump completed'; then
          chown ${user}:users "$out.tmp"
          mv "$out.tmp" "$out"
          echo "$1: dumped"
        else
          rm -f "$out.tmp"
          failed+=("$1")
        fi
      }

      dump_mariadb atlas3 ${home}/.local/share/atlas-3/mariadb.sock atlas3
      dump_mariadb atlas2 ${home}/.local/share/atlas/mariadb.sock atlas

      margin=${home}/.local/share/margin/margin.db
      if [ -f "$margin" ]; then
        if as_user sqlite3 "$margin" ".backup '${dumps}/margin.db.tmp'"; then
          mv ${dumps}/margin.db.tmp ${dumps}/margin.db
          echo "margin: backed up"
        else
          as_user rm -f ${dumps}/margin.db.tmp
          failed+=(margin)
        fi
      fi

      # leadscraper and the other local Postgres databases are dumped by
      # services.postgresqlBackup at 01:15 into /var/backup/postgresql.

      if [ ''${#failed[@]} -gt 0 ]; then
        printf '%s\n' "''${failed[@]}" | as_user tee ${dumps}/FAILED >&2
        echo "Dump failed: ''${failed[*]}; continuing with the file backup" >&2
      fi
    '';
  };

  # restic exclude patterns without a leading slash match at any depth.
  exclude = [
    # Dependencies, build output and logs, rebuilt from lockfiles
    "node_modules"
    "vendor"
    ".devenv"
    ".direnv"
    ".turbo"
    ".next"
    "storage/logs"

    # Caches and indexes
    "${home}/.cache"
    "${home}/.npm"
    "${home}/.npm-packages"
    "${home}/.bun"
    "${home}/.local/share/pnpm"
    "${home}/.local/share/baloo"
    "${home}/.local/share/Trash"
    "${home}/.local/share/claude/versions"
    "${home}/.claude/plugins/cache"
    "${home}/.config/intelephense"

    # Games and emulators (re-downloadable). Eden is kept: its nand holds saves.
    "${home}/.local/share/Steam"
    "${home}/.steam"
    "${home}/.local/share/umu"
    "${home}/Games"
    "${home}/windows"

    # Large media and app installs, pending the inventory
    "${home}/video"
    "${home}/Unity"

    # Apps that sync to their own accounts
    "${home}/.config/google-chrome"
    "${home}/.config/google-chrome.backup.*"
    "${home}/.config/chromium"
    "${home}/.config/Slack"
    "${home}/.config/discord"
    "${home}/.config/CurseForge"

    # Cloud-mounted filesystems (already stored in Google Drive; root cannot
    # lstat user FUSE mounts without allow_other, causing restic to exit 3
    # even with --one-file-system)
    "${home}/GoogleDrive"

    # Live database files; the copies in ${dumps} are backed up instead
    "${home}/.local/share/atlas/mariadb"
    "${home}/.local/share/atlas-3/mariadb"
    "${home}/.local/share/margin/margin.db"
    "${home}/.local/share/margin/margin.db-*"

    # Symlink back to ~/src; listed so a future change can't double-count it
    "${home}/.local/share/src"
  ];

  backup = {
    initialize = true;
    passwordFile = "${conf}/password";
    paths = [ home "/var/backup/postgresql" ];
    inherit exclude;
    extraBackupArgs = [ "--exclude-caches" "--one-file-system" ];
    backupPrepareCommand = lib.getExe dbDumps;
    pruneOpts = [ "--keep-daily 7" "--keep-weekly 5" "--keep-monthly 12" ];
    # Read back 2% of the stored data after each run, so silent corruption
    # shows up as a failed unit instead of at restore time.
    runCheck = true;
    checkOpts = [ "--read-data-subset=2%" ];
  };

  restic = name: "/run/current-system/sw/bin/restic-${name}";

  # Fails if either repository's newest snapshot, or a dump, is too old. This
  # is what catches a job that silently stops running.
  freshness = pkgs.writeShellApplication {
    name = "restic-freshness";
    runtimeInputs = with pkgs; [ coreutils jq ];
    text = ''
      now=$(date +%s)
      max=$(( ${toString maxAgeHours} * 3600 ))
      problems=()

      for repo in ${lib.concatStringsSep " " repos}; do
        latest=$("/run/current-system/sw/bin/restic-$repo" snapshots --latest 1 --json \
          | jq -r 'max_by(.time) | .time // empty') || latest=""
        if [ -z "$latest" ]; then
          problems+=("$repo: no snapshots, or the repository could not be read")
          continue
        fi
        age=$(( now - $(date -d "$latest" +%s) ))
        if [ "$age" -gt "$max" ]; then
          problems+=("$repo: newest snapshot is $(( age / 3600 ))h old ($latest)")
        else
          echo "$repo: newest snapshot $(( age / 3600 ))h old"
        fi
      done

      for f in atlas3.sql margin.db; do
        if [ ! -f ${dumps}/$f ]; then
          problems+=("dump $f is missing")
        elif [ $(( now - $(stat -c %Y ${dumps}/$f) )) -gt "$max" ]; then
          problems+=("dump $f is older than ${toString maxAgeHours}h")
        fi
      done
      if [ -s ${dumps}/FAILED ]; then
        problems+=("last dump run failed: $(tr '\n' ' ' < ${dumps}/FAILED)")
      fi

      if [ ''${#problems[@]} -gt 0 ]; then
        printf '%s\n' "''${problems[@]}" >&2
        exit 1
      fi
      echo "All backups fresh"
    '';
  };

  # Restores the database dumps from each repository's newest snapshot into a
  # scratch directory and checks they are complete and readable.
  restoreTest = pkgs.writeShellApplication {
    name = "restic-restore-test";
    runtimeInputs = with pkgs; [ coreutils sqlite gnugrep ];
    text = ''
      scratch=$(mktemp -d /var/tmp/restic-restore-test.XXXXXX)
      trap 'rm -rf "$scratch"' EXIT
      failed=0

      for repo in ${lib.concatStringsSep " " repos}; do
        target=$scratch/$repo
        if ! "/run/current-system/sw/bin/restic-$repo" restore latest \
            --target "$target" --include ${dumps}; then
          echo "$repo: restore failed" >&2
          failed=1
          continue
        fi
        sql=$target${dumps}/atlas3.sql
        db=$target${dumps}/margin.db
        if tail -n 1 "$sql" | grep -q 'Dump completed'; then
          echo "$repo: atlas3.sql complete ($(du -h "$sql" | cut -f1))"
        else
          echo "$repo: atlas3.sql missing or truncated" >&2
          failed=1
        fi
        if [ "$(sqlite3 "$db" 'PRAGMA quick_check' 2>&1)" = ok ]; then
          echo "$repo: margin.db passes quick_check ($(du -h "$db" | cut -f1))"
        else
          echo "$repo: margin.db missing or corrupt" >&2
          failed=1
        fi
      done

      exit "$failed"
    '';
  };

  # Called by OnFailure with the failed unit's name. Notifies the desktop and
  # files an ATL ticket so the failure reaches Atlas's queue, not just a popup.
  alert = pkgs.writeShellApplication {
    name = "backup-alert";
    runtimeInputs = with pkgs; [ coreutils systemd util-linux libnotify python3 ];
    text = ''
      unit=$1
      log=$(journalctl -u "$unit" -n 15 --no-pager -o cat 2>/dev/null || true)

      runuser -u ${user} -- env DBUS_SESSION_BUS_ADDRESS="unix:path=/run/user/$(id -u ${user})/bus" \
        notify-send --urgency=critical --app-name=Backups "$unit failed" \
        "journalctl -u $unit for details" || true

      # One ticket a day per unit, so a broken night does not open a ticket
      # for every retry.
      stamp=/var/lib/backup-alert/$unit.$(date +%F)
      [ -e "$stamp" ] && exit 0
      if runuser -u ${user} -- env HOME=${home} ${home}/.local/bin/atlas-ticket create \
          --prefix ATL --org sre --type ops --priority 2 \
          --area "Platform & Infrastructure" \
          --title "felix backup failing: $unit" \
          --problem "$unit failed on felix at $(date '+%F %H:%M'). Last log lines:
      $log" \
          --fix "Read journalctl -u $unit on felix, fix the cause, then re-run: sudo systemctl start $unit" \
          --criterion "sudo systemctl start $unit succeeds" \
          --criterion "sudo systemctl start restic-freshness succeeds"; then
        touch "$stamp"
      fi
    '';
  };

  onFailure = { unitConfig.OnFailure = [ "backup-alert@%n.service" ]; };
in
{
  # leadscraper and any other local Postgres databases, dumped nightly at
  # 01:15 to /var/backup/postgresql, which the restic jobs then pick up.
  services.postgresqlBackup = {
    enable = true;
    compression = "zstd";
  };

  services.restic.backups = {
    garfield = backup // {
      repository = "sftp:restic@garfield:/srv/restic/felix";
      extraOptions = [
        "sftp.command='ssh restic@garfield -i /etc/ssh/ssh_host_ed25519_key -o BatchMode=yes -s sftp'"
      ];
      timerConfig = {
        OnCalendar = "02:30";
        RandomizedDelaySec = "15m";
        Persistent = true; # runs at next boot if felix was off
      };
    };

    gcs = backup // {
      repositoryFile = "${conf}/gcs-repository";
      environmentFile = "${conf}/gcs.env";
      timerConfig = {
        OnCalendar = "03:30";
        RandomizedDelaySec = "30m";
        Persistent = true;
      };
    };
  };

  # garfield's host key, so root's ssh can verify it without a prompt.
  programs.ssh.knownHosts.garfield = {
    hostNames = [ "garfield" "10.0.10.134" ];
    publicKey = "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIJsWsJX0vAXLYYGhNT6adRRz4iHJahpvMPE+5BLse3Bz";
  };

  systemd = {
    services = {
      # Until the credentials exist the timers fire and the units are skipped,
      # instead of failing every night.
      restic-backups-garfield = lib.recursiveUpdate onFailure {
        unitConfig.ConditionPathExists = [ "${conf}/password" ];
      };
      restic-backups-gcs = lib.recursiveUpdate onFailure {
        unitConfig.ConditionPathExists = [
          "${conf}/password"
          "${conf}/gcs-repository"
          "${conf}/gcs.env"
          "${conf}/gcs-key.json"
        ];
      };

      restic-freshness = lib.recursiveUpdate onFailure {
        description = "Check felix's restic backups and database dumps are recent";
        unitConfig.ConditionPathExists = [
          "${conf}/password"
          "${conf}/gcs-repository"
          "${conf}/gcs.env"
          "${conf}/gcs-key.json"
        ];
        serviceConfig = { Type = "oneshot"; ExecStart = lib.getExe freshness; };
      };

      restic-restore-test = lib.recursiveUpdate onFailure {
        description = "Restore felix's database dumps from both restic repositories and verify them";
        unitConfig.ConditionPathExists = [
          "${conf}/password"
          "${conf}/gcs-repository"
          "${conf}/gcs.env"
          "${conf}/gcs-key.json"
        ];
        serviceConfig = { Type = "oneshot"; ExecStart = lib.getExe restoreTest; };
      };

      "backup-alert@" = {
        description = "Report the failed backup unit %i";
        serviceConfig = {
          Type = "oneshot";
          ExecStart = "${lib.getExe alert} %i";
          StateDirectory = "backup-alert";
        };
      };
    };

    timers = {
      restic-freshness = {
        wantedBy = [ "timers.target" ];
        timerConfig = { OnCalendar = "09:00"; Persistent = true; };
      };
      restic-restore-test = {
        wantedBy = [ "timers.target" ];
        timerConfig = { OnCalendar = "monthly"; RandomizedDelaySec = "6h"; Persistent = true; };
      };
    };

    tmpfiles.rules = [
      "d ${conf} 0700 root root -"
      "d ${dumps} 0700 ${user} users -"
    ];
  };
}
