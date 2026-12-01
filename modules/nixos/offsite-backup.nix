{ pkgs, lib, ... }:

# Nightly encrypted backup of felix's home directory to Backblaze B2 (restic,
# through B2's S3-compatible API, which restic recommends over its native b2
# backend).
#
# Credentials are NOT in this repo. The job is skipped until all three files
# below exist; create them once with sudo (root:root, mode 0600):
#
#   /etc/restic/b2-repository  one line: s3:https://<S3 endpoint>/<bucket>/felix
#   /etc/restic/b2.env         AWS_ACCESS_KEY_ID=<keyID>
#                              AWS_SECRET_ACCESS_KEY=<applicationKey>
#   /etc/restic/b2-password    the restic repository password (also keep it in
#                              1Password: without it the backup is unreadable)
#
# Run once by hand:      sudo systemctl start restic-backups-b2
# List snapshots:        sudo restic-b2 snapshots
# Restore one path:      sudo restic-b2 restore latest --target /tmp/r --include /home/dustin/vault
#
# What is left out is either reinstallable (games, dependency folders,
# caches, app installs) or kept elsewhere (Chrome and Slack sync to their own
# accounts). The whole-disk inventory (life-os inventory.yaml, T07) decides
# what else belongs here; until then this errs toward including things.

let
  user = "dustin";
  home = "/home/${user}";
  conf = "/etc/restic";
in
{
  # leadscraper and any other local Postgres databases, dumped nightly at
  # 01:15 to /var/backup/postgresql, which the restic job then picks up.
  services.postgresqlBackup = {
    enable = true;
    compression = "zstd";
  };

  services.restic.backups.b2 = {
    initialize = true;
    repositoryFile = "${conf}/b2-repository";
    environmentFile = "${conf}/b2.env";
    passwordFile = "${conf}/b2-password";

    paths = [ home "/var/backup/postgresql" ];

    exclude = [
      # Dependencies and build output, rebuilt from lockfiles
      "node_modules"
      "vendor"
      ".devenv"
      ".direnv"
      ".turbo"
      ".next"

      # Caches and indexes
      "${home}/.cache"
      "${home}/.npm"
      "${home}/.npm-packages"
      "${home}/.bun"
      "${home}/.local/share/pnpm"
      "${home}/.local/share/baloo"
      "${home}/.local/share/Trash"
      "${home}/.local/share/claude/versions"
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

      # Atlas's live MariaDB files; the dump made below is backed up instead
      "${home}/.local/share/atlas/mariadb"

      # Symlink back to ~/src; listed so a future change can't double-count it
      "${home}/.local/share/src"
    ];

    extraBackupArgs = [ "--exclude-caches" "--one-file-system" ];

    # Atlas 2.0's MariaDB (bin/db in ~/src/atlas-2.0) uses socket auth as
    # ${user}. Dump it only when it is running; a stopped server is not an error.
    backupPrepareCommand = ''
      sock=${home}/.local/share/atlas/mariadb.sock
      if [ -S "$sock" ]; then
        ${pkgs.util-linux}/bin/runuser -u ${user} -- \
          ${pkgs.mariadb}/bin/mariadb-dump --socket="$sock" --single-transaction \
          --databases atlas > ${home}/.local/share/atlas/backups/nightly.sql.tmp \
          && mv ${home}/.local/share/atlas/backups/nightly.sql.tmp \
                ${home}/.local/share/atlas/backups/nightly.sql \
          || echo "Atlas dump failed; continuing with the file backup"
      fi
    '';

    timerConfig = {
      OnCalendar = "03:30";
      RandomizedDelaySec = "30m";
      Persistent = true; # runs at next boot if felix was off at 03:30
    };

    pruneOpts = [ "--keep-daily 7" "--keep-weekly 5" "--keep-monthly 12" ];

    # After each run, read back 2% of the stored data so silent corruption
    # shows up as a failed unit instead of at restore time.
    runCheck = true;
    checkOpts = [ "--read-data-subset=2%" ];
  };

  # Until the credentials exist the timer fires and the unit is skipped,
  # instead of failing every night.
  systemd.services.restic-backups-b2.unitConfig.ConditionPathExists = [
    "${conf}/b2-repository"
    "${conf}/b2.env"
    "${conf}/b2-password"
  ];

  systemd.tmpfiles.rules = [ "d ${conf} 0700 root root -" ];
}
