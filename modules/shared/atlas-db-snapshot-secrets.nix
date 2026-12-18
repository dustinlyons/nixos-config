{ pkgs, lib, secrets, user ? "dustin", ... }:

# agenix-managed read-only credentials for Conductly DB snapshot restores from
# GCS (`conductly-db-backups-production`, CON-1659).
#
# Security boundary:
#   - On NixOS (felix, garfield, dell-laptop), the backup bucket holds raw
#     unmasked disaster-recovery dumps, so the key is root-only (0400 root:root)
#     at /etc/atlas-db-snapshot/gcs-key.json. Autonomous agents and interactive
#     user processes running as `dustin` cannot read it; only the privileged
#     `atlas-db-snapshot-refresh.service` loader reads it, sanitizes the dump,
#     and deletes the raw archive inside a root-only RuntimeDirectory.
#   - On macOS (Darwin), where there is no root systemd loader, it remains
#     deployed to ~/.secrets/atlas-db-snapshot-gcs-key.json (0400 user:staff).
#
# Guarded by builtins.pathExists so builds stay green before
# atlas-db-snapshot-gcs-key.age is encrypted and locked in flake.lock. Uses
# symlink = true so restic backups of regular files under ~ do not copy
# decrypted key material.
let
  isDarwin = pkgs.stdenv.hostPlatform.isDarwin;
  homeDir = if isDarwin then "/Users/${user}" else "/home/${user}";
  ageFile = "${secrets}/atlas-db-snapshot-gcs-key.age";
in
{
  age.secrets = lib.optionalAttrs (builtins.pathExists ageFile) {
    "atlas-db-snapshot-gcs-key.json" = {
      file = ageFile;
      path = if isDarwin
        then "${homeDir}/.secrets/atlas-db-snapshot-gcs-key.json"
        else "/etc/atlas-db-snapshot/gcs-key.json";
      owner = if isDarwin then user else "root";
      group = if isDarwin then "staff" else "root";
      mode = "0400";
      symlink = true;
    };
  };
}
