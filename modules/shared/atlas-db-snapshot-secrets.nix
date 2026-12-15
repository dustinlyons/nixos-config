{ pkgs, lib, secrets, user ? "dustin", ... }:

# agenix-managed read-only credentials for nightly local Conductly DB snapshot
# restores from GCS (CON-1659).
#
# Deployed identically across all Atlas-capable hosts:
#   - NixOS workstations (felix, dell-laptop) via modules/nixos/workstation-secrets.nix
#   - NixOS server (garfield) via modules/nixos/garfield-secrets.nix
#   - macOS hosts (MacBook Pro, future Mac mini) via modules/darwin/secrets.nix
#
# Guarded by builtins.pathExists so builds stay green before atlas-db-snapshot-gcs-key.age
# is encrypted and locked in flake.lock. Uses symlink = true so restic backups of
# regular files under ~ do not copy decrypted key material.
let
  isDarwin = pkgs.stdenv.hostPlatform.isDarwin;
  homeDir = if isDarwin then "/Users/${user}" else "/home/${user}";
  ageFile = "${secrets}/atlas-db-snapshot-gcs-key.age";
in
{
  age.secrets = lib.optionalAttrs (builtins.pathExists ageFile) {
    "atlas-db-snapshot-gcs-key.json" = {
      file = ageFile;
      path = "${homeDir}/.secrets/atlas-db-snapshot-gcs-key.json";
      owner = user;
      group = if isDarwin then "staff" else "users";
      mode = "0400";
      symlink = true;
    };
  };
}
