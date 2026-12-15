{ pkgs, lib, secrets, user ? "dustin", ... }:

# agenix-managed read-only credentials for Conductly production logs (ATL-279 / CON-1685).
#
# Deployed identically across all Atlas-capable hosts:
#   - NixOS workstations (felix, dell-laptop) via modules/nixos/workstation-secrets.nix
#   - NixOS server (garfield) via modules/nixos/garfield-secrets.nix
#   - macOS hosts (MacBook Pro, future Mac mini) via modules/darwin/secrets.nix
#
# Guarded by builtins.pathExists so builds stay green before atlas-logs-gcs-key.age
# is encrypted and locked in flake.lock. Uses symlink = true so restic backups of
# regular files under ~ do not copy decrypted key material.
let
  isDarwin = pkgs.stdenv.hostPlatform.isDarwin;
  homeDir = if isDarwin then "/Users/${user}" else "/home/${user}";
  ageFile = "${secrets}/atlas-logs-gcs-key.age";
in
{
  age.secrets = lib.optionalAttrs (builtins.pathExists ageFile) {
    "atlas-logs-gcs-key.json" = {
      file = ageFile;
      path = "${homeDir}/.secrets/atlas-logs-gcs-key.json";
      owner = user;
      group = if isDarwin then "staff" else "users";
      mode = "0400";
      symlink = true;
    };
  };
}
