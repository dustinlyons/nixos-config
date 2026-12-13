{ pkgs, lib, secrets, user, ... }:

# Enable only after Dustin encrypts the production reader key and the
# secrets input is updated. Keep the home-directory link out of backups
# of regular files by letting agenix manage the target at runtime.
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
