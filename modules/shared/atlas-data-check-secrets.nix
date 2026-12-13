{ pkgs, lib, secrets, user ? "dustin", ... }:

# agenix-managed read-only credentials for Atlas Conductly data-check snapshots (ATL-2 / ATL-3).
#
# Deployed identically across all Atlas-capable hosts:
#   - NixOS workstations (felix, dell-laptop) via modules/nixos/workstation-secrets.nix
#   - NixOS server (garfield) via modules/nixos/garfield-secrets.nix
#   - macOS hosts (MacBook Pro, future Mac mini) via modules/darwin/secrets.nix
#
# Each secret is guarded by builtins.pathExists so `nix flake check` and host builds
# stay green before the corresponding .age file is populated and locked in flake.lock
# (notably atlas-data-check-gcs-key.age, which is encrypted after Terraform apply).
let
  isDarwin = pkgs.stdenv.hostPlatform.isDarwin;
  homeDir = if isDarwin then "/Users/${user}" else "/home/${user}";
  secretGroup = if isDarwin then "staff" else "users";

  mkSecret = { fileName, targetName }:
    let
      ageFile = "${secrets}/${fileName}";
    in
    lib.optionalAttrs (builtins.pathExists ageFile) {
      ${targetName} = {
        file = ageFile;
        path = "${homeDir}/.secrets/${targetName}";
        owner = user;
        group = secretGroup;
        mode = "0400";
        symlink = false;
      };
    };
in
{
  age.secrets =
    (mkSecret {
      fileName = "atlas-data-check-gcs-key.age";
      targetName = "atlas-data-check-gcs-key.json";
    })
    // (mkSecret {
      fileName = "atlas-data-check-decryption-key.age";
      targetName = "atlas-data-check-decryption-key";
    })
    // (mkSecret {
      fileName = "atlas-data-check-signing-secret.age";
      targetName = "atlas-data-check-signing-secret";
    });
}
