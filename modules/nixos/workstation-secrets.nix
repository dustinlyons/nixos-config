{ secrets, user, ... }:

# agenix-managed secrets for NixOS workstations (felix, dell-laptop).
#
# Replaces the retired modules/nixos/secrets.nix (which had broken syncthing
# paths and was commented out on felix). Each secret in dustinlyons/nix-secrets
# is encrypted to dustin's recovery key (~/.ssh/id_ed25519_agenix) plus the
# workstation host SSH keys (/etc/ssh/ssh_host_ed25519_key.pub) so decryption
# runs unattended at boot.
#
# Once ATL-15 restic credentials (/etc/restic/password, gcs-repository, gcs.env, gcs-key.json)
# are added to nix-secrets, declare them here targeting /etc/restic/*.
{
  imports = [
    ../shared/agenix.nix
    ../shared/dot-secrets.nix
    ../shared/atlas-data-check-secrets.nix
    ../shared/atlas-logs-secrets.nix
    ../shared/atlas-db-snapshot-secrets.nix
  ];

  systemd.tmpfiles.rules = [
    "d /home/${user}/.secrets 0700 ${user} users -"
    "d /etc/atlas-db-snapshot 0700 root root -"
    # Remove legacy user-readable symlink now that the raw DB backup GCS key is root-only.
    "r /home/${user}/.secrets/atlas-db-snapshot-gcs-key.json - - - -"
  ];

  age.identityPaths = [
    "/etc/ssh/ssh_host_ed25519_key"
    "/home/${user}/.ssh/id_ed25519_agenix"
  ];

  age.secrets = {
    "github-ssh-key" = {
      symlink = false;
      path = "/home/${user}/.ssh/id_github";
      file = "${secrets}/github-ssh-key.age";
      mode = "0600";
      owner = user;
      group = "users";
    };

    "github-signing-key" = {
      symlink = false;
      path = "/home/${user}/.ssh/pgp_github.key";
      file = "${secrets}/github-signing-key.age";
      mode = "0600";
      owner = user;
      group = "users";
    };
  };
}
