{ pkgs, ... }:

# garfield's side of felix's nightly restic backup (modules/nixos/offsite-backup.nix
# on felix). felix's root logs in as `restic` with felix's SSH host key and
# can only run sftp-server: no shell, no forwarding, no other commands.
#
# The repository lives in /srv/restic/felix and is encrypted by restic on
# felix; garfield never holds the password.
let
  felixHostKey = "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIBgXgCqURWh0curek3Pvr9U5P8dokfSRNJ3ItHlSGKtR root@felix";
in
{
  users.groups.restic = { };
  users.users.restic = {
    isSystemUser = true;
    group = "restic";
    home = "/srv/restic";
    createHome = true;
    # sshd runs the forced command through the login shell, so it cannot be nologin.
    shell = pkgs.bashInteractive;
    openssh.authorizedKeys.keys = [
      ''restrict,command="${pkgs.openssh}/libexec/sftp-server" ${felixHostKey}''
    ];
  };

  systemd.tmpfiles.rules = [
    "d /srv/restic 0700 restic restic -"
    "d /srv/restic/felix 0700 restic restic -"
  ];
}
