# Declarative GPT + ext4 disk layout used by `disko` during `nix run .#install`.
# Disk name comes from `hosts.nixos.disk` in user.nix (e.g. "nvme0n1" or "sda").
# Other layouts (LUKS, Btrfs, ZFS): https://github.com/nix-community/disko/tree/master/example
{
  userConfig ? import ../../user.nix,
  ...
}:

{
  disko.devices = {
    disk.main = {
      type = "disk";
      device = "/dev/${userConfig.hosts.nixos.disk}";
      content = {
        type = "gpt";
        partitions = {
          ESP = {
            type = "EF00";
            size = "512M";
            content = {
              type = "filesystem";
              format = "vfat";
              mountpoint = "/boot";
              mountOptions = [ "umask=0077" ];
            };
          };
          root = {
            size = "100%";
            content = {
              type = "filesystem";
              format = "ext4";
              mountpoint = "/";
            };
          };
        };
      };
    };
  };
}
