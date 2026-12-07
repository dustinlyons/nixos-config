{ lib, ... }:

# Declarative Disko layout for the Dell laptop (and Phase 4 empty-disk VM drill):
#   - 2 GB FAT32 EFI System Partition at /boot (comfortably holds 10+ generations)
#   - Full-disk LUKS2 encryption ("crypted") with SSD TRIM (allowDiscards)
#   - LVM volume group ("pool") inside LUKS containing:
#       * encrypted swap LV (32G default, resumeDevice = true for hibernation)
#       * encrypted ext4 root LV (100%FREE) mounted at /
#
# During `nixos-anywhere` installation, supply the LUKS passphrase via:
#   --disk-encryption-keys /tmp/secret.key <path-to-passphrase-file>
# At boot, initrd prompts interactively for that passphrase once to unlock both
# root and hibernation swap.
{
  disko.devices = {
    disk = {
      main = {
        type = "disk";
        device = lib.mkDefault "/dev/nvme0n1";
        content = {
          type = "gpt";
          partitions = {
            ESP = {
              label = "ESP";
              size = "2G";
              type = "EF00";
              content = {
                type = "filesystem";
                format = "vfat";
                mountpoint = "/boot";
                mountOptions = [ "umask=0077" ];
              };
            };
            luks = {
              size = "100%";
              content = {
                type = "luks";
                name = "crypted";
                passwordFile = "/tmp/secret.key";
                settings = {
                  allowDiscards = true;
                  bypassWorkqueues = true;
                };
                content = {
                  type = "lvm_pv";
                  vg = "pool";
                };
              };
            };
          };
        };
      };
    };

    lvm_vg = {
      pool = {
        type = "lvm_vg";
        lvs = {
          swap = {
            size = lib.mkDefault "32G";
            content = {
              type = "swap";
              discardPolicy = "both";
              resumeDevice = true;
            };
          };
          root = {
            size = "100%FREE";
            content = {
              type = "filesystem";
              format = "ext4";
              mountpoint = "/";
              mountOptions = [ "noatime" ];
            };
          };
        };
      };
    };
  };
}
