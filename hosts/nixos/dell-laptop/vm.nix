{ lib, ... }:

# VM target variant of `hosts/nixos/dell-laptop` for Phase 4 empty-disk
# nixos-anywhere + restic restore drills in QEMU/KVM (/dev/vda, 4G swap).
{
  imports = [ ./default.nix ];

  disko.devices.disk.main.device = lib.mkForce "/dev/vda";
  disko.devices.lvm_vg.pool.lvs.swap.size = lib.mkForce "4G";
}
