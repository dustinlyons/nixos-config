{ lib, ... }:

# VM target variant of `hosts/nixos/dell-laptop` for Phase 4 empty-disk
# nixos-anywhere + restic restore drills in QEMU/KVM (/dev/vda, 4G swap).
{
  imports = [ ./default.nix ];

  disko.devices.disk.main.device = lib.mkForce "/dev/vda";
  disko.devices.lvm_vg.pool.lvs.swap.size = lib.mkForce "4G";

  # Mirror boot output and LUKS unlock prompt onto serial console for headless
  # QEMU/KVM restore drills while keeping tty0 available for graphical boots.
  boot.kernelParams = [ "console=ttyS0,115200n8" "console=tty0" ];
}
