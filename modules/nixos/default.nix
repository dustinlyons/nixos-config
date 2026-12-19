{
  lib,
  userConfig,
  ...
}:

{
  # Core Linux services enabled across both minimal/CLI and desktop profiles.
  services.openssh = {
    enable = true;
    settings = {
      PermitRootLogin = "no";
      PasswordAuthentication = lib.mkDefault true;
    };
  };

  programs.gnupg.agent.enable = true;

  virtualisation.docker = lib.mkIf userConfig.features.docker {
    enable = true;
    logDriver = "json-file";
  };

  # Uncomment for hardware-specific needs:
  # hardware.nvidia.modesetting.enable = true;
  # services.printing.enable = true;
}
