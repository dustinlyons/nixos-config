{
  pkgs,
  userConfig,
  ...
}:

let
  user = userConfig.username;
in
{
  imports = [
    ../../modules/shared
    ../../modules/shared/secrets.nix
    ../../modules/darwin
    ../../modules/darwin/home-manager.nix
  ];

  networking.hostName = userConfig.hosts.darwin.hostname;

  # Determinate Nix runs its own daemon (determinate-nixd), so nix-darwin must not manage Nix there.
  nix = {
    enable = !(userConfig.hosts.darwin.determinateNix or false);
    settings = {
      experimental-features = [
        "nix-command"
        "flakes"
      ];
      trusted-users = [
        "@admin"
        user
      ];
      substituters = [
        "https://cache.nixos.org"
        "https://nix-community.cachix.org"
      ];
      trusted-public-keys = [
        "cache.nixos.org-1:6NCHdD59X431o0gWypbMrAURkbJ16ZPMQFGspcDShjY="
        "nix-community.cachix.org-1:mB9FSh9qf2dCimDSUo8Zy7bkq5CX+/rkCWyvRCYg3Fs="
      ];
    };
  };

  programs.zsh.enable = true;
  programs.fish.enable = userConfig.tools.shell == "fish";

  environment.systemPackages = with pkgs; [
    git
  ];

  system = {
    primaryUser = user;
    stateVersion = 6;
  };
}
