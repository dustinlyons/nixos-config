{
  pkgs,
  lib,
  inputs,
  userConfig,
  ...
}:

let
  enabled = userConfig.features.secrets;
  isDarwin = pkgs.stdenv.hostPlatform.isDarwin;
  homeDir = if isDarwin then "/Users/${userConfig.username}" else "/home/${userConfig.username}";
in
{
  config = lib.mkMerge [
    {
      assertions = [
        {
          assertion = (!enabled) || (inputs ? secrets);
          message = ''
            features.secrets is enabled in user.nix, but the `secrets` flake input is not configured in flake.nix.
            Uncomment the `secrets` input in flake.nix (or run the `setup-secrets` agent skill) and run `nix flake lock`.
          '';
        }
      ];
    }
    (lib.mkIf enabled {
      age.identityPaths = [
        "${homeDir}/.ssh/id_ed25519_agenix"
        "${homeDir}/.ssh/id_ed25519"
      ];

      # Declare your encrypted secrets from the private `nix-secrets` flake input here:
      #
      # age.secrets."github-ssh-key" = {
      #   file = "${inputs.secrets}/github-ssh-key.age";
      #   path = "${homeDir}/.ssh/id_github";
      #   mode = "600";
      #   owner = userConfig.username;
      # };
    })
  ];
}
