{ pkgs, lib, secrets, user ? "dustin", ... }:

# agenix-managed user credentials under ~/.secrets/*.
#
# Deployed identically across all hosts:
#   - NixOS workstations (felix, dell-laptop) via modules/nixos/workstation-secrets.nix
#   - NixOS server (garfield) via modules/nixos/garfield-secrets.nix
#   - macOS hosts (MacBook Pro, future Mac mini) via modules/darwin/secrets.nix
#
# Uses symlink = true so decrypted plaintext stays in tmpfs (/run/agenix) and
# restic backups of regular files under ~ do not copy decrypted key material.
# Each secret is guarded by builtins.pathExists so builds stay green if a new
# entry is wired before its .age file is locked in flake.lock.
let
  inherit (pkgs.stdenv.hostPlatform) isDarwin;
  homeDir = if isDarwin then "/Users/${user}" else "/home/${user}";
  secretGroup = if isDarwin then "staff" else "users";

  secretNames = [
    "aide-calendar-service-account.json"
    "atlas-google-workspace-sender.json"
    "atlas-google-workspace.json"
    "atlas-runner.env"
    "atlas-studio-channel"
    "atlas-wow-token"
    "attio-api-key"
    "cloudways-api-key"
    "cloudways-email"
    "conductly-ops.env"
    "conductly-password"
    "conductly-staging-qa.env"
    "dataforseo.json"
    "fal-api-key"
    "ga-service-account.json"
    "github-webhook-secret"
    "instantly-api-key"
    "jenkins-api-token"
    "jev-api-key"
    "ledger-mysql-password"
    "linear-api-key"
    "linear-webhook-secret"
    "meshy-api-key"
    "mixpanel-sa-token"
    "n8n-api-key"
    "preview-deploy-key.pub"
    "preview-source-app-id"
    "rclone-gdrive-client.env"
    "recraft-api-key"
    "sendgrid-api-key"
    "sentry-auth-token"
    "sentry-webhook-secret"
    "simplefin-access-url"
    "simplefin-accounts.json"
    "slack-app-token"
    "slack-bot-token"
    "stripe-restricted-key"
    "twilio.env"
  ];

  mkSecret = name:
    let
      ageFile = "${secrets}/${name}.age";
    in
    lib.optionalAttrs (builtins.pathExists ageFile) {
      ${name} = {
        file = ageFile;
        path = "${homeDir}/.secrets/${name}";
        owner = user;
        group = secretGroup;
        mode = "0400";
        symlink = true;
      };
    };
in
{
  age.secrets = lib.mergeAttrsList (map mkSecret secretNames);
}
