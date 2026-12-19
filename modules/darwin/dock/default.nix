{
  config,
  pkgs,
  lib,
  ...
}:
# Declarative macOS Dock management via dockutil.
# Original inspiration: https://gist.github.com/antifuchs/10138c4d838a63c0a05e725ccd7bccdd

let
  cfg = config.local.dock;
  inherit (pkgs) stdenv dockutil;
in
{
  options.local.dock = {
    enable = lib.mkOption {
      description = "Enable declarative macOS Dock management";
      type = lib.types.bool;
      default = false;
    };

    entries = lib.mkOption {
      description = "Entries on the Dock";
      type = lib.types.listOf (
        lib.types.submodule {
          options = {
            path = lib.mkOption { type = lib.types.str; };
            section = lib.mkOption {
              type = lib.types.str;
              default = "apps";
            };
            options = lib.mkOption {
              type = lib.types.str;
              default = "";
            };
          };
        }
      );
      default = [ ];
    };

    username = lib.mkOption {
      description = "Username to apply the Dock settings to";
      type = lib.types.str;
    };
  };

  config = lib.mkIf (cfg.enable && stdenv.hostPlatform.isDarwin) (
    let
      normalize = path: if lib.hasSuffix ".app" path then path + "/" else path;
      entryURI =
        path:
        "file://"
        + (builtins.replaceStrings
          [
            " "
            "!"
            "\""
            "#"
            "$"
            "%"
            "&"
            "'"
            "("
            ")"
          ]
          [
            "%20"
            "%21"
            "%22"
            "%23"
            "%24"
            "%25"
            "%26"
            "%27"
            "%28"
            "%29"
          ]
          (normalize path)
        );
      wantURIs = lib.concatMapStrings (entry: "${entryURI entry.path}\n") cfg.entries;
      createEntries = lib.concatMapStrings (
        entry:
        "${dockutil}/bin/dockutil --no-restart --add '${entry.path}' --section ${entry.section} ${entry.options}\n"
      ) cfg.entries;
    in
    {
      system.activationScripts.postActivation.text = ''
        echo >&2 "Setting up the Dock for ${cfg.username}..."
        sudo -u ${cfg.username} ${pkgs.zsh}/bin/zsh -s /bin/sh <<'USERBLOCK'
        haveURIs="$(${dockutil}/bin/dockutil --list | ${pkgs.coreutils}/bin/cut -f2)"
        if ! diff -wu <(echo -n "$haveURIs") <(echo -n '${wantURIs}') >&2; then
          echo >&2 "Resetting Dock."
          ${dockutil}/bin/dockutil --no-restart --remove all
          ${createEntries}
          killall Dock
        else
          echo >&2 "Dock setup complete."
        fi
        USERBLOCK
      '';
    }
  );
}
