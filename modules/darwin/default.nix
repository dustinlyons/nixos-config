{
  config,
  lib,
  pkgs,
  userConfig,
  ...
}:

let
  user = userConfig.username;
  shellPkg =
    {
      inherit (pkgs) zsh fish nushell;
    }
    .${userConfig.tools.shell};
  # macOS ships zsh; other shells come from the system profile.
  loginShell =
    if userConfig.tools.shell == "zsh" then
      "/bin/zsh"
    else
      "/run/current-system/sw${shellPkg.shellPath}";
  # With zsh, only undo a shell that this config set earlier.
  loginShellNeedsUpdate =
    if userConfig.tools.shell == "zsh" then
      ''[[ "$currentShell" == /run/current-system/* ]]''
    else
      ''[[ "$currentShell" != "${loginShell}" ]]'';
in
{
  imports = [
    ./dock
  ];

  users.users.${user} = {
    name = user;
    home = "/Users/${user}";
    isHidden = false;
    shell = shellPkg;
  };

  environment.shells = [ shellPkg ];

  # nix-darwin only applies `users.users.<name>.shell` to accounts in `users.knownUsers`, and
  # advises against listing the admin user there because it can delete accounts it knows about.
  # Set only the login shell instead.
  system.activationScripts.postActivation.text = ''
    loginUser=/Users/${lib.escapeShellArg user}
    currentShell="$(dscl . -read "$loginUser" UserShell 2>/dev/null || true)"
    currentShell="''${currentShell#UserShell: }"
    if ${loginShellNeedsUpdate}; then
      echo "setting login shell to ${loginShell}..." >&2
      dscl . -create "$loginUser" UserShell "${loginShell}" \
        || echo "warning: could not set the login shell to ${loginShell}" >&2
    fi
  '';

  homebrew = {
    enable = true;
    casks = userConfig.packages.casks or [ ];
    # Uncomment to remove unlisted Homebrew casks/brews on switch:
    # onActivation.cleanup = "uninstall";

    # Mac App Store apps (find IDs with `nix shell nixpkgs#mas -c mas search <name>`):
    masApps = {
      # "WireGuard" = 1451685025;
    };
  };

  # Declarative macOS system defaults.
  system.defaults = {
    NSGlobalDomain = {
      AppleShowAllExtensions = true;
      ApplePressAndHoldEnabled = false;
      KeyRepeat = 2;
      InitialKeyRepeat = 15;
      "com.apple.mouse.tapBehavior" = 1;
      "com.apple.sound.beep.volume" = 0.0;
      "com.apple.sound.beep.feedback" = 0;
    };

    dock = {
      autohide = false;
      show-recents = false;
      launchanim = true;
      orientation = "bottom";
      tilesize = 48;
    };

    finder = {
      AppleShowAllExtensions = true;
      FXPreferredViewStyle = "clmv";
      _FXShowPosixPathInTitle = false;
    };

    trackpad = {
      Clicking = true;
      TrackpadThreeFingerDrag = true;
    };
  };

  # Opt-in declarative Dock management (enable via `hosts.darwin.manageDock = true` in user.nix).
  local.dock = {
    enable = userConfig.hosts.darwin.manageDock;
    username = user;
    entries = [
      { path = "/Applications/Safari.app/"; }
      { path = "/System/Applications/Messages.app/"; }
      { path = "/System/Applications/Notes.app/"; }
      { path = "/System/Applications/System Settings.app/"; }
      {
        path = "${config.users.users.${user}.home}/Downloads";
        section = "others";
        options = "--sort name --view grid --display stack";
      }
    ];
  };
}
