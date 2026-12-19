{
  config,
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
