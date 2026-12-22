{
  pkgs,
  lib,
  userConfig,
  ...
}:

let
  inherit (userConfig) tools;
  inherit (import ../../lib/packages.nix { inherit pkgs lib userConfig; }) has;

  useZsh = tools.shell == "zsh";
  useFish = tools.shell == "fish";
  useNushell = tools.shell == "nushell";

  defaultEditorCmd =
    if has "neovim" then
      "nvim"
    else if has "helix" then
      "hx"
    else if has "emacs" then
      "emacsclient -t -a ''"
    else
      "vim";
in
{
  zsh = {
    enable = useZsh;
    enableCompletion = true;
    autosuggestion.enable = true;
    syntaxHighlighting.enable = true;

    shellAliases = {
      ll = "eza -la --git";
      ls = "eza";
      cat = "bat";
      diff = "difft";
    };

    initContent = lib.mkBefore ''
      if [[ -f /nix/var/nix/profiles/default/etc/profile.d/nix-daemon.sh ]]; then
        . /nix/var/nix/profiles/default/etc/profile.d/nix-daemon.sh
      fi

      export EDITOR="${defaultEditorCmd}"
      export VISUAL="${defaultEditorCmd}"
      export HISTIGNORE="pwd:ls:cd"
    '';
  };

  fish = {
    enable = useFish;
    shellAliases = {
      ll = "eza -la --git";
      ls = "eza";
      cat = "bat";
      diff = "difft";
    };
    interactiveShellInit = ''
      set -gx EDITOR "${defaultEditorCmd}"
      set -gx VISUAL "${defaultEditorCmd}"
    '';
  };

  nushell = {
    enable = useNushell;
    shellAliases = {
      ll = "eza -la --git";
      cat = "bat";
      diff = "difft";
    };
    environmentVariables = {
      EDITOR = defaultEditorCmd;
      VISUAL = defaultEditorCmd;
    };
    # nix-darwin has no Nushell module, so a Nushell login shell needs the Nix paths added here.
    extraEnv = lib.optionalString pkgs.stdenv.hostPlatform.isDarwin ''
      $env.PATH = (
        $env.PATH
        | split row (char esep)
        | prepend [
            "/etc/profiles/per-user/${userConfig.username}/bin"
            "/run/current-system/sw/bin"
            "/nix/var/nix/profiles/default/bin"
            "/opt/homebrew/bin"
            "/usr/local/bin"
          ]
        | uniq
      )
    '';
  };

  starship = {
    enable = true;
    enableZshIntegration = useZsh;
    enableFishIntegration = useFish;
    enableNushellIntegration = useNushell;
  };

  direnv = {
    enable = true;
    enableZshIntegration = useZsh;
    enableNushellIntegration = useNushell;
    nix-direnv.enable = true;
  };

  fzf = {
    enable = true;
    enableZshIntegration = useZsh;
    enableFishIntegration = useFish;
    # Let atuin own Ctrl-R cleanly when both fzf and atuin are enabled.
    historyWidget.command = lib.mkIf (has "atuin") "";
  };

  zoxide = {
    enable = has "zoxide";
    enableZshIntegration = useZsh;
    enableFishIntegration = useFish;
    enableNushellIntegration = useNushell;
  };

  atuin = {
    enable = has "atuin";
    enableZshIntegration = useZsh;
    enableFishIntegration = useFish;
    enableNushellIntegration = useNushell;
  };

  git = {
    enable = true;
    lfs.enable = true;
    ignores = [
      "*.swp"
      ".DS_Store"
      ".direnv/"
    ];
    settings = {
      user = {
        name = userConfig.fullName;
        inherit (userConfig) email;
      };
      init.defaultBranch = "main";
      core = {
        editor = defaultEditorCmd;
        autocrlf = "input";
      };
      pull.rebase = true;
      rebase.autoStash = true;
    };
  };

  vim = {
    enable = has "vim";
    defaultEditor = defaultEditorCmd == "vim";
    settings = {
      number = true;
      relativenumber = true;
      ignorecase = true;
      expandtab = true;
      shiftwidth = 2;
      tabstop = 2;
    };
  };

  neovim = {
    enable = has "neovim";
    defaultEditor = defaultEditorCmd == "nvim";
    viAlias = !(has "vim");
    vimAlias = !(has "vim");
  };

  emacs = {
    enable = has "emacs";
  };

  helix = {
    enable = has "helix";
    defaultEditor = defaultEditorCmd == "hx";
  };

  tmux = {
    enable = tools.multiplexer == "tmux";
    mouse = true;
    escapeTime = 10;
    historyLimit = 50000;
    terminal = "screen-256color";
    plugins = with pkgs.tmuxPlugins; [
      sensible
      yank
    ];
  };

  zellij = {
    enable = tools.multiplexer == "zellij";
  };

  ssh = {
    enable = true;
    enableDefaultConfig = false;
    settings = {
      "*" = {
        sendEnv = [
          "LANG"
          "LC_*"
        ];
        hashKnownHosts = true;
      };
    };
  };
}
