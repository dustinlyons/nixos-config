{
  pkgs,
  lib,
  userConfig,
  ...
}:

let
  inherit (userConfig) tools;
  hasEditor = name: builtins.elem name tools.editors;
  hasCli = name: builtins.elem name tools.cli;

  useZsh = tools.shell == "zsh";
  useFish = tools.shell == "fish";
  useNushell = tools.shell == "nushell";

  defaultEditorCmd =
    if hasEditor "neovim" then
      "nvim"
    else if hasEditor "helix" then
      "hx"
    else if hasEditor "emacs" then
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
    historyWidget.command = lib.mkIf (hasCli "atuin") "";
  };

  zoxide = {
    enable = hasCli "zoxide";
    enableZshIntegration = useZsh;
    enableFishIntegration = useFish;
    enableNushellIntegration = useNushell;
  };

  atuin = {
    enable = hasCli "atuin";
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
    enable = hasEditor "vim";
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
    enable = hasEditor "neovim";
    defaultEditor = defaultEditorCmd == "nvim";
    viAlias = !(hasEditor "vim");
    vimAlias = !(hasEditor "vim");
  };

  emacs = {
    enable = hasEditor "emacs";
  };

  helix = {
    enable = hasEditor "helix";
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
