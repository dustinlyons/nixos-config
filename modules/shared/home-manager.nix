{
  pkgs,
  lib,
  userConfig,
  ...
}:

{
  zsh = {
    enable = true;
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

      export EDITOR="vim"
      export VISUAL="vim"
      export HISTIGNORE="pwd:ls:cd"
    '';
  };

  starship = {
    enable = true;
    enableZshIntegration = true;
  };

  direnv = {
    enable = true;
    enableZshIntegration = true;
    nix-direnv.enable = true;
  };

  fzf = {
    enable = true;
    enableZshIntegration = true;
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
        editor = "vim";
        autocrlf = "input";
      };
      pull.rebase = true;
      rebase.autoStash = true;
    };
  };

  vim = {
    enable = true;
    defaultEditor = true;
    settings = {
      number = true;
      relativenumber = true;
      ignorecase = true;
      expandtab = true;
      shiftwidth = 2;
      tabstop = 2;
    };
  };

  tmux = {
    enable = true;
    mouse = true;
    escapeTime = 10;
    historyLimit = 50000;
    terminal = "screen-256color";
    plugins = with pkgs.tmuxPlugins; [
      sensible
      yank
    ];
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
