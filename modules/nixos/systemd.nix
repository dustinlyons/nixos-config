{ config, pkgs, lib, ... }:
{
  # ========================================
  # Development Environment Services
  # ========================================
  # Automatically start development environments in tmux on login.
  # Dead bitcoin-noobs and WoW world-buff timers were removed in ATL-16.

  systemd.user.services = {
    atlas-devenv = {
      description = "Start atlas server in tmux";
      # Disabled 2026-10-26: out of usage credits. Restore
      # [ "default.target" ] to start it on login again.
      wantedBy = [ ];
      after = [ "graphical-session.target" ];
      serviceConfig = {
        Type = "forking";
        ExecStart = "${pkgs.writeShellScript "start-atlas" ''
          ATLAS_DIR=/home/dustin/.local/share/src/atlas-3.0

          cd /home/dustin/.local/share/src/conductly
          export TMUX_TMPDIR=/run/user/1000
          # ATLAS_WEBHOOK_HOST=0.0.0.0: the TLS front door for webhooks is
          # garfield's nginx (modules/nixos/hooks-proxy.nix), which proxies
          # hooks.dlyons.dev -> this box :8788 over the LAN, so the listener
          # must bind beyond localhost. Deliveries are HMAC-verified in Atlas.
          ${pkgs.tmux}/bin/tmux -S /run/user/1000/tmux-atlas new-session -d -s atlas "${pkgs.nix}/bin/nix develop --impure -c bash -c \"env ATLAS_STUDIO=1 ATLAS_WEBHOOK_HOST=0.0.0.0 SLACK_ALLOWED_SENDERS=U06EL4RDNSH,U072SUTF8NB $ATLAS_DIR/supervise.sh\""
        ''}";
        ExecStop = "${pkgs.tmux}/bin/tmux -S /run/user/1000/tmux-atlas kill-session -t atlas";
        RemainAfterExit = "no";
        Environment = [
          "PATH=/run/current-system/sw/bin:/home/dustin/.nix-profile/bin:/etc/profiles/per-user/dustin/bin:/nix/var/nix/profiles/default/bin:/run/wrappers/bin:/usr/bin:/bin:/home/dustin/.npm-packages/bin:/home/dustin/.pnpm-packages/bin"
        ];
      };
    };

    conductly-devenv = {
      description = "Start conductly development environment in tmux";
      wantedBy = [ "default.target" ];
      after = [ "graphical-session.target" ];
      serviceConfig = {
        Type = "forking";
        ExecStart = "${pkgs.writeShellScript "start-conductly" ''
          cd /home/dustin/.local/share/src/conductly
          export TMUX_TMPDIR=/run/user/1000
          ${pkgs.tmux}/bin/tmux -S /run/user/1000/tmux-conductly new-session -d -s conductly "${pkgs.nix}/bin/nix develop --impure -c bash -c \"devenv up; exec bash\""
        ''}";
        ExecStop = "${pkgs.tmux}/bin/tmux -S /run/user/1000/tmux-conductly kill-session -t conductly";
        RemainAfterExit = "no";
        Environment = [
          "PATH=/run/current-system/sw/bin:/home/dustin/.nix-profile/bin:/etc/profiles/per-user/dustin/bin:/nix/var/nix/profiles/default/bin:/run/wrappers/bin:/usr/bin:/bin"
        ];
      };
    };

    river-devenv = {
      description = "Start river development environment in tmux";
      wantedBy = [ "default.target" ];
      after = [ "graphical-session.target" ];
      serviceConfig = {
        Type = "forking";
        ExecStart = "${pkgs.writeShellScript "start-river" ''
          cd /home/dustin/.local/share/src/river
          export TMUX_TMPDIR=/run/user/1000
          ${pkgs.tmux}/bin/tmux -S /run/user/1000/tmux-river new-session -d -s river "${pkgs.nix}/bin/nix develop --impure -c bash -c \"devenv up; exec bash\""
        ''}";
        ExecStop = "${pkgs.tmux}/bin/tmux -S /run/user/1000/tmux-river kill-session -t river";
        RemainAfterExit = "no";
        Environment = [
          "PATH=/run/current-system/sw/bin:/home/dustin/.nix-profile/bin:/etc/profiles/per-user/dustin/bin:/nix/var/nix/profiles/default/bin:/run/wrappers/bin:/usr/bin:/bin"
        ];
      };
    };
  };
}
