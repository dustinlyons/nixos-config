{ user, ... }:

# On-demand systemd user service for the Atlas <-> WoW Forever Request sync
# companion (`atlas-wow`). Started automatically by the `wow` launcher in
# `wow.nix`; runs 2s SavedVariables checks + 5m inbox refreshes while WoW is
# running, performs one final flush + TGA slot reset when WoW exits, and then
# stops cleanly (zero idle polling).
{
  systemd.user.services.atlas-wow = {
    description = "Atlas <-> WoW Forever Request Sync Companion";
    after = [ "network-online.target" ];
    unitConfig = {
      ConditionPathExists = "/home/${user}/src/wow-addons/atlas/atlas-wow";
    };
    serviceConfig = {
      Type = "simple";
      Environment = "PATH=/etc/profiles/per-user/${user}/bin:/run/current-system/sw/bin";
      ExecStart = "/home/${user}/src/wow-addons/atlas/atlas-wow watch --interval 300";
      Restart = "on-failure";
      RestartSec = 5;
    };
  };
}
