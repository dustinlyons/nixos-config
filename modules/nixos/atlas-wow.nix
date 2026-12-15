{ user, ... }:

# Declarative systemd user service for the Atlas <-> WoW Forever Request sync
# companion (`atlas-wow`). Flushes SavedVariables decisions within 2 seconds of
# `/reload` and pulls fresh open Requests + TGA screenshots every 5 minutes.
# ConditionPathExists ensures clean activation on fresh machines before
# ~/src/wow-addons/atlas is checked out.
{
  systemd.user.services.atlas-wow = {
    description = "Atlas <-> WoW Forever Request Sync Companion";
    after = [ "network-online.target" ];
    wantedBy = [ "default.target" ];
    unitConfig = {
      ConditionPathExists = "/home/${user}/src/wow-addons/atlas/atlas-wow";
    };
    serviceConfig = {
      Type = "simple";
      Environment = "PATH=/etc/profiles/per-user/${user}/bin:/run/current-system/sw/bin";
      ExecStart = "/home/${user}/src/wow-addons/atlas/atlas-wow watch --interval 300";
      Restart = "always";
      RestartSec = 5;
    };
  };
}
