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
      # Event-driven Jenkins pause/resume: no background polling timer.
      # When WoW launches, pause felix-worker so Jenkins routes new builds to garfield-worker.
      # When WoW exits (atlas-wow finishes its final flush and exits), bring felix-worker back online.
      ExecStartPre = "-/run/current-system/sw/bin/jenkins-felix-worker off";
      ExecStart = "/home/${user}/src/wow-addons/atlas/atlas-wow watch --interval 300";
      ExecStopPost = "-/run/current-system/sw/bin/jenkins-felix-worker on --if-wow";
      Restart = "on-failure";
      RestartSec = 5;
    };
  };
}
