{ user, ... }:

# Declarative systemd user service & timer for WoW Forever auction house data
# collection (`margin`). Replaces the hand-written ~/.config/systemd/user/margin.*
# unit files. ConditionPathExists ensures clean activation on fresh machines
# before ~/src/wow-addons/margin is built.
{
  systemd.user.services.margin = {
    description = "Collect WoW Forever auction data";
    unitConfig = {
      ConditionPathExists = "/home/${user}/src/wow-addons/margin/margin";
    };
    serviceConfig = {
      Type = "oneshot";
      Environment = "PATH=/etc/profiles/per-user/${user}/bin:/run/current-system/sw/bin";
      ExecStart = "/home/${user}/src/wow-addons/margin/margin collect";
      TimeoutStartSec = "20min";
    };
  };

  systemd.user.timers.margin = {
    description = "Collect WoW Forever auction data every half hour";
    wantedBy = [ "timers.target" ];
    timerConfig = {
      OnCalendar = "*:10,40";
      Persistent = true;
    };
  };
}
