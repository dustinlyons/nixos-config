{ lib, claudeConfig, ... }:

# Home Manager file entries linking declarative ~/.claude configuration from
# the private dustinlyons/claude-config repository while leaving ~/.claude's
# runtime state (projects/, history.jsonl, .credentials.json, plugins/,
# skills/synced/, external skill symlinks) writable and untouched.
let
  skillEntries = builtins.readDir "${claudeConfig}/skills";
  skillDirs = lib.filterAttrs (_name: type: type == "directory") skillEntries;
  skillFiles = lib.mapAttrs' (name: _type: {
    name = ".claude/skills/${name}";
    value = {
      source = "${claudeConfig}/skills/${name}";
      recursive = true;
    };
  }) skillDirs;
in
{
  ".claude/CLAUDE.md" = {
    source = "${claudeConfig}/CLAUDE.md";
  };
  ".claude/settings.json" = {
    source = "${claudeConfig}/settings.json";
  };
  ".claude/commands" = {
    source = "${claudeConfig}/commands";
    recursive = true;
  };
  ".claude/hooks" = {
    source = "${claudeConfig}/hooks";
    recursive = true;
  };
} // skillFiles
