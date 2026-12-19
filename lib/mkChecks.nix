{ self, pkgs }:

{
  statix =
    pkgs.runCommand "check-statix"
      {
        nativeBuildInputs = [ pkgs.statix ];
      }
      ''
        statix check ${self}
        touch $out
      '';

  deadnix =
    pkgs.runCommand "check-deadnix"
      {
        nativeBuildInputs = [ pkgs.deadnix ];
      }
      ''
        deadnix --fail ${self}
        touch $out
      '';

  nixfmt =
    pkgs.runCommand "check-nixfmt"
      {
        nativeBuildInputs = [
          pkgs.findutils
          pkgs.nixfmt
        ];
      }
      ''
        find ${self} -name '*.nix' -exec nixfmt --check {} +
        touch $out
      '';
}
