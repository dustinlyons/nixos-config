{ self, pkgs }:

{
  statix =
    pkgs.runCommand "statix-check"
      {
        nativeBuildInputs = [ pkgs.statix ];
      }
      ''
        statix check ${self}
        touch $out
      '';

  deadnix =
    pkgs.runCommand "deadnix-check"
      {
        nativeBuildInputs = [ pkgs.deadnix ];
      }
      ''
        deadnix --fail ${self}
        touch $out
      '';
}
