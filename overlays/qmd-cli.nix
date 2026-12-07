# QMD CLI overlay - pinned npx wrapper matching overlays/linear-cli.nix
final: prev: {
  qmd-cli = prev.writeShellScriptBin "qmd" ''
    export PATH="${prev.nodejs_24}/bin:$PATH"
    exec ${prev.nodejs_24}/bin/npx --yes --package @tobilu/qmd@2.5.3 qmd "$@"
  '';
}
