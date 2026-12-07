# Readwise CLI overlay - pinned npx wrapper matching overlays/linear-cli.nix
final: prev: {
  readwise-cli = prev.writeShellScriptBin "readwise" ''
    export PATH="${prev.nodejs_24}/bin:$PATH"
    exec ${prev.nodejs_24}/bin/npx --yes --package @readwise/cli@0.5.11 readwise "$@"
  '';
}
