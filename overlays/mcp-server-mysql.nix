# MySQL MCP server overlay - pinned npx wrapper matching overlays/linear-cli.nix
final: prev: {
  mcp-server-mysql = prev.writeShellScriptBin "mcp-server-mysql" ''
    export PATH="${prev.nodejs_24}/bin:$PATH"
    exec ${prev.nodejs_24}/bin/npx --yes --package @benborla29/mcp-server-mysql@2.0.5 mcp-server-mysql "$@"
  '';
}
