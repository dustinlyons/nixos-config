# herdr-core (`hc`) static release binary overlay.
# Source manifest: https://releases.herdr.dev/core/0.1.23/manifest.json
final: prev:
let
  version = "0.1.23";
  sources = {
    x86_64-linux = {
      url = "https://releases.herdr.dev/core/${version}/herdr-core-linux-x86_64.tar.gz";
      sha256 = "c2779a183d8dae5183e08a3492b7fcb24e95d5da26386428365a884a9c02066d";
    };
    aarch64-linux = {
      url = "https://releases.herdr.dev/core/${version}/herdr-core-linux-aarch64.tar.gz";
      sha256 = "7ea2d4a3ed1d5b8b93331f72666aabf6e219dc73c1791a84ab4ff4a6ef93483d";
    };
    aarch64-darwin = {
      url = "https://releases.herdr.dev/core/${version}/herdr-core-macos-aarch64.tar.gz";
      sha256 = "42627cb9328d181b80aaa82f64e4f404fd7df12f9f8c723269d7208d5ea76d09";
    };
    x86_64-darwin = {
      url = "https://releases.herdr.dev/core/${version}/herdr-core-macos-x86_64.tar.gz";
      sha256 = "e0fb56a1ed6209bfff082ad78344e2b5847fbe3122db55df355d5bbb4c2a8e33";
    };
  };
  system = prev.stdenv.hostPlatform.system;
  srcInfo = sources.${system} or (throw "herdr-core: unsupported platform ${system}");
in
{
  herdr-core = prev.stdenvNoCC.mkDerivation {
    pname = "herdr-core";
    inherit version;

    src = prev.fetchurl {
      inherit (srcInfo) url sha256;
    };

    sourceRoot = ".";
    dontConfigure = true;
    dontBuild = true;
    dontFixup = true;

    installPhase = ''
      runHook preInstall
      install -Dm755 herdr-core "$out/bin/herdr-core"
      ln -s herdr-core "$out/bin/hc"
      runHook postInstall
    '';

    meta = with prev.lib; {
      description = "herdr-core (hc): persistent headless terminals for coding agents";
      homepage = "https://herdr.dev/core";
      license = licenses.asl20;
      mainProgram = "hc";
      platforms = builtins.attrNames sources;
    };
  };
}
