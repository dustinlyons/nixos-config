# Tesseract CLI (`tsrct`) prebuilt Linux x86_64 release overlay.
# Pinned to match ~/.gemini/config/skills/tesseract-*/references/cli-version.txt (0.10.0).
# Release: https://github.com/mirage-hq/tesseract/releases/tag/v0.10.0
final: prev:
let
  version = "0.10.0";
  system = prev.stdenv.hostPlatform.system;
in
prev.lib.optionalAttrs (system == "x86_64-linux") {
  tesseract-cli = prev.stdenv.mkDerivation {
    pname = "tesseract-cli";
    inherit version;

    src = prev.fetchurl {
      url = "https://github.com/mirage-hq/tesseract/releases/download/v${version}/tesseract-${version}-linux-x86_64.zip";
      sha256 = "2f0505a7d8cd9c5d09e746ad941942d11d54d5e5ca57d1f056daabc7ad2a81b1";
    };

    nativeBuildInputs = [
      prev.unzip
      prev.autoPatchelfHook
      prev.makeWrapper
    ];

    buildInputs = [
      prev.stdenv.cc.cc.lib
      prev.zlib
      prev.alsa-lib
      prev.vulkan-loader
    ];

    dontConfigure = true;
    dontBuild = true;
    dontStrip = true;

    unpackPhase = ''
      runHook preUnpack
      unzip -q "$src"
      sourceRoot="tesseract-${version}-linux-x86_64"
      runHook postUnpack
    '';

    installPhase = ''
      runHook preInstall
      mkdir -p "$out/libexec/tesseract/bin" "$out/libexec/tesseract/lib" "$out/bin"
      install -m755 bin/tsrct "$out/libexec/tesseract/bin/tsrct"
      cp -a lib/. "$out/libexec/tesseract/lib/"
      cp -a manifest.json THIRD_PARTY_NOTICES.md TERMS.md "$out/libexec/tesseract/"

      # Let autoPatchelfHook resolve the bundled FFmpeg shared libraries in libexec/tesseract/lib
      addAutoPatchelfSearchPath "$out/libexec/tesseract/lib"

      makeWrapper "$out/libexec/tesseract/bin/tsrct" "$out/bin/tsrct" \
        --suffix LD_LIBRARY_PATH : "/run/opengl-driver/lib:${prev.lib.makeLibraryPath [
          prev.vulkan-loader
          prev.alsa-lib
          prev.stdenv.cc.cc.lib
          prev.zlib
        ]}"
      runHook postInstall
    '';

    meta = with prev.lib; {
      description = "Tesseract CLI (tsrct): local 2D/3D motion graphics, video editing, design, and DAW engine";
      homepage = "https://github.com/mirage-hq/tesseract";
      license = licenses.unfree;
      mainProgram = "tsrct";
      platforms = [ "x86_64-linux" ];
    };
  };
}
