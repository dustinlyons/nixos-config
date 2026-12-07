self: super: with super; {
  tableplus-appimage = appimageTools.wrapType2 rec {
    pname = "tableplus";
    version = "402";

    src = fetchurl {
      url = "https://files.tableplus.com/linux/x64/${version}/TablePlus-x64.AppImage";
      hash = "sha256-2Xl0EryYqRApefYRSVFLCHebBSMC/Oq254rcIOXhxQc=";
    };

    nativeBuildInputs = [ makeWrapper ];

    extraInstallCommands =
      let
        contents = appimageTools.extract {
          inherit version src;
          pname = "TablePlus";
        };
      in
      ''
        # TablePlus needs access to system libraries
        wrapProgram $out/bin/${pname} \
          --prefix LD_LIBRARY_PATH : "${lib.makeLibraryPath [ gnutls ]}"

        if [ -f ${contents}/tableplus-appimage.desktop ]; then
          install -m 444 -D ${contents}/tableplus-appimage.desktop $out/share/applications/${pname}.desktop
          substituteInPlace $out/share/applications/${pname}.desktop \
            --replace-warn 'Exec=tableplus-appimage' 'Exec=${pname}'
        fi
      '';

    meta = with lib; {
      description = "Modern, native, and friendly GUI tool for relational databases";
      homepage = "https://tableplus.com";
      license = licenses.unfree;
      mainProgram = "tableplus";
      platforms = platforms.linux;
    };
  };
}
