{ pkgs }:

# Native-resolution region screenshots across all monitors (see shot.py).
#
# KWin only serves its ScreenShot2 D-Bus API to executables named in a desktop
# file with X-KDE-DBUS-Restricted-Interfaces, matched against /proc/<pid>/exe.
# A Python script's exe is the interpreter, so the package carries its own
# copy of the interpreter and authorizes only that copy, not every python3.
let
  python = pkgs.python3.withPackages (p: [ p.pyside6 p.jeepney ]);
  interpreter = "${pkgs.python3}/bin/${pkgs.python3.executable}";
in
pkgs.runCommand "shot" { nativeBuildInputs = [ pkgs.makeWrapper ]; } ''
  mkdir -p $out/bin $out/libexec $out/share/shot $out/share/applications

  cp ${interpreter} $out/libexec/shot-python
  cp ${./shot.py} $out/share/shot/shot.py

  makeWrapper $out/libexec/shot-python $out/bin/shot \
    --add-flags $out/share/shot/shot.py \
    --set PYTHONHOME ${python} \
    --set QT_PLUGIN_PATH ${pkgs.qt6.qtwayland}/lib/qt-6/plugins \
    --prefix PATH : ${pkgs.lib.makeBinPath [ pkgs.wl-clipboard pkgs.libnotify ]}

  cat > $out/share/applications/shot.desktop <<EOF
  [Desktop Entry]
  Type=Application
  Name=Shot
  Comment=Region screenshot helper
  Exec=$out/libexec/shot-python
  NoDisplay=true
  X-KDE-DBUS-Restricted-Interfaces=org.kde.KWin.ScreenShot2
  EOF
''
