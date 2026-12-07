"""Region screenshot at native resolution, across all monitors.

shot copy  -> drag a region; on release the PNG goes to the clipboard
shot save  -> drag a region; on release the PNG is saved to ~/screenshots

Spectacle's region mode resamples on fractionally scaled outputs, which blurs
text. Here every monitor is captured at native size through KWin's
ScreenShot2 D-Bus API, shown 1:1 under a selection overlay, and cropped in
native pixels. Esc or right-click cancels.

KWin only answers ScreenShot2 calls from executables named in a desktop file
with X-KDE-DBUS-Restricted-Interfaces; the Nix package ships that file.
"""

import os
import subprocess
import sys
from datetime import datetime

from jeepney import DBusAddress, new_method_call
from jeepney.io.blocking import open_dbus_connection
from PySide6.QtCore import QBuffer, QIODevice, QRect, Qt
from PySide6.QtGui import QColor, QGuiApplication, QImage, QPainter, QPen, QPixmap
from PySide6.QtWidgets import QApplication, QWidget

SAVE_DIR = os.path.expanduser("~/screenshots")

KWIN = DBusAddress(
    "/org/kde/KWin/ScreenShot2",
    bus_name="org.kde.KWin",
    interface="org.kde.KWin.ScreenShot2",
)


def capture_screen(conn, name):
    """Native-resolution image of one output, or None."""
    r, w = os.pipe()
    options = {"native-resolution": ("b", True), "include-cursor": ("b", False)}
    try:
        msg = new_method_call(KWIN, "CaptureScreen", "sa{sv}h", (name, options, w))
        reply = conn.send_and_get_reply(msg, timeout=10)
    finally:
        os.close(w)
    chunks = []
    while chunk := os.read(r, 1 << 20):
        chunks.append(chunk)
    os.close(r)
    if not reply.body or not isinstance(reply.body[0], dict):
        print(f"shot: capture of {name} failed: {reply.body}", file=sys.stderr)
        return None
    meta = {k: v[1] for k, v in reply.body[0].items()}
    data = b"".join(chunks)
    image = QImage(
        data, meta["width"], meta["height"], meta["stride"], QImage.Format(meta["format"])
    )
    # Converting copies the pixels out of the Python buffer
    return image.convertToFormat(QImage.Format_RGB32)


class Overlay(QWidget):
    """Fullscreen frozen image of one monitor with a drag selection."""

    def __init__(self, session, screen, image):
        super().__init__()
        self.session = session
        self.image = image
        self.dpr = image.width() / screen.size().width()
        self.pixmap = QPixmap.fromImage(image)
        self.pixmap.setDevicePixelRatio(self.dpr)
        self.origin = None
        self.current = None

        self.setWindowFlags(Qt.FramelessWindowHint | Qt.WindowStaysOnTopHint | Qt.Tool)
        self.setCursor(Qt.CrossCursor)
        self.setMouseTracking(True)
        self.setScreen(screen)
        self.setGeometry(screen.geometry())

    def selection(self):
        if self.origin is None or self.current is None:
            return QRect()
        return QRect(self.origin, self.current).normalized()

    def clear(self):
        if self.origin is not None:
            self.origin = self.current = None
            self.update()

    def paintEvent(self, _event):
        p = QPainter(self)
        p.drawPixmap(0, 0, self.pixmap)
        shade = QColor(0, 0, 0, 110)
        sel = self.selection()
        full = self.rect()
        if sel.isEmpty():
            p.fillRect(full, shade)
            return
        p.fillRect(QRect(0, 0, full.width(), sel.top()), shade)
        p.fillRect(QRect(0, sel.bottom() + 1, full.width(), full.height()), shade)
        p.fillRect(QRect(0, sel.top(), sel.left(), sel.height()), shade)
        p.fillRect(QRect(sel.right() + 1, sel.top(), full.width(), sel.height()), shade)
        p.setPen(QPen(QColor(80, 160, 255), 1))
        p.drawRect(sel.adjusted(0, 0, -1, -1))

    def mousePressEvent(self, event):
        if event.button() != Qt.LeftButton:
            self.session.cancel()
            return
        self.session.clear_others(self)
        self.origin = self.current = event.position().toPoint()

    def mouseMoveEvent(self, event):
        if self.origin is not None:
            self.current = event.position().toPoint()
            self.update()

    def mouseReleaseEvent(self, event):
        if event.button() != Qt.LeftButton or self.origin is None:
            return
        self.current = event.position().toPoint()
        sel = self.selection()
        if sel.width() < 3 or sel.height() < 3:
            self.clear()
            return
        # Logical selection -> native pixels, inclusive of both edges
        x1 = round(sel.left() * self.dpr)
        y1 = round(sel.top() * self.dpr)
        x2 = round((sel.right() + 1) * self.dpr)
        y2 = round((sel.bottom() + 1) * self.dpr)
        self.session.finish(self.image.copy(x1, y1, x2 - x1, y2 - y1))

    def keyPressEvent(self, event):
        if event.key() == Qt.Key_Escape:
            self.session.cancel()


class Session:
    def __init__(self, mode):
        self.mode = mode
        self.overlays = []

    def clear_others(self, keep):
        for overlay in self.overlays:
            if overlay is not keep:
                overlay.clear()

    def cancel(self):
        QApplication.exit(1)

    def finish(self, crop):
        for overlay in self.overlays:
            overlay.hide()
        if self.mode == "save":
            os.makedirs(SAVE_DIR, exist_ok=True)
            name = datetime.now().strftime("screenshot-%Y-%m-%d_%H-%M-%S.png")
            path = os.path.join(SAVE_DIR, name)
            crop.save(path, "PNG")
            subprocess.Popen(
                ["notify-send", "-a", "Screenshot", "-i", path, "Screenshot saved", path]
            )
        else:
            buf = QBuffer()
            buf.open(QIODevice.WriteOnly)
            crop.save(buf, "PNG")
            # wl-copy forks and keeps serving the clipboard after we exit
            subprocess.run(
                ["wl-copy", "--type", "image/png"], input=bytes(buf.data()), check=True
            )
        QApplication.exit(0)


def main():
    mode = sys.argv[1] if len(sys.argv) > 1 else "copy"
    if mode not in ("copy", "save"):
        sys.exit("usage: shot [copy|save]")
    app = QApplication(sys.argv[:1])

    conn = open_dbus_connection(bus="SESSION", enable_fds=True)
    session = Session(mode)
    for screen in QGuiApplication.screens():
        image = capture_screen(conn, screen.name())
        if image is not None:
            session.overlays.append(Overlay(session, screen, image))
    conn.close()
    if not session.overlays:
        sys.exit("shot: no screens captured")

    for overlay in session.overlays:
        overlay.showFullScreen()
    sys.exit(app.exec())


if __name__ == "__main__":
    main()
