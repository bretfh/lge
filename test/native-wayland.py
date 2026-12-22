"""Run the SDL window tests inside a private, Xwayland-free Sway seat."""
from pathlib import Path
import os
import shutil
import subprocess
import socket
import struct
import tempfile
import time


def keep_pointer(seat, path):
    # A headless seat starts with zero devices. Keep a virtual pointer bound
    # across input commands so SDL can subscribe before the first click.
    seat.settimeout(5)
    seat.connect(str(path))

    def request(obj, opcode, payload):
        seat.sendall(struct.pack("=IHH", obj, opcode, 8 + len(payload)) + payload)

    def read(size):
        data = seat.recv(size, socket.MSG_WAITALL)
        if len(data) != size:
            raise RuntimeError("Private compositor disconnected")
        return data

    # wl_display.get_registry and wl_display.sync
    request(1, 1, struct.pack("=I", 2))
    request(1, 0, struct.pack("=I", 3))
    manager = None
    while True:
        obj, opcode, size = struct.unpack("=IHH", read(8))
        data = read(size - 8)
        if obj == 3:
            break
        if obj == 2 and opcode == 0:
            name, length = struct.unpack_from("=II", data)
            if data[8:8 + length - 1] == b"zwlr_virtual_pointer_manager_v1":
                manager = data[:-4]  # registry name and padded interface string
    if manager is None:
        raise RuntimeError("Sway does not advertise the virtual pointer protocol")
    # wl_registry.bind(v1), then create_virtual_pointer(default seat).
    request(2, 0, manager + struct.pack("=II", 1, 4))
    request(4, 0, struct.pack("=II", 0, 5))


def main():
    # Never dispatch input to a socket inherited from the user's session.
    env = os.environ.copy()
    for key in ("SWAYSOCK", "I3SOCK", "DISPLAY", "WAYLAND_DISPLAY", "WAYLAND_SOCKET", "DBUS_SESSION_BUS_ADDRESS"):
        env.pop(key, None)
    for name in ("sway", "swaymsg", "wtype", "wlrctl"):
        if not shutil.which(name):
            raise SystemExit(f"{name} required for the Wayland test")
    with tempfile.TemporaryDirectory(prefix="lge-wayland-") as tmp:
        base = Path(tmp)
        config = base / "config"
        config.write_text("xwayland disable\ndefault_border none\nseat seat0 fallback true\nseat seat0 attach *\noutput * mode 1280x800\n")
        env.update(XDG_RUNTIME_DIR=tmp, WLR_BACKENDS="headless", WLR_RENDERER="pixman",
                   WLR_LIBINPUT_NO_DEVICES="1", WLR_HEADLESS_OUTPUTS="1")
        compositor = subprocess.Popen(["sway", "-c", config], env=env)
        try:
            for _ in range(150):
                ipc = next(base.glob("sway-ipc.*.sock"), None)
                display = next((f for f in base.glob("wayland-*") if f.is_socket()), None)
                if ipc and display:
                    break
                if compositor.poll() is not None:
                    raise SystemExit("Private Wayland compositor exited")
                time.sleep(.04)
            else:
                raise SystemExit("No sockets for the private Wayland compositor")
            env.update(SWAYSOCK=str(ipc), WAYLAND_DISPLAY=display.name, SDL_VIDEO_DRIVER="wayland",
                       SDL_AUDIO_DRIVER="dummy", MESA_SHADER_CACHE_DISABLE="true",
                       LGE_TEST_DISPLAY=tmp, LGE_SWAYMSG=shutil.which("swaymsg"),
                       LGE_WLRCTL=shutil.which("wlrctl"), LGE_WTYPE=shutil.which("wtype"))
            with socket.socket(socket.AF_UNIX) as seat:
                keep_pointer(seat, display)
                keyboard = subprocess.Popen(["wtype", "-s", "260000"], env=env)
                try:
                    subprocess.run(["sh", "native/lisp", "--script", "test/native-window.lisp"],
                                   env=env, check=True, timeout=240)
                finally:
                    keyboard.terminate()
                    keyboard.wait(timeout=5)
        finally:
            if compositor.poll() is None:
                compositor.terminate()
                compositor.wait(timeout=10)


if __name__ == "__main__":
    main()
