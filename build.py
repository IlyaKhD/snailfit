"""Build SnailFit with Nuitka on Windows, macOS or Linux.

Keep this file next to snailfit_gui.py, then run:

    python build.py
    python build.py --version 1.2.0

The finished file is written to dist/.
"""

import argparse
import platform
import re
import shutil
import subprocess
import sys
import tarfile
from pathlib import Path

ROOT = Path(__file__).resolve().parent
BUILD_DIR = ROOT / "build"
DIST_DIR = ROOT / "dist"

APP_NAME = "SnailFit"
DEFAULT_VERSION = "1.0.0"

MAIN_SCRIPT = ROOT / "snailfit_gui.py"
ASSETS_DIR = ROOT / "assets"
LOGO = ROOT / "snailfit_logo.png"
ICON = ROOT / "snail_ap_minimal_eyes.ico"

ARCH_NAMES = {"amd64": "x64", "x86_64": "x64", "arm64": "arm64", "aarch64": "arm64"}


def parse_version():
    parser = argparse.ArgumentParser(description=f"Build {APP_NAME}")
    parser.add_argument("--version", default=DEFAULT_VERSION, help="for example 1.2.0")
    version = parser.parse_args().version.removeprefix("v")
    if not re.fullmatch(r"\d+\.\d+\.\d+", version):
        parser.error("version must look like 1.2.0")
    return version


def check_inputs(paths):
    missing = [str(path) for path in paths if not path.exists()]
    if missing:
        sys.exit("Missing build inputs:\n  " + "\n  ".join(missing))


def optional(path, option):
    """Return the option if the file or folder exists, otherwise say so and skip it."""
    if path.exists():
        return [option]
    print(f"Note: {path.name} not found, building without it", flush=True)
    return []


def run_nuitka(extra_args):
    command = [
        sys.executable, "-m", "nuitka",
        "--standalone",
        "--enable-plugin=pyside6",
        # Matplotlib loads these only when saving, so Nuitka does not find them.
        "--include-module=matplotlib.backends.backend_svg",
        "--include-module=matplotlib.backends.backend_pdf",
        *optional(ASSETS_DIR, f"--include-data-dir={ASSETS_DIR}=assets"),
        *optional(LOGO, f"--include-data-files={LOGO}={LOGO.name}"),
        # Lets the app load the icon for its own windows.
        *optional(ICON, f"--include-data-files={ICON}={ICON.name}"),
        f"--output-dir={BUILD_DIR}",
        "--assume-yes-for-downloads",
        "--remove-output",
        *extra_args,
        str(MAIN_SCRIPT),
    ]
    print("Running:", subprocess.list2cmdline(command), flush=True)
    subprocess.run(command, check=True, cwd=ROOT)


def build_windows(version, arch):
    check_inputs([MAIN_SCRIPT])
    run_nuitka([
        "--onefile",
        "--windows-console-mode=disable",
        *optional(ICON, f"--windows-icon-from-ico={ICON}"),
        f"--output-filename={APP_NAME}.exe",
        f"--product-name={APP_NAME}",
        f"--file-version={version}.0",
    ])
    target = DIST_DIR / f"{APP_NAME}-{version}-windows-{arch}.exe"
    shutil.copy2(BUILD_DIR / f"{APP_NAME}.exe", target)
    return target


def make_mac_icon():
    """Convert the .ico to the .icns format that macOS needs."""
    target = BUILD_DIR / f"{ICON.stem}.icns"
    if ICON.exists():
        from PIL import Image  # installed with matplotlib

        BUILD_DIR.mkdir(exist_ok=True)
        with Image.open(ICON) as image:
            image.convert("RGBA").resize((1024, 1024), Image.LANCZOS).save(target)
    return target


def build_macos(version, arch):
    check_inputs([MAIN_SCRIPT])
    mac_icon = make_mac_icon()
    run_nuitka([
        "--macos-create-app-bundle",
        f"--macos-app-name={APP_NAME}",
        f"--macos-app-version={version}",
        *optional(mac_icon, f"--macos-app-icon={mac_icon}"),
    ])

    # Nuitka names the bundle after the main script.
    built_app = BUILD_DIR / f"{MAIN_SCRIPT.stem}.app"
    app = BUILD_DIR / f"{APP_NAME}.app"
    shutil.rmtree(app, ignore_errors=True)
    built_app.rename(app)

    # ditto keeps the permissions and links that an .app needs.
    target = DIST_DIR / f"{APP_NAME}-{version}-macos-{arch}.zip"
    subprocess.run(
        ["ditto", "-c", "-k", "--keepParent", str(app), str(target)], check=True
    )
    return target


def build_linux(version, arch):
    check_inputs([MAIN_SCRIPT])
    if shutil.which("patchelf") is None:
        sys.exit("patchelf is required: sudo apt-get install patchelf")
    run_nuitka(["--onefile", f"--output-filename={APP_NAME}"])

    # A plain download loses the executable permission; a tar.gz keeps it.
    target = DIST_DIR / f"{APP_NAME}-{version}-linux-{arch}.tar.gz"
    with tarfile.open(target, "w:gz") as archive:
        archive.add(BUILD_DIR / APP_NAME, arcname=APP_NAME)
    return target


def main():
    version = parse_version()
    builders = {
        "Windows": build_windows,
        "Darwin": build_macos,
        "Linux": build_linux,
    }
    builder = builders.get(platform.system())
    if builder is None:
        sys.exit(f"Unsupported system: {platform.system()}")

    machine = platform.machine().lower()
    shutil.rmtree(DIST_DIR, ignore_errors=True)
    DIST_DIR.mkdir()
    target = builder(version, ARCH_NAMES.get(machine, machine))
    print(f"Built {target}")


if __name__ == "__main__":
    try:
        main()
    except subprocess.CalledProcessError as error:
        sys.exit(f"Build failed (exit code {error.returncode})")
