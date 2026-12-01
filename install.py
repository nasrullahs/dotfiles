#!/usr/bin/env python3
"""Install packages, apply dotfiles, and report obsolete links into this checkout."""

import argparse
import os
from pathlib import Path
import shutil
import subprocess
import sys


REPOSITORY_DIRECTORY = Path(__file__).resolve().parent

REQUIRED_PACKAGES = [
    "sway",
    "swayidle",
    "swaylock",
    "waybar",
    "wlsunset",
    "grimshot",
    "imagemagick",
    "python3-requests",
    "curl",
    "xwayland",
    "suckless-tools",
    "gnome-terminal",
    "network-manager-gnome",
    "blueman",
    "alsa-utils",
    "brightnessctl",
    "pavucontrol",
    "fonts-font-awesome",
    "fonts-noto-color-emoji",
    "zsh",
    "git",
    "ripgrep",
    "tree",
    "htop",
    "colordiff",
    "emacs",
    "global",
    "debian-goodies",
    "ipython3",
    "python3-pip",
    "foliate",
    "needrestart",
]

# Destination paths are relative to home; source paths are relative to the checkout.
LINK_TARGETS = {
    ".config/sway/config": "config/sway/config",
    ".config/environment.d/999-local-bin.conf": "config/environment.d/999-local-bin.conf",
    ".config/waybar/config": "config/waybar/config",
    ".config/waybar/style.css": "config/waybar/style.css",
    ".local/bin/setup-monitors": "local/bin/setup-monitors",
    ".local/bin/start-night-light": "local/bin/start-night-light",
    ".local/bin/screen-lock": "local/bin/screen-lock",
    ".local/bin/suspend": "local/bin/suspend",
    ".local/bin/set-wallpaper": "local/bin/set-wallpaper",
    ".local/bin/waybar": "local/bin/waybar",
    ".zshrc": "zshrc",
    ".emacs": "emacs",
    ".gitconfig": "gitconfig",
    ".gitignore_global": "gitignore_global",
    ".local/bin/make-backup": "local/bin/make-backup",
    ".local/bin/gup": "local/bin/gup",
    ".local/bin/org2markdown": "local/bin/org2markdown",
    ".config/keymapper.conf": "config/keymapper.conf",
}
BACKUP_DESTINATIONS = {".zshrc", ".emacs", ".gitconfig", ".gitignore_global"}


def install_packages():
    subprocess.run(["sudo", "apt-get", "update", "--error-on=any"], check=True)
    subprocess.run(["sudo", "apt-get", "install", "-y", *REQUIRED_PACKAGES], check=True)

    # Allow brightness adjustments without sudo.
    subprocess.run(["sudo", "usermod", "-aG", "video", os.environ["USER"]], check=True)
    brightnessctl_path = shutil.which("brightnessctl")
    if brightnessctl_path is None:
        raise RuntimeError("brightnessctl was not found after package installation")
    subprocess.run(["sudo", "chmod", "+s", brightnessctl_path], check=True)

    subprocess.run([sys.executable, "-c", "import requests"], check=True)
    for script_name in (
        "setup-monitors", "start-night-light", "screen-lock", "suspend",
        "set-wallpaper", "waybar/weather",
    ):
        script_path = REPOSITORY_DIRECTORY / "local/bin" / script_name
        script_path.chmod(script_path.stat().st_mode | 0o111)


def create_local_settings(home_directory):
    defaults = {
        ".gitconfig-local": (
            "# [user]\n"
            "#     name = Your Name\n"
            "#     email = you@example.com\n"
        ),
        ".zsh_local.zsh": "# alias cdp='cd ~/src/my-project/'\n",
        ".config/sway/config-local.conf": (
            "# Machine-local settings, included at the end of the shared Sway config.\n"
            "# exec slack\n"
        ),
        ".config/sway/monitors.json": (
            REPOSITORY_DIRECTORY / "config/sway/monitors.example.json"
        ).read_text(encoding="utf-8"),
    }
    for relative_path, contents in defaults.items():
        destination = home_directory / relative_path
        if destination.exists() or destination.is_symlink():
            continue
        destination.parent.mkdir(parents=True, exist_ok=True)
        with destination.open("x", encoding="utf-8") as settings_file:
            settings_file.write(contents)


def link_file(source, destination, allow_backup=False):
    if destination.is_symlink() and destination.readlink() == source:
        return
    if destination.exists() or destination.is_symlink():
        if not allow_backup:
            raise RuntimeError(f"Refusing to replace existing file: {destination}")
        if destination.is_symlink():
            destination.unlink()
        else:
            backup_path = destination.with_name(f"{destination.name}.bak")
            if backup_path.exists() or backup_path.is_symlink():
                raise RuntimeError(f"Refusing to overwrite existing backup: {backup_path}")
            destination.rename(backup_path)
    destination.parent.mkdir(parents=True, exist_ok=True)
    destination.symlink_to(source)


def apply_configuration(home_directory):
    create_local_settings(home_directory)
    subprocess.run([
        sys.executable, str(REPOSITORY_DIRECTORY / "local/bin/setup-monitors"),
        "--config", str(home_directory / ".config/sway/monitors.json"),
        "--generate-config",
    ], check=True)
    for destination, source in LINK_TARGETS.items():
        link_file(
            REPOSITORY_DIRECTORY / source,
            home_directory / destination,
            allow_backup=destination in BACKUP_DESTINATIONS,
        )


def scan_error(error):
    raise error


def find_obsolete_links(home_directory):
    managed_links = {home_directory / destination for destination in LINK_TARGETS}
    obsolete_links = []

    # Do not traverse directory symlinks or modify files inside the checkout.
    for directory, directory_names, file_names in os.walk(
        home_directory, followlinks=False, onerror=scan_error,
    ):
        directory_names[:] = [
            name for name in directory_names
            if Path(directory, name) != REPOSITORY_DIRECTORY
        ]
        for name in directory_names + file_names:
            link = Path(directory, name)
            if not link.is_symlink() or link in managed_links:
                continue
            target = link.readlink()
            target_path = Path(os.path.abspath(link.parent / target))
            if target_path == REPOSITORY_DIRECTORY or REPOSITORY_DIRECTORY in target_path.parents:
                obsolete_links.append({"path": link, "target": target})
    return sorted(obsolete_links, key=lambda link: str(link["path"]))


def clean_obsolete_links(home_directory, prune):
    # Finish the scan before removing anything, so access errors cannot hide links.
    obsolete_links = find_obsolete_links(home_directory)
    for link in obsolete_links:
        if prune:
            if not link["path"].is_symlink() or link["path"].readlink() != link["target"]:
                raise RuntimeError(f"Symlink changed during scan: {link['path']}")
            link["path"].unlink()
            print(f"Removed obsolete symlink: {link['path']} -> {link['target']}")
        else:
            print(f"Obsolete symlink: {link['path']} -> {link['target']}")
    if obsolete_links and not prune:
        print("Review these links, then run ./install.py --prune to remove them.")


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument(
        "--prune", action="store_true",
        help="remove obsolete symlinks into this checkout without deleting their targets",
    )
    arguments = parser.parse_args()
    home_directory = Path.home()

    install_packages()
    apply_configuration(home_directory)
    clean_obsolete_links(home_directory, arguments.prune)

    print("Configuration applied. Machine-local settings were preserved.")
    print("Reload Sway for configuration changes; log out and back in if startup commands changed.")
    print("""
Manual setup:
  - Keymapper: install https://github.com/houmain/keymapper, enable/start
    keymapperd.
  - Different monitors: update ~/.config/sway/monitors.json using the identities
    from ~/.local/bin/setup-monitors --list, then run
    ~/.local/bin/setup-monitors to regenerate the display configuration,
    reload Sway, and apply the layout.
    The helper requires a laptop panel and saved left/right monitor entries.
""")


if __name__ == "__main__":
    try:
        main()
    except KeyboardInterrupt:
        sys.exit(130)
    except (OSError, RuntimeError, subprocess.CalledProcessError) as error:
        print(f"Setup failed: {error}", file=sys.stderr)
        sys.exit(1)
