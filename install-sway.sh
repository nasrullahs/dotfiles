#!/usr/bin/env bash
set -euo pipefail

repository_directory="$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")" && pwd)"

for required_command in python3 swaymsg sway waybar curl wlsunset swaylock swayidle grim grimshot convert jq swaybg; do
    if ! command -v "$required_command" >/dev/null; then
        printf 'Required command is missing: %s\n' "$required_command" >&2
        exit 1
    fi
done

link_file() {
    local source_file="$repository_directory/$1"
    local destination_file="$2"

    if [[ -L "$destination_file" && "$(readlink -- "$destination_file")" == "$source_file" ]]; then
        return
    fi
    if [[ -e "$destination_file" || -L "$destination_file" ]]; then
        printf 'Refusing to replace existing file: %s\n' "$destination_file" >&2
        exit 1
    fi
    mkdir -p -- "$(dirname -- "$destination_file")"
    ln -s -- "$source_file" "$destination_file"
}

chmod +x "$repository_directory/local/bin/setup-sway-monitors" \
    "$repository_directory/local/bin/sway-output-watcher" \
    "$repository_directory/local/bin/start-night-light" \
    "$repository_directory/local/bin/sway-screen-lock" \
    "$repository_directory/local/bin/sway-suspend" \
    "$repository_directory/local/bin/sway-set-wallpaper"

link_file config/sway/monitors.json "$HOME/.config/sway/monitors.json"
python3 "$repository_directory/local/bin/setup-sway-monitors" \
    --config "$HOME/.config/sway/monitors.json" --generate-config
link_file config/sway/config "$HOME/.config/sway/config"
link_file config/waybar/config "$HOME/.config/waybar/config"
link_file config/waybar/style.css "$HOME/.config/waybar/style.css"
link_file local/bin/setup-sway-monitors "$HOME/.local/bin/setup-sway-monitors"
link_file local/bin/sway-output-watcher "$HOME/.local/bin/sway-output-watcher"
link_file local/bin/start-night-light "$HOME/.local/bin/start-night-light"
link_file local/bin/sway-screen-lock "$HOME/.local/bin/sway-screen-lock"
link_file local/bin/sway-suspend "$HOME/.local/bin/sway-suspend"
link_file local/bin/sway-set-wallpaper "$HOME/.local/bin/sway-set-wallpaper"

printf '%s\n' 'Sway configuration and monitor commands are installed.' \
    'Preview with: setup-sway-monitors --dry-run' \
    'Start automatic layouts when ready with: sway-output-watcher' \
    'The watcher also starts automatically at the next Sway login.'
