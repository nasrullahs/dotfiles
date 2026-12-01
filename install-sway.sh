#!/usr/bin/env bash
set -euo pipefail

repository_directory="$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")" && pwd)"

required_packages=(
    sway swayidle swaylock waybar wlsunset
    grimshot imagemagick python3-requests curl
    xwayland suckless-tools gnome-terminal
    network-manager-gnome blueman alsa-utils brightnessctl pavucontrol
    fonts-font-awesome fonts-noto-color-emoji
    zsh git ripgrep tree htop colordiff emacs global debian-goodies
    ipython3 python3-pip foliate needrestart
)

sudo apt-get update --error-on=any
sudo apt-get install -y "${required_packages[@]}"

# Allow brightness adjustments without sudo.
sudo usermod -aG video "$USER"
sudo chmod +s "$(command -v brightnessctl)"

# Required by the Waybar weather script.
python3 -c 'import requests'

link_file() {
    local source_file="$repository_directory/$1"
    local destination_file="$2"

    if [[ -L "$destination_file" && "$(readlink -- "$destination_file")" == "$source_file" ]]; then
        return
    fi
    if [[ -e "$destination_file" || -L "$destination_file" ]]; then
        if [[ "${3:-}" != "backup" ]]; then
            printf 'Refusing to replace existing file: %s\n' "$destination_file" >&2
            exit 1
        fi
        if [[ -e "$destination_file.bak" || -L "$destination_file.bak" ]]; then
            printf 'Refusing to overwrite existing backup: %s\n' "$destination_file.bak" >&2
            exit 1
        fi
        mv -- "$destination_file" "$destination_file.bak"
    fi
    mkdir -p -- "$(dirname -- "$destination_file")"
    ln -s -- "$source_file" "$destination_file"
}

chmod +x "$repository_directory/local/bin/setup-sway-monitors" \
    "$repository_directory/local/bin/sway-output-watcher" \
    "$repository_directory/local/bin/start-night-light" \
    "$repository_directory/local/bin/sway-screen-lock" \
    "$repository_directory/local/bin/sway-suspend" \
    "$repository_directory/local/bin/sway-set-wallpaper" \
    "$repository_directory/local/bin/waybar/weather"

mkdir -p -- "$HOME/.config/sway"

# local settings
if [[ ! -e "$HOME/.gitconfig-local" && ! -L "$HOME/.gitconfig-local" ]]; then
    cat > "$HOME/.gitconfig-local" <<'EOF'
# [user]
#     name = Your Name
#     email = you@example.com
EOF
fi

if [[ ! -e "$HOME/.zsh_local.zsh" && ! -L "$HOME/.zsh_local.zsh" ]]; then
    cat > "$HOME/.zsh_local.zsh" <<'EOF'
# alias cdp='cd ~/src/my-project/'
EOF
fi

if [[ ! -e "$HOME/.config/sway/config-local.conf" && ! -L "$HOME/.config/sway/config-local.conf" ]]; then
    cat > "$HOME/.config/sway/config-local.conf" <<'EOF'
# Machine-local settings, included at the end of the shared Sway config.
# exec slack
EOF
fi

if [[ ! -e "$HOME/.config/sway/monitors.json" && ! -L "$HOME/.config/sway/monitors.json" ]]; then
    cp -- "$repository_directory/config/sway/monitors.example.json" "$HOME/.config/sway/monitors.json"
fi
python3 "$repository_directory/local/bin/setup-sway-monitors" \
    --config "$HOME/.config/sway/monitors.json" --generate-config
link_file config/sway/config "$HOME/.config/sway/config"
link_file config/environment.d/999-local-bin.conf "$HOME/.config/environment.d/999-local-bin.conf"
link_file config/waybar/config "$HOME/.config/waybar/config"
link_file config/waybar/style.css "$HOME/.config/waybar/style.css"
link_file local/bin/setup-sway-monitors "$HOME/.local/bin/setup-sway-monitors"
link_file local/bin/sway-output-watcher "$HOME/.local/bin/sway-output-watcher"
link_file local/bin/start-night-light "$HOME/.local/bin/start-night-light"
link_file local/bin/sway-screen-lock "$HOME/.local/bin/sway-screen-lock"
link_file local/bin/sway-suspend "$HOME/.local/bin/sway-suspend"
link_file local/bin/sway-set-wallpaper "$HOME/.local/bin/sway-set-wallpaper"
link_file local/bin/waybar "$HOME/.local/bin/waybar"
link_file zshrc "$HOME/.zshrc" backup
link_file emacs "$HOME/.emacs" backup
link_file gitconfig "$HOME/.gitconfig" backup
link_file gitignore_global "$HOME/.gitignore_global" backup
link_file local/bin/make-backup "$HOME/.local/bin/make-backup"
link_file local/bin/gup "$HOME/.local/bin/gup"
link_file local/bin/org2markdown "$HOME/.local/bin/org2markdown"
link_file config/keymapper.conf "$HOME/.config/keymapper.conf"

printf '%s\n' 'Sway configuration and scripts installed.'
cat <<EOF

Manual setup:
  - Keymapper: install https://github.com/houmain/keymapper, enable/start
    keymapperd.
  - Different monitors: update ~/.config/sway/monitors.json using the identities
    from ~/.local/bin/setup-sway-monitors --list, then run
    ~/.local/bin/setup-sway-monitors to regenerate the display configuration,
    reload Sway, and apply the layout.
    The helper requires a laptop panel and saved left/right monitor entries.
EOF
