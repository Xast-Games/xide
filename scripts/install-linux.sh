#!/usr/bin/env bash
# Installs Xide for the current user, or reinstalls it over an existing install.
#
#   scripts/install-linux.sh              build and (re)install
#   scripts/install-linux.sh --uninstall  remove an install
#   --icon=NAME                           the icon to install: default, gruvbox or tela
#
# Installs (no root needed):
#   ~/.local/share/xide/                                  the application with its own Java (sbt xide-app/packageApp)
#   ~/.local/bin/xide                                     a link to its launcher
#   ~/.local/share/applications/xide.desktop              the menu / dock entry
#   ~/.local/share/icons/hicolor/scalable/apps/xide.svg
#
# Building needs sbt running on a full JDK 25 (jlink and jpackage); the installed app needs no Java.
# A previous install, packaged or not, is removed completely before the new one takes its place.
set -euo pipefail

APP_ID="xide"
APP_NAME="Xide"
WM_CLASS="org-xast-xide-app-Main"

REPO="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
DATA_HOME="${XDG_DATA_HOME:-$HOME/.local/share}"
APP_DIR="$DATA_HOME/$APP_ID"
BIN_LINK="$HOME/.local/bin/$APP_ID"
DESKTOP_FILE="$DATA_HOME/applications/$APP_ID.desktop"
ICON_FILE="$DATA_HOME/icons/hicolor/scalable/apps/$APP_ID.svg"
STAGE_DIR="$APP_DIR.new"
BUILD_DIR="$REPO/xide-app/target/package/image/$APP_ID"
LOGO_DIR="$REPO/xide-ui/src/main/resources/icons"

logo_for() {
    case "$1" in
        default) echo "$LOGO_DIR/logo.svg" ;;
        gruvbox) echo "$LOGO_DIR/logo_gruvbox.svg" ;;
        tela)    echo "$LOGO_DIR/logo_tela.svg" ;;
        *)       return 1 ;;
    esac
}

say()  { printf '==> %s\n' "$*"; }
warn() { printf 'warning: %s\n' "$*" >&2; }
die()  { printf 'error: %s\n' "$*" >&2; exit 1; }

refresh_caches() {
    if command -v update-desktop-database >/dev/null; then
        update-desktop-database -q "$DATA_HOME/applications" 2>/dev/null || true
    fi
    if command -v gtk-update-icon-cache >/dev/null && [ -f "$DATA_HOME/icons/hicolor/index.theme" ]; then
        gtk-update-icon-cache -q -f -t "$DATA_HOME/icons/hicolor" 2>/dev/null || true
    fi
    # Desktops that watch the folder pick up a changed timestamp without a cache.
    touch "$DATA_HOME/icons/hicolor" 2>/dev/null || true
}

# Only ever delete a folder that holds this app's launcher, never an unrelated one.
check_app_dir() {
    [ ! -e "$APP_DIR" ] || [ -x "$APP_DIR/bin/$APP_ID" ] || die "$APP_DIR exists but is not a $APP_NAME install; not touching it"
}

remove_app_dir() {
    check_app_dir
    rm -rf "$APP_DIR"
}

remove_bin_link() {
    if [ -L "$BIN_LINK" ]; then
        rm -f "$BIN_LINK"
    elif [ -e "$BIN_LINK" ]; then
        warn "$BIN_LINK is not a link made by this script; left as it is"
    fi
}

uninstall() {
    say "Removing $APP_NAME"
    remove_app_dir
    rm -rf "$STAGE_DIR"
    remove_bin_link
    rm -f "$DESKTOP_FILE" "$ICON_FILE"
    refresh_caches
    say "Removed"
}

check_sbt() {
    command -v sbt >/dev/null || die "sbt is needed to build $APP_NAME"
}

# The logo is stored in Git LFS; without `git lfs pull` the file is only a pointer.
check_logo() {
    [ -f "$LOGO" ] || die "logo not found at $LOGO"
    if head -c 200 "$LOGO" | grep -q 'git-lfs.github.com'; then
        die "$LOGO is a Git LFS pointer; run 'git lfs pull' first"
    fi
}

write_desktop_file() {
    mkdir -p "$(dirname "$DESKTOP_FILE")"
    # StartupWMClass is the window class Java derives from the main class, so the dock shows this icon.
    cat > "$DESKTOP_FILE" <<EOF
[Desktop Entry]
Type=Application
Version=1.5
Name=$APP_NAME
GenericName=IDE
Comment=IDE for Xast
Exec="$APP_DIR/bin/$APP_ID" %F
TryExec=$APP_DIR/bin/$APP_ID
Icon=$APP_ID
Terminal=false
Categories=Development;IDE;
Keywords=ide;editor;code;xast;
StartupNotify=true
StartupWMClass=$WM_CLASS
EOF
    if command -v desktop-file-validate >/dev/null; then
        desktop-file-validate "$DESKTOP_FILE" || warn "desktop-file-validate reported problems"
    fi
}

install() {
    check_logo
    check_sbt
    check_app_dir

    # Build before touching the old install, so a failed build leaves it working.
    say "Building"
    (cd "$REPO" && sbt -batch --error xide-app/packageApp)
    [ -x "$BUILD_DIR/bin/$APP_ID" ] || die "build did not produce $BUILD_DIR/bin/$APP_ID"

    rm -rf "$STAGE_DIR"
    mkdir -p "$(dirname "$APP_DIR")"
    cp -r "$BUILD_DIR" "$STAGE_DIR"

    if [ -e "$APP_DIR" ]; then
        say "Replacing the existing install in $APP_DIR"
    else
        say "Installing to $APP_DIR"
    fi
    remove_app_dir
    mv "$STAGE_DIR" "$APP_DIR"

    mkdir -p "$(dirname "$BIN_LINK")"
    remove_bin_link
    [ -e "$BIN_LINK" ] || ln -s "$APP_DIR/bin/$APP_ID" "$BIN_LINK"

    mkdir -p "$(dirname "$ICON_FILE")"
    cp "$LOGO" "$ICON_FILE"

    write_desktop_file
    refresh_caches

    say "Installed with the $ICON icon. Start $APP_NAME from the application menu, or run: $APP_ID"
    case ":$PATH:" in
        *":$HOME/.local/bin:"*) ;;
        *) warn "$HOME/.local/bin is not on your PATH, so '$APP_ID' only works from the menu" ;;
    esac
}

ACTION="install"
ICON="default"

while [ $# -gt 0 ]; do
    case "$1" in
        --uninstall) ACTION="uninstall" ;;
        --icon=*)    ICON="${1#--icon=}" ;;
        --icon)      [ $# -ge 2 ] || die "--icon needs a name: default, gruvbox or tela"; ICON="$2"; shift ;;
        -h|--help)   ACTION="help" ;;
        *)           die "unknown option '$1' (use --help)" ;;
    esac
    shift
done

LOGO="$(logo_for "$ICON")" || die "unknown icon '$ICON' (use default, gruvbox or tela)"

case "$ACTION" in
    install)   install ;;
    uninstall) uninstall ;;
    help)      sed -n '2,15p' "$0" | sed 's/^# \{0,1\}//' ;;
esac
