#!/bin/bash

CONFIG_DIR="$HOME/.config/sketchybar"
CURRENT=$(cat "$CONFIG_DIR/.current-theme" 2>/dev/null || echo "catppuccin")
# A stale or mistyped theme name would otherwise leave every color empty.
[ -f "$CONFIG_DIR/themes/${CURRENT}.sh" ] || CURRENT=catppuccin
source "$CONFIG_DIR/themes/${CURRENT}.sh"
