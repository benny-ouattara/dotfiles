#!/bin/bash

# Refreshed hourly. For an immediate refresh after a manual upgrade:
#   sketchybar --trigger brew_update

brew=(
  icon=􀐛
  label=?
  padding_right=10
  script="$PLUGIN_DIR/brew.sh"
  update_freq=3600
  updates=on
)

sketchybar --add event brew_update \
           --add item brew right   \
           --set brew "${brew[@]}" \
           --subscribe brew brew_update

