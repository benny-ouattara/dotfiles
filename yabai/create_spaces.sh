#!/bin/sh

# Make sure every display has at least DESIRED_SPACES_PER_DISPLAY spaces.
# Only creates missing spaces: extra ones are left alone, since they may hold
# windows or have been added on purpose from the bar.

# Run from yabai signals, which do not have the Nix profile on PATH.
export PATH="/run/current-system/sw/bin:/usr/local/bin:$PATH"

DESIRED_SPACES_PER_DISPLAY=4

for display in $(yabai -m query --displays | jq -r '.[].index')
do
  # Native-fullscreen apps get a space of their own; do not count those.
  count=$(yabai -m query --spaces --display "$display" \
            | jq '[.[] | select(."is-native-fullscreen" | not)] | length')

  while [ "${count:-$DESIRED_SPACES_PER_DISPLAY}" -lt "$DESIRED_SPACES_PER_DISPLAY" ]
  do
    # --create takes a display, not a space.
    yabai -m space --create "$display" || break
    count=$((count + 1))
  done
done

sketchybar --trigger space_change --trigger windows_on_spaces
