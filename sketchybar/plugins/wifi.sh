#!/bin/bash

update() {
  source "$CONFIG_DIR/icons.sh"
  DEVICE=$(networksetup -listallhardwareports | awk '/Hardware Port: Wi-Fi/ { getline; print $2 }')
  DEVICE=${DEVICE:-en0}
  INFO=$(networksetup -getairportnetwork "$DEVICE" | sed 's/Current Wi-Fi Network: //')
  IP=$(ipconfig getifaddr "$DEVICE")
  if [ -n "$IP" ]; then
    ICON="$WIFI_CONNECTED"
    LABEL="$INFO ($IP)"
  else
    ICON="$WIFI_DISCONNECTED"
    LABEL="Disconnected"
  fi

  sketchybar --set $NAME icon="$ICON" label="$LABEL"
}

click() {
  CURRENT_WIDTH="$(sketchybar --query $NAME | jq -r .label.width)"

  WIDTH=0
  if [ "$CURRENT_WIDTH" -eq "0" ]; then
    WIDTH=dynamic
  fi

  sketchybar --animate sin 20 --set $NAME label.width="$WIDTH"
}

case "$SENDER" in
  "wifi_change"|"routine"|"system_woke") update
  ;;
  "mouse.clicked") click
  ;;
esac
