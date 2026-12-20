#!/usr/bin/env bash

set -euo pipefail

script=$(realpath -- "${BASH_SOURCE[0]}")
agents_dir="$HOME/Library/LaunchAgents"
domain="gui/$UID"
mkdir -p "$agents_dir"

shopt -s nullglob
for plist in "${script%/*}"/launchd/*.plist; do
  target="$agents_dir/${plist##*/}"
  label=$(plutil -extract Label raw -o - "$plist")

  if [[ ! -e "$target" && ! -L "$target" ]]; then
    ln -s "$plist" "$target"
  elif [[ ! "$target" -ef "$plist" ]]; then
    echo "Refusing to replace $target" >&2
    exit 1
  fi

  if ! launchctl print "$domain/$label" >/dev/null 2>&1; then
    launchctl bootstrap "$domain" "$target"
  fi
done
