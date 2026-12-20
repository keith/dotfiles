#!/usr/bin/env bash

set -euo pipefail

sudo systemctl enable --now tailscaled

state=$(sudo tailscale status --json | jq -r '.BackendState')
if [[ $state == NeedsLogin ]]; then
  if [[ -t 0 && -t 2 ]] &&
    read -r -p 'Sign in to Tailscale now? [y/N] ' answer &&
    [[ $answer =~ ^[Yy]([Ee][Ss])?$ ]]; then
    sudo tailscale up
  else
    echo "Run 'sudo tailscale up' to sign in to Tailscale."
  fi
fi
