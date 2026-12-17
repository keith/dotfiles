#!/usr/bin/env bash

set -euo pipefail

sudo pacman -S --needed --noconfirm arch-audit

# Let systemd open only the MOTD file for the sandboxed audit process.
sudo install -d -m 0755 /etc/systemd/system/{arch-audit.service,arch-audit.timer}.d
sudo tee /etc/systemd/system/arch-audit.service.d/motd.conf >/dev/null <<'EOF'
[Service]
# Allow the local systemd-resolved socket for DNS lookups.
RestrictAddressFamilies=AF_UNIX
StandardOutput=truncate:/run/motd.d/90-arch-audit
StandardError=journal
ExecStart=
ExecStart=:/usr/bin/bash -c '\
  if ! report=$(timeout 2m arch-audit -uc --color never); then \
    echo "[arch-audit] Security check failed. See journalctl -u arch-audit.service"; \
    exit 1; \
  fi; \
  if [[ -n $report ]]; then \
    echo "[arch-audit] Security updates available"; \
    echo "$report"; \
    echo "$report" >&2; \
  fi'
EOF

# /run is cleared on reboot. Refresh then as well as on the daily schedule.
sudo tee /etc/systemd/system/arch-audit.timer.d/motd.conf >/dev/null <<'EOF'
[Timer]
OnBootSec=5min
EOF
sudo tee /etc/tmpfiles.d/arch-audit-motd.conf >/dev/null <<'EOF'
f /run/motd.d/90-arch-audit 0644 root root - -
EOF
sudo systemd-tmpfiles --create /etc/tmpfiles.d/arch-audit-motd.conf
sudo systemctl daemon-reload
sudo systemctl enable --now arch-audit.timer
sudo systemctl start arch-audit.service
