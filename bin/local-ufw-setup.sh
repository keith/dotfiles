#!/usr/bin/env bash

set -euo pipefail

# shellcheck source=/dev/null
source /etc/os-release

packages=()
if ! command -v ufw >/dev/null; then
  packages+=(ufw)
fi
if ! command -v fail2ban-client >/dev/null; then
  packages+=(fail2ban)
fi
if ! /usr/bin/python3 -c 'import systemd.journal' 2>/dev/null; then
  case "$ID" in
    ubuntu) packages+=(python3-systemd) ;;
    arch) packages+=(python-systemd) ;;
  esac
fi
if ! command -v ufw-docker >/dev/null && ! command -v curl >/dev/null; then
  packages+=(curl)
fi
if (( ${#packages[@]} )); then
  case "$ID" in
    ubuntu) sudo apt-get install -y "${packages[@]}" ;;
    arch) sudo pacman -S --noconfirm --needed "${packages[@]}" ;;
    *) echo "Install these packages first: ${packages[*]}" >&2; exit 1 ;;
  esac
fi

if ! ufw_docker=$(command -v ufw-docker); then
  ufw_docker=/usr/local/bin/ufw-docker
  (
    download=$(mktemp)
    trap 'rm -f -- "$download"' EXIT
    curl -fsSL -o "$download" https://raw.githubusercontent.com/chaifeng/ufw-docker/refs/tags/251123/ufw-docker
    printf '%s  %s\n' c3e5f0bf6061a3a2e7d7ac06abc80665707d2f4c91e90d76f22e4168863fb472 "$download" | sha256sum --check --status
    sudo install -m 0755 "$download" "$ufw_docker"
  )
fi

# Keep existing rules and add SSH before setting the default incoming policy.
sudo ufw limit 22/tcp comment 'SSH'
sudo ufw default deny incoming
sudo ufw default allow outgoing
sudo ufw allow in proto udp to 224.0.0.251 port 5353 comment 'mDNS IPv4'
sudo ufw allow in proto udp to ff02::fb port 5353 comment 'mDNS IPv6'
sudo ufw allow 41641/udp comment 'Tailscale direct connections'

# These rules match once libvirt creates its default bridge.
sudo ufw allow in on virbr0 from 0.0.0.0/0 to any port 53 comment 'libvirt guest DNS'
sudo ufw allow in on virbr0 proto udp from 0.0.0.0/0 port 68 to any port 67 comment 'libvirt guest DHCP'

sudo ufw allow 1985/tcp comment 'buildbuddy dev server'
sudo ufw allow 8080/tcp comment 'buildbuddy dev server'

sudo ufw --force enable
sudo systemctl enable --now ufw.service

sudo "$ufw_docker" install
sudo ufw reload

sudo install -d -m 0755 /etc/fail2ban/jail.d
cat <<'EOF' | sudo tee /etc/fail2ban/jail.d/99-sshd.local
[sshd]
enabled = true
backend = systemd
banaction = ufw
EOF

sudo fail2ban-client -t
sudo systemctl enable fail2ban.service
sudo systemctl restart fail2ban.service
