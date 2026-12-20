#!/usr/bin/env bash

set -euo pipefail

# NOTE: This script probably assumes you've already run `ubuntu-default-install.sh`

(
  repo="https://pkgs.tailscale.com/stable/ubuntu/$(lsb_release -cs)"
  tmpdir=$(mktemp -d)
  trap 'rm -rf -- "$tmpdir"' EXIT
  curl -fsSL "$repo.noarmor.gpg" -o "$tmpdir/keyring.gpg"
  curl -fsSL "$repo.tailscale-keyring.list" -o "$tmpdir/tailscale.list"
  sudo install -m 0644 "$tmpdir/keyring.gpg" /usr/share/keyrings/tailscale-archive-keyring.gpg
  sudo install -m 0644 "$tmpdir/tailscale.list" /etc/apt/sources.list.d/tailscale.list
)
sudo apt-get update
sudo apt-get install -y \
  avahi-daemon \
  lm-sensors \
  nmap \
  tailscale \
  unattended-upgrades

cat <<'EOF' | sudo tee /etc/apt/apt.conf.d/20auto-upgrades
APT::Periodic::Update-Package-Lists "1";
APT::Periodic::Unattended-Upgrade "1";
EOF

sudo systemctl enable --now apt-daily.timer apt-daily-upgrade.timer

# Setup SysRq key to allow for emergency system commands (e.g., prioritize OOM
# kill, kill all processes, etc.)
echo 'kernel.sysrq=1' | sudo tee /etc/sysctl.d/99-sysrq.conf
sudo sysctl -p /etc/sysctl.d/99-sysrq.conf

# Allow a Git FSMonitor instance for each of many repositories and worktrees.
echo 'fs.inotify.max_user_instances = 1024' | sudo tee /etc/sysctl.d/90-inotify.conf
sudo sysctl -p /etc/sysctl.d/90-inotify.conf

# Raise open-file limits for new login sessions.
cat <<EOF | sudo tee "/etc/security/limits.d/90-$USER-nofile.conf"
$USER soft nofile 65536
$USER hard nofile 1048576
EOF

sudoers_tmp=$(mktemp)
cat > "$sudoers_tmp" <<'EOF'
Defaults:%sudo env_keep += "EDITOR"
Defaults:%sudo env_keep += "SUDO_EDITOR"
Defaults:%sudo env_keep += "PATH"
Defaults:%sudo !secure_path
Defaults !pwfeedback
EOF
sudo visudo -cf "$sudoers_tmp"
# NOTE: Can't have '.' in the file name
sudo install -o root -g root -m 0440 "$sudoers_tmp" /etc/sudoers.d/99-keith-overrides
rm -f "$sudoers_tmp"

# Pass --harden-sshd after verifying key access for the installing user.
"$(dirname -- "${BASH_SOURCE[0]}")/local-sshd-setup.sh" "${1:-}"

cat <<'EOF' | sudo tee /etc/landscape/client.conf
[sysinfo]
exclude_sysinfo_plugins = Temperature
EOF

sudo rm -f /etc/update-motd.d/51-custom-temperature
sudo ln -s "$HOME/.bin/cpu-temp" /etc/update-motd.d/51-custom-temperature
sudo rm -f /etc/update-motd.d/00-header
sudo rm -f /etc/update-motd.d/10-help-text

"$(dirname -- "${BASH_SOURCE[0]}")/local-ufw-setup.sh"
"$(dirname -- "${BASH_SOURCE[0]}")/local-tailscale-setup.sh"
