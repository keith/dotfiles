#!/usr/bin/env bash

set -euo pipefail

# NOTE: This script probably assumes you've already run `ubuntu-default-install.sh`

sudo apt-get install -y \
  avahi-daemon \
  lm-sensors \
  nmap \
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

# Needed for gpg-agent forwarding
echo 'StreamLocalBindUnlink yes' | sudo tee /etc/ssh/sshd_config.d/99_stream_local_bind_unlink.conf

systemctl restart sshd

cat <<'EOF' | sudo tee /etc/landscape/client.conf
[sysinfo]
exclude_sysinfo_plugins = Temperature
EOF

sudo rm -f /etc/update-motd.d/51-custom-temperature
sudo ln -s "$HOME/.bin/cpu-temp" /etc/update-motd.d/51-custom-temperature
sudo rm -f /etc/update-motd.d/00-header
sudo rm -f /etc/update-motd.d/10-help-text

"$(dirname -- "${BASH_SOURCE[0]}")/local-ufw-setup.sh"
