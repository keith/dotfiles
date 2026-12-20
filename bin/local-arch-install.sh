#!/usr/bin/env bash

set -euo pipefail

packages=(
  arp-scan
  autoconf
  avahi
  base-devel
  bash
  bash-language-server
  clang
  cmake
  colordiff
  ctags
  curl
  dmidecode
  ethtool
  fd
  fwupd
  fzf
  fzy
  gdb
  git
  git-zsh-completion
  github-cli
  go
  htop
  hyperfine
  jq
  less
  lldb
  lm_sensors
  lsof
  lua-language-server
  make
  man-db
  man-pages
  ncdu
  neovim
  networkmanager
  ninja
  nmap
  nodejs
  openbsd-netcat
  openssh
  pacman-contrib
  parallel
  patchelf
  podman
  pre-commit
  protobuf
  pyenv
  python-neovim
  python-pip
  ripgrep
  shellcheck
  speedtest-cli
  strace
  stylua
  sudo
  tailscale
  tmux
  tokei
  tree
  tree-sitter-cli
  ufw
  unzip
  usbutils
  uv
  vim
  wget
  wireless-regdb
  zip
  zsh
)

sudo pacman -S --noconfirm --needed "${packages[@]}"

sudo timedatectl set-ntp true

# Must happen in order for stub-resolv.conf to exist
sudo systemctl enable --now systemd-resolved

sudo mkdir -p /etc/NetworkManager/conf.d
cat <<'EOF' | sudo tee /etc/NetworkManager/conf.d/dns.conf
[main]
dns=systemd-resolved
EOF
sudo ln -rsf /run/systemd/resolve/stub-resolv.conf /etc/resolv.conf

sudo install -d -m 0755 /etc/systemd/resolved.conf.d
cat <<'EOF' | sudo tee /etc/systemd/resolved.conf.d/90-mdns.conf
[Resolve]
# Avahi owns mDNS announcements; resolved still handles .local lookups.
MulticastDNS=resolve
EOF
sudo chmod 0644 /etc/systemd/resolved.conf.d/90-mdns.conf

sudo systemctl disable --now systemd-networkd 2>/dev/null || true
sudo systemctl enable --now NetworkManager sshd
sudo systemctl restart NetworkManager sshd

# Wait until DNS actually works
until getent ahostsv4 github.com >/dev/null 2>&1; do
  echo "Waiting for DNS..."
  sleep 2
done

# Restart after resolved stops advertising to clear any hostname conflict suffix.
sudo systemctl enable --now avahi-daemon
sudo systemctl restart avahi-daemon

sudo systemctl enable --now fwupd-refresh.timer
"$(dirname -- "${BASH_SOURCE[0]}")/local-arch-audit-setup.sh"

go install github.com/bazelbuild/bazelisk@latest
go install github.com/bazelbuild/buildtools/buildifier@latest
go install github.com/bazelbuild/buildtools/buildozer@latest

# Setup SysRq key to allow for emergency system commands (e.g., prioritize OOM
# kill, kill all processes, etc.)
echo 'kernel.sysrq=1' | sudo tee /etc/sysctl.d/99-sysrq.conf
sudo sysctl -p /etc/sysctl.d/99-sysrq.conf

# Allow a Git FSMonitor instance for each of many repositories and worktrees.
echo 'fs.inotify.max_user_instances = 1024' | sudo tee /etc/sysctl.d/90-inotify.conf
sudo sysctl -p /etc/sysctl.d/90-inotify.conf

# Raise open-file limits for new login sessions.
sudo install -d -m 0755 /etc/security/limits.d
cat <<EOF | sudo tee "/etc/security/limits.d/90-$USER-nofile.conf"
$USER soft nofile 65536
$USER hard nofile 1048576
EOF

sudoers_tmp=$(mktemp)
cat > "$sudoers_tmp" <<'EOF'
%wheel ALL=(ALL:ALL) ALL

Defaults:%wheel env_keep += "EDITOR"
Defaults:%wheel env_keep += "SUDO_EDITOR"
Defaults:%wheel env_keep += "PATH"
Defaults:%wheel !secure_path
EOF
sudo visudo -cf "$sudoers_tmp"
# NOTE: Can't have '.' in the file name
sudo install -o root -g root -m 0440 "$sudoers_tmp" /etc/sudoers.d/env_keep_editor
rm -f "$sudoers_tmp"

# Pass --harden-sshd after verifying key access for the installing user.
"$(dirname -- "${BASH_SOURCE[0]}")/local-sshd-setup.sh" "${1:-}"

if ! command -v yay 2>/dev/null; then
  rm -rf /tmp/yaysetup
  git clone https://aur.archlinux.org/yay.git /tmp/yaysetup
  pushd /tmp/yaysetup
  makepkg -s
  sudo pacman -U --noconfirm ./*.tar.zst
  popd
fi

aur_packages=(
  ansifilter
  forkstat
)

yay -S "${aur_packages[@]}" --needed

"$(dirname -- "${BASH_SOURCE[0]}")/local-ufw-setup.sh"
"$(dirname -- "${BASH_SOURCE[0]}")/local-tailscale-setup.sh"
