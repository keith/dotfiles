#!/usr/bin/env bash

set -euo pipefail

# Pass --harden-sshd only after testing a public-key login for this account.
# Keep the current session open until a second login succeeds after the reload.
case "${1:-}" in
  --harden-sshd) harden=true ;;
  '') harden=false ;;
  *) echo "Usage: $0 [--harden-sshd]" >&2; exit 1 ;;
esac

# shellcheck source=/dev/null
source /etc/os-release
case "$ID" in
  arch) service=sshd.service ;;
  ubuntu) service=ssh.service ;;
  *) echo "Unsupported distribution: $ID" >&2; exit 1 ;;
esac

dir=/etc/ssh/sshd_config.d
config=$dir/20-hardening.conf
tmp=$(mktemp -d)
rollback=false
cleanup() {
  if $rollback; then
    sudo rm -f -- "$config"
  fi
  rm -rf -- "$tmp"
}
trap cleanup EXIT

if $harden; then
  user=$(id -un)
  if [[ $EUID == 0 || ! $user =~ ^[a-zA-Z_][a-zA-Z0-9_.-]*$ ]]; then
    echo "Run as the non-root account that should have SSH access." >&2
    exit 1
  fi
  if ! ssh-keygen -lf "$HOME/.ssh/authorized_keys" >/dev/null; then
    echo "Set up and test SSH key access for $user before hardening." >&2
    exit 1
  fi

  cat > "$tmp/20-hardening.conf" <<EOF
PermitRootLogin no
PasswordAuthentication no
KbdInteractiveAuthentication no
AuthenticationMethods publickey
AllowUsers $user
EOF
  if [[ -e $config || -L $config ]]; then
    if ! sudo cmp -s "$tmp/20-hardening.conf" "$config"; then
      echo "Refusing to overwrite a different configuration in $config" >&2
      exit 1
    fi
  else
    rollback=true
    sudo install -m 0644 "$tmp/20-hardening.conf" "$config"
  fi
fi

# Needed for gpg-agent forwarding.
echo 'StreamLocalBindUnlink yes' | sudo tee "$dir/99_stream_local_bind_unlink.conf" >/dev/null
sudo sshd -t

check_settings() {
  # Earlier settings can win, and repeated AllowUsers directives are additive.
  local effective setting allowed
  effective=$(sudo sshd -T "$@")
  while read -r setting; do
    if ! grep -Fxiq "$setting" <<< "$effective"; then
      echo "Expected SSH setting missing: $setting. Check sshd_config and its includes." >&2
      exit 1
    fi
  done < "$tmp/20-hardening.conf"
  allowed=$(awk 'tolower($1) == "allowusers" {
    for (i = 2; i <= NF; i++) print $i
  }' <<< "$effective" | sort -u)
  if [[ $allowed != "$user" ]]; then
    echo "Conflicting AllowUsers entries in the effective SSH config: $allowed" >&2
    exit 1
  fi
}

if $harden; then
  check_settings
  # Also check Match blocks for the installing account.
  check_settings -C "user=$user"
fi

# Ubuntu may use socket activation, in which case the next start reads the file.
if systemctl is-active --quiet "$service"; then
  sudo systemctl reload "$service"
fi
rollback=false
