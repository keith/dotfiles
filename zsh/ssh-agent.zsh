# SSH logins on a headless host don't inherit the systemd user agent socket.
if [[ $OSTYPE == linux* && -n ${SSH_CONNECTION:-} &&
      -z ${SSH_AUTH_SOCK:-} && -n ${XDG_RUNTIME_DIR:-} &&
      -S "$XDG_RUNTIME_DIR/openssh_agent" ]] &&
   ! systemctl --user is-active --quiet graphical-session.target; then
  export SSH_AUTH_SOCK="$XDG_RUNTIME_DIR/openssh_agent"
fi
