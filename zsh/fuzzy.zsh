find_files() {
  command find -L . \( -path '*/\.*' -o -fstype 'dev' -o -fstype 'proc' \) -prune \
    -o -type f -print \
    -o -type l -print 2> /dev/null | sed 1d | cut -b3- | fzy | while read item; do
    printf '%q ' "$item"
  done
  echo
}

trim_quotes() {
  echo "$1" | sed -e 's/"$//' -e 's/^"//'
}

fuzzy_git_files_widget() {
  trap "" INT

  result="$(find-files-async | fzf)"
  if [ "$result" != "" ]; then
    LBUFFER="${LBUFFER}\"$(trim_quotes $result)\""
  fi

  zle redisplay
  trap INT
}

fuzzy_git_changed_files_widget() {
  trap "" INT

  result="$(git dm --name-only --relative=$(git rev-parse --show-prefix) | fzy)"
  if [ "$result" != "" ]; then
    LBUFFER="${LBUFFER}\"$(trim_quotes $result)\""
  fi

  zle redisplay
  trap INT
}

git_status_paths() {
  local prefix
  prefix="$(git rev-parse --show-prefix)" || return

  git status --porcelain=v1 -z | GIT_STATUS_PREFIX="$prefix" perl -MFile::Spec -0ne '
    BEGIN {
      $prefix = $ENV{GIT_STATUS_PREFIX} || ".";
    }

    chomp;

    if ($skip_next_path) {
      $skip_next_path = 0;
      next;
    }

    next unless length($_) >= 4;

    my $status = substr($_, 0, 2);
    my $path = File::Spec->abs2rel(substr($_, 3), $prefix);
    print "$path\n";

    # In porcelain -z output, renamed/copied entries are "XY new\0old\0".
    $skip_next_path = 1 if $status =~ /[RC]/;
  '
}

fuzzy_git_status_widget() {
  trap "" INT

  result="$(git_status_paths | fzy)"

  if [ -n "$result" ]; then
    LBUFFER="${LBUFFER}$result"
  fi

  zle redisplay
  trap INT
}

fuzzy_file_widget() {
  LBUFFER="${LBUFFER}$(find_files)"
  zle redisplay
}

fuzzy_history_widget() {
  LBUFFER="$(fc -l 1 | cut -c 8- | tac | fzy)"
  zle redisplay
}

fuzzy_log_widget() {
  trap "" INT

  result="$(git log -50 --format="%h %s" | fzy)"
  if [[ -n "$result" ]]; then
    LBUFFER="${LBUFFER}$(echo "$result" | cut -d " " -f 1)"
  fi

  zle redisplay
  trap INT
}

fuzzy_bazel_widget() {
  trap "" INT

  local tokens
  tokens=(${(z)LBUFFER})

  query="kind('rule', //...)"
  if [[ ${#tokens[@]} -ge 2 && "${tokens[2]}" == "test" ]]; then
    query="kind('(test|test_suite) rule', //...)"
  fi

  result=$(bz query --keep_going --noshow_progress "$query" 2>/dev/null | fzf)
  if [[ -n "$result" ]]; then
    LBUFFER="${LBUFFER}$result"
  fi

  zle redisplay
  trap INT
}

zle     -N   fuzzy_git_status_widget
bindkey '^F' fuzzy_git_status_widget

zle     -N   fuzzy_file_widget
bindkey '^T' fuzzy_file_widget

zle     -N   fuzzy_git_files_widget
bindkey '^G' fuzzy_git_files_widget

zle     -N   fuzzy_git_changed_files_widget
bindkey '^O' fuzzy_git_changed_files_widget

zle     -N   fuzzy_history_widget
bindkey '^U' fuzzy_history_widget

zle     -N   fuzzy_log_widget
bindkey '^N' fuzzy_log_widget

zle     -N   fuzzy_bazel_widget
bindkey '^V' fuzzy_bazel_widget
