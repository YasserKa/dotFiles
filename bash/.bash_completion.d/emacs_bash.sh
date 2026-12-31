# Only used by Emacs' completion process, not by your terminal.
# Git won't list some options outside a repository, so use an empty one there.
git() {
  local repo="${XDG_CACHE_HOME:-$HOME/.cache}/emacs-empty-git-repo"
  if [[ "$*" == *--git-completion-helper* ]] &&
    ! command git rev-parse --git-dir &>/dev/null; then
    [[ -d "$repo/.git" ]] || command git init -q "$repo" &>/dev/null
    GIT_DIR="$repo/.git" command git "$@"
  else
    command git "$@"
  fi
}
