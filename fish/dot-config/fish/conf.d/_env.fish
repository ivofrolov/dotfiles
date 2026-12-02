set -g __fish_git_prompt_show_informative_status 'yes'
set fish_greeting

command -q brew; or /opt/homebrew/bin/brew shellenv | source
set -x HOMEBREW_NO_ENV_HINTS 1

set -x EDITOR nano
set -x PAGER less
set -x LESS '-iRF'

if status is-interactive
    command -q direnv; and direnv hook fish | source
end

if test -n "$INSIDE_EMACS"
    set -x EDITOR "emacsclient -q"
end
