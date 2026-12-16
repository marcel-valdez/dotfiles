# ~/.bashrc: executed by bash(1) for non-login shells.
# see /usr/share/doc/bash/examples/startup-files (in the package bash-doc)
# for examples

# Disable POSIX mode on macOS /bin/bash (3.2) so function names with '-' or '::'
# and process substitution '< <(...)' are always permitted, and scrub Kitty's
# --posix / ENV injection variables so child shells and tmux panes never inherit them.
unset POSIXLY_CORRECT POSIX_PEDANTIC ENV KITTY_BASH_INJECT
set +o posix 2>/dev/null || true
if [[ -n "${TMUX:-}" ]] && command -v tmux &>/dev/null; then
  tmux set-environment -gu POSIXLY_CORRECT 2>/dev/null || true
  tmux set-environment -gu POSIX_PEDANTIC 2>/dev/null || true
  tmux set-environment -gu ENV 2>/dev/null || true
  tmux set-environment -gu KITTY_BASH_INJECT 2>/dev/null || true
  tmux set-environment -gu PROMPT_COMMAND 2>/dev/null || true
fi
# PROMPT_COMMAND names shell functions, which child processes never inherit, so
# it must never be exported. An exported copy (e.g. captured in the tmux server's
# global environment when a Terminal.app login shell started tmux) makes every
# new pane run /etc/bashrc_Apple_Terminal's update_terminal_cwd and
# shell_session_history_check hooks without their definitions:
#   -bash: update_terminal_cwd: command not found
# Un-export it and drop inherited Apple Terminal hooks not defined in this shell.
export -n PROMPT_COMMAND 2>/dev/null || true
for _pc_hook in update_terminal_cwd shell_session_history_check; do
  if ! declare -F "${_pc_hook}" &>/dev/null; then
    PROMPT_COMMAND="${PROMPT_COMMAND//${_pc_hook}; /}"
    PROMPT_COMMAND="${PROMPT_COMMAND//${_pc_hook};/}"
    PROMPT_COMMAND="${PROMPT_COMMAND//${_pc_hook}/}"
  fi
done
unset _pc_hook
# If /etc/profile -> /etc/bashrc ran under --posix before ~/.bashrc turned off
# POSIX mode, /etc/bash.bashrc.d/skippy.sh failed to define skippy::init; reload
# it cleanly now that POSIX mode is disabled.
if [[ "$-" == *i* ]] && [[ -r /etc/bash.bashrc.d/skippy.sh ]] && ! declare -F skippy::init &>/dev/null; then
  source /etc/bash.bashrc.d/skippy.sh 2>/dev/null || true
fi

[[ -z "${DEBUG_BASHRC:-}" ]] && export DEBUG_BASHRC=
[[ -z "${DEBUG:-}" ]] && export DEBUG=
[[ -z "${EMACS_TTY_SERVER:-}" ]] && export EMACS_TTY_SERVER="tty-server"
export EMACS_SOCKET_NAME="${EMACS_TTY_SERVER}"
# Ensure gMac Mule (/usr/local/bin, /usr/local/go/bin, Kitty.app, Emacs.app) and optional Homebrew binaries are on PATH
for _macos_dir in /opt/homebrew/bin /opt/homebrew/sbin /usr/local/bin /usr/local/go/bin /Applications/kitty.app/Contents/MacOS /Applications/Emacs.app/Contents/MacOS/bin /Applications/Emacs.app/Contents/MacOS "${HOME}/.fzf/bin"; do
  if [[ -d "${_macos_dir}" && ":${PATH}:" != *":${_macos_dir}:"* ]]; then
    export PATH="${_macos_dir}:${PATH}"
  fi
done
unset _macos_dir
[[ -f "${HOME}/lib/os_compat.sh" ]] && source "${HOME}/lib/os_compat.sh"
# enable 24-bit colors
export COLORTERM=truecolor
# If not running interactively, don't do anything
case $- in
  *i*) ;;
    *) return;;
esac

function log_debug() {
  [[ -n "${DEBUG_BASHRC:-}" ]] && echo "$(date +%H:%M:%S) $1"
}

function tmux_attach_or_create_initial_session() {
  log_debug "tmux binary: $(type -p tmux)"
  local _tmux=tmux
  type tmx2 &>/dev/null && _tmux=tmx2

  "${_tmux}" set-environment -gu POSIXLY_CORRECT 2>/dev/null || true
  "${_tmux}" set-environment -gu POSIX_PEDANTIC 2>/dev/null || true
  "${_tmux}" set-environment -gu ENV 2>/dev/null || true
  "${_tmux}" set-environment -gu KITTY_BASH_INJECT 2>/dev/null || true
  "${_tmux}" set-environment -gu PROMPT_COMMAND 2>/dev/null || true

  if [ -z "${TMUX_INIT_SESSION:-}" ]; then
    log_debug "tmux init: attaching to default session"
    "${_tmux}" new-session -s "default" >&/dev/null \
    || "${_tmux}" attach-session -d -t "default"
  else
    log_debug "tmux init: attaching to ${TMUX_INIT_SESSION}"
    "${_tmux}" new-session -s "${TMUX_INIT_SESSION}" >&/dev/null \
    || "${_tmux}" attach-session -d -t "${TMUX_INIT_SESSION}"
  fi
}

# don't put duplicate lines or lines starting with space in the history.
# See bash(1) for more options
export HISTCONTROL=ignoredups:erasedups

# append to the history file, don't overwrite it
shopt -s histappend

# check the window size after each command and, if necessary,
# update the values of LINES and COLUMNS.
shopt -s checkwinsize

# for setting history length see HISTSIZE and HISTFILESIZE in bash(1)
export HISTSIZE=100000
export HISTFILESIZE=200000
# history -a: append this session's new history elements to the history file
# history -c: clear this session's history list
# history -r: read the history file's entries and make them the current history list
# (Not exported: PROMPT_COMMAND must stay local to this shell; see top of file.)
PROMPT_COMMAND="${PROMPT_COMMAND:+$PROMPT_COMMAND$'\n'}"

# If set, the pattern "**" used in a pathname expansion context will
# match all files and zero or more directories and subdirectories.
#shopt -s globstar

# make less more friendly for non-text input files, see lesspipe(1)
[ -x /usr/bin/lesspipe ] && eval "$(SHELL=/bin/sh lesspipe)"

# set variable identifying the chroot you work in (used in the prompt below)
if [ -z "${debian_chroot:-}" ] && [ -r /etc/debian_chroot ]; then
  debian_chroot=$(cat /etc/debian_chroot)
fi

log_debug "Loading bash-preexec"
# Because bash-preexec relies on low-level traps (DEBUG and PROMPT_COMMAND) to
# monitor command execution, make sure it is initialized before ble.sh takes
# over your line editor, allowing both tools to hook into the shell's event loop
# without interfering with your prompt rendering.
if [[ -f /usr/share/bash-preexec/bash_preexec.sh ]]; then
    source /usr/share/bash-preexec/bash_preexec.sh
elif [[ -f ~/.bash-preexec/bash_preexec.sh ]]; then
    source ~/.bash-preexec/bash_preexec.sh
fi
log_debug "Loaded bash-preexec"

# This runs right before your prompt appears
precmd() {
  return 0
}

# The preexec function runs automatically just after you hit Enter, capturing
# the exact command-line string you typed right before the shell executes it.
# It passes the command string as an argument ($1).
preexec() {
  return 0
}

log_debug "Loading bash_completion"
# enable programmable completion features (you don't need to enable
# this, if it's already enabled in /etc/bash.bashrc and /etc/profile
# sources /etc/bash.bashrc).
# This MUST be sourced BEFORE fzf completions.
if ! shopt -oq posix; then
  if [ -f /usr/share/bash-completion/bash_completion ]; then
    . /usr/share/bash-completion/bash_completion
  elif [ -f /etc/bash_completion ]; then
    . /etc/bash_completion
  fi
fi
log_debug "Loaded bash_completion"

# Alias definitions.
# You may want to put all your additions into a separate file like
# ~/.bash_aliases, instead of adding them here directly.
# See /usr/share/doc/bash-doc/examples in the bash-doc package.

log_debug "Loading .bash* sources"
unset POSIXLY_CORRECT
set +o posix 2>/dev/null || true
if [ -s "${HOME}/.bash_aliases" ]; then
  . "${HOME}/.bash_aliases"
fi
if [ -s "${HOME}/.bash_functions" ]; then
  . "${HOME}/.bash_functions"
fi
log_debug "Loaded .bash* sources"

log_debug "Loading .google* sources"
if [ -s "${HOME}/.googlerc.d/.googlerc" ]; then
  . "${HOME}/.googlerc.d/.googlerc"
fi
log_debug "Loaded .google* sources"

# set a fancy prompt (non-color, unless we know we "want" color)
case "${TERM:-}" in
  xterm-color) color_prompt=yes;;
  wezterm) color_prompt=yes;;
  xterm-kitty) color_prompt=yes;;
  xterm-256color) color_prompt=yes;;
esac

# uncomment for a colored prompt, if the terminal has the capability; turned
# off by default to not distract the user: the focus in a terminal window
# should be on the output of commands, not on the prompt
#force_color_prompt=yes

if [ -n "${force_color_prompt:-}" ]; then
  if [ -x /usr/bin/tput ] && tput setaf 1 >&/dev/null; then
    # We have color support; assume it's compliant with Ecma-48
    # (ISO/IEC-6429). (Lack of such support is extremely rare, and such
    # a case would tend to support setf rather than setaf.)
    color_prompt=yes
  else
    color_prompt=
  fi
fi

# custom: It is 2017, colored prompt is ALWAYS available
color_prompt=yes
# Use MTV time.
export TZ="US/Pacific"
log_debug "Setting PS1 (prompt)"
g4_functions_exist=$(type g4-client-name >&/dev/null && echo "yes")
if [ "${g4_functions_exist:-}" == "yes" ] && [[ -z "${DISABLE_G4_PS1:-}" ]]; then
  # NOTE: This requires 256 color support.
  PS1_SUFFIX='$(g4-client-ps1) \[\033[0m\[\033[38;5;237m\D{%H:%M:%S}\[\033[0;0m\n\$ '
  WORKDIR='$(g4-workdir-ps1)'
else
  PS1_SUFFIX=' \[\033[38;5;237m\D{%H:%M:%S}\[\033[0;0m\n\$ '
  WORKDIR='\w'
fi

if [[ -z "${PS1_HOST:-}" ]]; then
  export PS1_HOST="$(hostname)"
  PS1_HOST=${PS1_HOST/.mtv.*/}
fi

if [[ "${color_prompt:-}" == "yes" ]]; then
  log_debug "Using color_prompt PS1"
  PS1="\[\033[00;1m[Exit: \[\033[1;31m\]\${PIPESTATUS[@]/#0/\[\033[0;1m\]\[\033[1;32m\]0\[\033[1;31m\]}\[\033[0;1m\]] "
else
  log_debug "Using non-color prompt PS1"
  PS1="[Exit: \${PIPESTATUS[@]/#0/0}] "
fi

if [ "${color_prompt:-}" = "yes" ]; then
  PS1="${PS1}"'${debian_chroot:+($debian_chroot)}\[\033[01;32m\]@${PS1_HOST}\[\033[00m\]:\[\033[01;34m\]'${WORKDIR}'\[\033[00;1m\]'${PS1_SUFFIX}
else
  PS1="${PS1}"'${debian_chroot:+($debian_chroot)}@${PS1_HOST}:\w'${PS1_SUFFIX}
fi

unset color_prompt force_color_prompt

# If this is an xterm set the title to user@host:dir
case "${TERM:-}" in
  xterm-kitty)
    # noop
  ;;
  xterm*|rxvt*)
    PS1="\[\e]0;${debian_chroot:+($debian_chroot)}@${PS1_HOST}: \w\a\]${PS1}"
  ;;
*)
  ;;
esac
log_debug "Done setting PS1 (prompt)"

# enable color support of ls and also add handy aliases
if [ -x /usr/bin/dircolors ]; then
  test -r ~/.dircolors && eval "$(dircolors -b ~/.dircolors)" || eval "$(dircolors -b)"
  alias ls='ls --color=auto'
  #alias dir='dir --color=auto'
  #alias vdir='vdir --color=auto'

  alias grep='grep --color=auto'
  alias fgrep='fgrep --color=auto'
  alias egrep='egrep --color=auto'
fi

# some more ls aliases
alias ll='ls -alF'
alias la='ls -A'
alias l='ls -CF'

# Add an "alert" alias for long running commands.  Use like so:
#   sleep 10; alert
# alias alert='notify-send --urgency=low -i "$([ ${?} = 0 ] && echo terminal || echo error)" "$(history|tail -n1|sed -e '\''s/^\s*[0-9]\+\s*//;s/[;&|]\s*alert$//'\'')"'

# Path additions

if [ -d "/usr/local/bin" ]; then
  case ":${PATH}:" in
    *":/usr/local/bin:"*) ;;
    *) export PATH="/usr/local/bin:${PATH}" ;;
  esac
fi

# Homebrew: macOS only
if [[ "${OSTYPE}" == darwin* && -d "${HOME}/homebrew" ]]; then
  export PATH="${HOME}/homebrew/bin:${HOME}/homebrew/sbin:${PATH}"
fi
  
if [[ "${OSTYPE}" == darwin* && -d "/opt/homebrew" ]]; then
  export PATH="/opt/homebrew/bin:/opt/homebrew/sbin:${PATH}"
fi
  
if [ -d "${HOME}/bin" ]; then
  export PATH="${PATH}:${HOME}/bin"
fi

if [ -d "${HOME}/.cargo/bin" ]; then
    export PATH="${PATH}:${HOME}/.cargo/bin"
fi

if [ -d "${HOME}/.local/bin" ]; then
  export PATH="${PATH}:${HOME}/.local/bin"
fi

if [ -d "${HOME}/.cargo/bin" ]; then
  export PATH="${PATH}:${HOME}/.cargo/bin"
fi

export PAGER="less -R"
if command -v batcat &>/dev/null; then
  export MANROFFOPT="-c"
  export MANPAGER="sh -c 'col -bx | batcat -l man -p'"
elif command -v bat &>/dev/null; then
  export MANROFFOPT="-c"
  export MANPAGER="sh -c 'col -bx | bat -l man -p'"
fi

# Add RVM to PATH for scripting
# custom environment variables
# export J2D_PIXMAPS="shared"
export NVM_DIR="${HOME}/.nvm"
export CHECK_PACKAGES_CONFIG="${HOME}/.launchpad-helper"
export NODE_VERSION="lts"
export BIN_UTILS_PASS_PHRASE_FILE="${HOME}/.bin-utils-pass-phrase"
export SUBLIME_PROJECTS_FOLDER="${HOME}/sublime_projects"

if [[ "$(uname -s)" =~ ^(Linux|Darwin)$ ]]; then
  if [[ "${TERM:-}" =~ "eterm" ]]; then
    export EDITOR="emacs-client"
    export GIT_EDITOR="${EDITOR}"
  else
    export EDITOR="emacs-client"
    export GIT_EDITOR="${EDITOR}"
  fi
  # if the terminal has not been initialized yet
  if [ -z "${TERMINAL_SESSION_INITIALIZED:-}" ]; then
    # This is slow, so we do not want to do it for every TMUX pane
    DO_NOT_ADD_KEYS_TO_AGENT=1
    log_debug "Loading SSH session"
    source "${HOME}/lib/ssh-persist-session.sh"
    log_debug "Loaded SSH session"
    export TERMINAL_SESSION_INITIALIZED="true"
  fi

  # if we are not within tmux and not within an emacs ansi-term
  # start or join a tmux session
  if [ "${TMUX:-}" == "" ] && [[ ! "${TERM:-}" =~ "eterm" ]] ; then
    # this will run once per non-eterm terminal opened
    tmux_attach_or_create_initial_session
  fi

  # this will run for every terminal opened and tmux pane
  if type verify-packages &>/dev/null; then
    log_debug "Verifying packages with cache"
    verify-packages --use-cache
    log_debug "Verified packages with cache"
  fi
fi

if declare -F os::ensure_emacs_daemon &>/dev/null; then
  if ! os::emacs_daemon_running "${EMACS_TTY_SERVER}"; then
    log_debug "No emacs daemon running. Starting one."
    os::ensure_emacs_daemon "${EMACS_TTY_SERVER}" || true
  else
    log_debug "Emacs daemon already running, not starting another one."
  fi
elif ! pgrep -if "emacs.*--(bg-|fg-)?daemon=${EMACS_TTY_SERVER}" &>/dev/null; then
  log_debug "No emacs daemon running. Starting one."
  _emacs_bin="$(type -P emacs 2>/dev/null || echo /usr/local/bin/emacs)"
  [[ ! -x "${_emacs_bin}" && -x /Applications/Emacs.app/Contents/MacOS/Emacs ]] && _emacs_bin="/Applications/Emacs.app/Contents/MacOS/Emacs"
  [[ ! -x "${_emacs_bin}" && -x /usr/bin/emacs ]] && _emacs_bin="/usr/bin/emacs"
  if [[ -x "${_emacs_bin}" ]]; then
    (nohup "${_emacs_bin}" --daemon="${EMACS_TTY_SERVER}" &> "/tmp/emacs-${EMACS_TTY_SERVER}-server.log") & disown
  fi
  unset _emacs_bin
else
  log_debug "Emacs daemon already running, not starting another one."
fi

# This loads nvm. The upstream installer puts it in ${NVM_DIR}; Homebrew keeps
# it under its own prefix (its nvm.sh then creates ${NVM_DIR} and links nvm.sh
# and nvm-exec into it).
log_debug "Loading NVM"
for _nvm_sh in "${NVM_DIR}/nvm.sh" /opt/homebrew/opt/nvm/nvm.sh "${HOME}/homebrew/opt/nvm/nvm.sh"; do
  if [ -s "${_nvm_sh}" ]; then
    . "${_nvm_sh}"
    break
  fi
done
unset _nvm_sh
# This loads nvm bash_completion
log_debug "Loading NVM bash completion"
for _nvm_completion in "${NVM_DIR}/bash_completion" /opt/homebrew/opt/nvm/etc/bash_completion.d/nvm "${HOME}/homebrew/opt/nvm/etc/bash_completion.d/nvm"; do
  if [ -s "${_nvm_completion}" ]; then
    . "${_nvm_completion}"
    break
  fi
done
unset _nvm_completion
log_debug "Loaded NVM"

# Load RVM into a shell session *as a function*
log_debug "Loading RVM"
[ -s "${HOME}/.rvm/scripts/rvm" ] && . "${HOME}/.rvm/scripts/rvm"
log_debug "Loaded RVM"

if [ -d "${HOME}/.rvm/bin" ]; then
  export PATH="${PATH}:${HOME}/.rvm/bin" # Add RVM to PATH for scripting
fi

# This sets up the default node version and loads it
log_debug "Loading node.js"
node-check-use --silent
log_debug "Loaded node.js"

# Reads the pending log buffer
log-buffer --read
export http_proxy=''
export https_proxy=''
export ftp_proxy=''
export socks_proxy=''

[ -s "${HOME}/.bat.conf" ] && export BAT_CONFIG_PATH="${HOME}/.bat.conf"

[ -s "${HOME}/.cargo/env" ] && . "${HOME}/.cargo/env"

if [ -s "${HOME}/.gemini.key" ]; then
  GEMINI_API_KEY="$(cat "${HOME}/.gemini.key")"
  export GEMINI_API_KEY
fi

export GEMINI_SEARCH_TOOL="rg"
# Or if the tool requires specific flags for readable output:
export GEMINI_RG_FLAGS="--column --line-number --no-heading --color=never --smart-case"

BLE_FIRST_LOAD=
if [[ ${BLE_VERSION:-} ]]; then
  log_debug "START: Attach ble.sh."
  if type ble-attach &>/dev/null; then
    ble-attach
  fi
  log_debug "END: Attach ble.sh."
else
  BLE_FIRST_LOAD=1
  log_debug "START: Load ble.sh."
  if [[ -f "${HOME}/.local/share/blesh/ble.sh" ]]; then
    source -- "${HOME}/.local/share/blesh/ble.sh"
  elif [[ -f "/usr/share/blesh/ble.sh" ]]; then
    source -- "/usr/share/blesh/ble.sh"
  fi
  log_debug "END: Load ble.sh."
fi


if [[ ${BLE_FIRST_LOAD:-} ]]; then
  log_debug "START: Load carapace."
  ## IMPORTANT: Carapace must be loaded AFTER ble.sh (or ble-attach)
  if type carapace &>/dev/null; then
    # 1. Enable bridges so carapace can steal completions from other tools
    export CARAPACE_BRIDGES='zsh,fish,inshellisense'
    # 2. Initialize the carapace engine for bash
    eval "$(carapace _carapace)"
  fi
  log_debug "END: Load carapace."

  # These MUST be added after carapace.
  log_debug "START: Load fzf keybindings and completions."
  unset POSIXLY_CORRECT
  set +o posix 2>/dev/null || true
  [ -s "${HOME}/.fzf.bash" ] && . "${HOME}/.fzf.bash"
  log_debug "END: Load fzf keybindings and completions."
fi

# Machine-local overrides (~/.bashrc.local; only a commented template is
# committed). Sourced late so its settings win.
if [[ -r "${HOME}/.bashrc.local" ]]; then
  source "${HOME}/.bashrc.local"
fi

# Re-apply ble.sh color scheme if ~/.bashrc.local configured BLESH_COLOR_SCHEME
# after ble.sh sourced ~/.blerc.
if [[ -n "${BLE_VERSION:-}" ]] && declare -F blesh_apply_color_scheme &>/dev/null; then
  blesh_apply_color_scheme
fi

unset POSIXLY_CORRECT
set +o posix 2>/dev/null || true

# Managed via ~/.local/bin (already on PATH); suppress duplicate alias gcert7= injection.

#+begin_src sh [ -n "$EAT_SHELL_INTEGRATION_DIR" ] && \ source "$EAT_SHELL_INTEGRATION_DIR/bash"
#+end_src sh
