# ~/.bashrc: executed by bash(1) for non-login shells.
# see /usr/share/doc/bash/examples/startup-files (in the package bash-doc)
# for examples

export EMACS_TTY_SERVER="tty-server"
export EMACS_SOCKET_NAME="${EMACS_TTY_SERVER}"
# enable 24-bit colors
export COLORTERM=truecolor
# PROMPT_COMMAND names shell functions, which child processes never inherit, so
# it must never be exported.
export -n PROMPT_COMMAND 2>/dev/null || true
if [[ -n "${TMUX:-}" ]] && command -v tmux &>/dev/null; then
  tmux set-environment -gu PROMPT_COMMAND 2>/dev/null || true
fi
# If not running interactively, don't do anything
case $- in
    *i*) ;;
      *) return;;
esac

# Only tweak the keymap of a *local* Linux X session. Never do it over SSH X11
# forwarding or on macOS: there DISPLAY is XQuartz, which advertises placeholder
# XKB names ("base"/"empty"/"empty"), so setxkbmap would replace its keymap with
# an empty one and kill keyboard input in every X11 window.
if [[ "${DISPLAY}" && -z "${SSH_CONNECTION}" && "${OSTYPE}" != darwin* ]]; then
    if type setxkbmap &>/dev/null; then
        setxkbmap -option terminate:ctrl_alt_bksp
    fi
fi

DEFAULT_TMUX_SESSION="default"
[[ -z "${TMUX_INIT_SESSION}" ]] && TMUX_INIT_SESSION="${DEFAULT_TMUX_SESSION}"

function log_debug() {
  [[ ! -z "${DEBUG_BASHRC}" ]] && echo "$(date +%H:%M:%S) $1"
}

function tmux_attach_session() {
  log_debug "tmux init: attaching to <${TMUX_INIT_SESSION}>"
  tmux new-session -s "${TMUX_INIT_SESSION}" >&/dev/null \
    || tmux attach-session -t "${TMUX_INIT_SESSION}"
}

function is_first_time_starting_tmux() {
  tmux has-session -t "${DEFAULT_TMUX_SESSION}"
}

function initialize_environment() {
  # Put commands that should execute once per shell session
  # normally there is one tmux session per each system restart

  # WINE settings
  # set to use wine simulating Windows 64-bit by default
  [[ -f "${HOME}/bin/wine-use-win64" ]] && source "${HOME}/bin/wine-use-win64"
  # uncomment to use wine simulating Windows 32-bit
  # source "${HOME}/bin/wine-use-win32"

  # SSH agent environment, only load it whenever we start
  # the environment for the first time
  [[ -f "${HOME}/.bash_ssh" ]] && source "${HOME}/.bash_ssh"
}

[[ -f "${HOME}/bin/functions" ]] && source "${HOME}/bin/functions"
[[ -f "${HOME}/bin/reinstall_modules" ]] && source "${HOME}/bin/reinstall_modules"
[[ -f "${HOME}/lib/git-prompt.sh" ]] && source "${HOME}/lib/git-prompt.sh"

# don't put duplicate lines or lines starting with space in the history.
# See bash(1) for more options
export HISTCONTROL=ignoreboth:erasedups

# append to the history file, don't overwrite it
shopt -s histappend

# check the window size after each command and, if necessary,
# update the values of LINES and COLUMNS.
shopt -s checkwinsize

export TERM="xterm-256color"
# for setting history length see HISTSIZE and HISTFILESIZE in bash(1)
export HISTSIZE=100000
export HISTFILESIZE=200000
# history -a: append this session's new history elements to the history file
# history -c: clear this session's history list
# history -r: read the history file's entries and make them the current history list
# (Not exported: PROMPT_COMMAND must stay local to this shell; see top of file.)
PROMPT_COMMAND="${PROMPT_COMMAND:+$PROMPT_COMMAND$'\n'}history -a"

# If set, the pattern "**" used in a pathname expansion context will
# match all files and zero or more directories and subdirectories.
# shopt -s globstar

# make less more friendly for non-text input files, see lesspipe(1)
[[ -x /usr/bin/lesspipe ]] && eval "$(SHELL=/bin/sh lesspipe)"

# set variable identifying the chroot you work in (used in the prompt below)
if [[ -z "${debian_chroot:-}" ]] && [[ -r /etc/debian_chroot ]]; then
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
if ! shopt -oq posix; then
  if [ -f /usr/share/bash-completion/bash_completion ]; then
    source /usr/share/bash-completion/bash_completion
  elif [ -f /etc/bash_completion ]; then
    source /etc/bash_completion
  fi
fi

log_debug "Loaded bash_completion"


# Alias definitions.
# You may want to put all your additions into a separate file like
# ~/.bash_aliases, instead of adding them here directly.
# See /usr/share/doc/bash-doc/examples in the bash-doc package.

log_debug "Loading .bash* sources"
if [ -f "${HOME}/.bash_aliases" ]; then
  source "${HOME}/.bash_aliases"
fi

if [ -f "${HOME}/.bash_functions" ]; then
  source "${HOME}/.bash_functions"
fi
log_debug "Loaded .bash* sources"

# set a fancy prompt (non-color, unless we know we "want" color)
case "${TERM}" in
  xterm-color) color_prompt=yes;;
  xterm-256color) color_prompt=yes;;
esac

# uncomment for a colored prompt, if the terminal has the capability; turned
# off by default to not distract the user: the focus in a terminal window
# should be on the output of commands, not on the prompt
force_color_prompt=yes

if [[ -n "${force_color_prompt}" ]]; then
  if [[ -x /usr/bin/tput ]] && tput setaf 1 >&/dev/null; then
    # We have color support; assume it's compliant with Ecma-48
    # (ISO/IEC-6429). (Lack of such support is extremely rare, and such
    # a case would tend to support setf rather than setaf.)
    color_prompt=yes
  else
    color_prompt=
  fi
fi

# Remove username from prompt but shortened hostname,
# in order to avoid confusion when SSHing
short_hostname=$(echo "${HOSTNAME}" | grep -E '^.{0,20}' | head -1)
if [[ "${color_prompt}" = "yes" ]]; then
  log_debug "Using color_prompt PS1"
  PS1="[Exit: \[\033[1;31m\]\${PIPESTATUS[@]/#0/\[\033[0m\]\[\033[1;32m\]0\[\033[1;31m\]}\[\033[0m\]] "
else
  log_debug "Using non-color prompt PS1"
  PS1="[Exit: \${PIPESTATUS[@]/#0/0}] "
fi

# Remove username from prompt but shortened hostname,
# in order to avoid confusion when SSHing
short_hostname=$(echo "${HOSTNAME}" | grep -oE '^[a-Z]{5}')
if [[ "${color_prompt}" = yes ]]; then
  log_debug "Using color_prompt PS1"
  PS1="${PS1}"'${debian_chroot:+($debian_chroot)}\[\033[01;32m\]@'"${short_hostname}"'\[\033[00m\]:\[\033[01;34m\]\w\[\033[00m\]'
else
  log_debug "Using non-color prompt PS1"
  PS1="${PS1}"'${debian_chroot:+($debian_chroot)}@'"${short_hostname}"':\w'
fi

export PS1="${PS1}"'$(__git_ps1)\n'
export PS1="${PS1}"'\$ '

unset color_prompt force_color_prompt

# enable color support of ls and also add handy aliases
if [[ -x /usr/bin/dircolors ]]; then
  test -r "${HOME}/.dircolors" && eval "$(dircolors -b ~/.dircolors)"\
      || eval "$(dircolors -b)"
  alias ls='ls --color=auto'
  # alias dir='dir --color=auto'
  # alias vdir='vdir --color=auto'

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
# alias alert='notify-send --urgency=low -i "$([ $? = 0 ] && echo terminal || echo error)" "$(history|tail -n1|sed -e '\''s/^\s*[0-9]\+\s*//;s/[;&|]\s*alert$//'\'')"'

# Path additions

if [ -d "${HOME}/bin" ]; then
  export PATH="${PATH}:${HOME}/bin"
fi

if [ -d "${HOME}/.cargo/bin" ]; then
    export PATH="${PATH}:${HOME}/.cargo/bin"
fi

if [[ -d "${HOME}/.local/bin" && ":${PATH}:" != *":${HOME}/.local/bin:"* ]]; then
  export PATH="${HOME}/.local/bin:${PATH}"
fi

if [ -d "${HOME}/modules/buck/bin" ]; then
  export PATH="${PATH}:${HOME}/modules/buck/bin" # Add buck to the PATH
fi


# enable programmable completion features (you don't need to enable
# this, if it's already enabled in /etc/bash.bashrc and /etc/profile
# sources /etc/bash.bashrc).
if ! shopt -oq posix; then
  if [[ -f /usr/share/bash-completion/bash_completion ]]; then
    source /usr/share/bash-completion/bash_completion
  elif [[ -f /etc/bash_completion ]]; then
    source /etc/bash_completion
  fi
fi

# Add RVM to PATH for scripting
# custom environment variables
# export J2D_PIXMAPS="shared"
export NVM_DIR="${HOME}/.nvm"
export CHECK_PACKAGES_CONFIG="${HOME}/.launchpad-helper"
export BIN_UTILS_PASS_PHRASE_FILE="${HOME}/.bin-utils-pass-phrase"
export SUBLIME_PROJECTS_FOLDER="${HOME}/sublime_projects"

if [[ "$(uname)" =~ "Linux" ]]; then
  export GIT_EDITOR="${HOME}/.local/bin/emacs -nw"
  if ! [[ -x "${HOME}/.local/bin/emacs" ]]; then
      export GIT_EDITOR="/snap/bin/emacs -nw"
  fi
  if ! [[ -x "/snap/bin/emacs" ]]; then
      export GIT_EDITOR="/usr/bin/emacs -nw"
  fi
  export EDITOR="${GIT_EDITOR}"

  if [[ "${TERM}" =~ "eterm" ]]; then
    export GIT_EDITOR="emacsclient"
    export EDITOR="${GIT_EDITOR}"
  fi
  # if we are not in a tmux session
  if [[ -z "${TMUX}" ]] && [[ ! "${TERM}" =~ "eterm" ]] && \
       [[ ! "${TERM_PROGRAM}" = "vscode" ]]; then
    # initialize environment if running for the first time
    is_first_time_starting_tmux && initialize_environment
    # this will make the terminal attach to an existing tmux session or create one
    tmux_attach_session
  else
    export TERM="xterm-256color"
    # A new TMUX pane was created
    __ignore__=1 # only added so BASH does not hate us
    if [[ -e "/usr/share/doc/tmux/examples/bash_completion_tmux.sh" ]]; then
      source "/usr/share/doc/tmux/examples/bash_completion_tmux.sh"
    fi
    # put commands here that should execute with every opened pane
  fi
fi

if ! pgrep -if "emacs.*--(bg-|fg-)?daemon=${EMACS_TTY_SERVER}" &>/dev/null; then
  log_debug "No emacs daemon running. Starting one."
  _emacs_bin=""
  for _cand in "${HOME}/.local/bin/emacs" "/snap/bin/emacs" "$(type -P emacs 2>/dev/null || true)" "/usr/bin/emacs"; do
    if [[ -n "${_cand}" && -x "${_cand}" ]]; then
      _emacs_bin="${_cand}"
      break
    fi
  done
  unset _cand
  if [[ -n "${_emacs_bin}" ]]; then
    if type at &>/dev/null; then
      echo "${_emacs_bin} --daemon=${EMACS_TTY_SERVER}" | at NOW
    else
      (nohup "${_emacs_bin}" --daemon="${EMACS_TTY_SERVER}" &> "/tmp/emacs-${EMACS_TTY_SERVER}-server.log") & disown
    fi
  fi
  unset _emacs_bin
fi

if [[ -z "${MONO_PATH}" ]]; then
  export MONO_PATH="/usr/bin/continuoustests"
else
  export MONO_PATH="${MONO_PATH}:/usr/bin/continuoustests"
fi

# This loads nvm
export NVM_DIR="${HOME}/.nvm"
log_debug "Loading NVM"
[ -s "${NVM_DIR}/nvm.sh" ] && source "${NVM_DIR}/nvm.sh"
# This loads nvm bash_completion
log_debug "Loading NVM bash completion"
[ -s "${NVM_DIR}/bash_completion" ] && source "${NVM_DIR}/bash_completion"
log_debug "Loaded NVM"

# Load RVM into a shell session *as a function*
log_debug "Loading RVM"
[[ -s "${HOME}/.rvm/scripts/rvm" ]] && source "${HOME}/.rvm/scripts/rvm"
log_debug "Loaded RVM"
[[ -d "${HOME}/.rvm/bin" ]] && export PATH="${PATH}:${HOME}/.rvm/bin" # Add RVM to PATH for scripting

# This sets up the default node version and loads it
export NODE_VERSION="lts"
log_debug "Loading node.js"
node-check-use --silent
log_debug "Loaded node.js"

# Reads the pending log buffer
log-buffer --read
export http_proxy=''
export https_proxy=''
export ftp_proxy=''
export socks_proxy=''

[[ -d "${HOME}/modules/fzf/bin" ]] && export PATH="${PATH}:${HOME}/modules/fzf/bin"

[ -s "${HOME}/.cargo/env" ] && source "${HOME}/.cargo/env"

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
  # Enable fzf keybindings for Bash:
  if [[ -f "${HOME}/.fzf.bash" ]]; then
      source "${HOME}/.fzf.bash"
  else
      if [[ -f "${HOME}/modules/fzf/shell/key-bindings.bash" ]]; then
          source "${HOME}/modules/fzf/shell/key-bindings.bash"
      elif [[ -f "/usr/share/doc/fzf/examples/key-bindings.bash" ]]; then
          source "/usr/share/doc/fzf/examples/key-bindings.bash"
      fi
      if [[ -f "${HOME}/modules/fzf/shell/completion.bash" ]]; then
          source "${HOME}/modules/fzf/shell/completion.bash"
      elif [[ -f "/usr/share/doc/fzf/examples/completion.bash" ]]; then
          source "/usr/share/doc/fzf/examples/completion.bash"
      fi
  fi
  log_debug "END: Load fzf keybindings and completions."
fi

# This loads nvm bash_completion
[ -s "${NVM_DIR}/bash_completion" ] && source "${NVM_DIR}/bash_completion"

export BAT_CONFIG_PATH="${HOME}/.bat.conf"
export OPENAI_API_KEY="$(cat "${HOME}/.openaikey")"
export ANTHROPIC_API_KEY="$(cat "${HOME}/.anthropic_api_key")"
export AGY_CLI_AUTO_COMPACT_OVERRIDE='35%'

# Machine-local overrides (~/.bashrc.local; only a commented template is
# committed). Sourced late so its settings win.
if [[ -r "${HOME}/.bashrc.local" ]]; then
  source "${HOME}/.bashrc.local"
fi

# Finish with a successful command so the first prompt's [Exit: ...]
# (PIPESTATUS) does not show the status of the test above.
true
