# ~/.profile: executed by the command interpreter for login shells.
# This file is not read by bash(1), if ~/.bash_profile or ~/.bash_login
# exists.
# see /usr/share/doc/bash/examples/startup-files for examples.
# the files are located in the bash-doc package.

# Ensure POSIX mode and Kitty's --posix / ENV injection are cleared immediately.
unset POSIXLY_CORRECT POSIX_PEDANTIC ENV KITTY_BASH_INJECT
if [ -n "${BASH_VERSION:-}" ]; then
  set +o posix 2>/dev/null || true
fi

# the default umask is set in /etc/profile; for setting the umask
# for ssh logins, install and configure the libpam-umask package.
#umask 022

# if running bash
if [ -n "${BASH_VERSION}" ]; then
  # include .bashrc if it exists
  if [ -f "${HOME}/.bashrc" ]; then
    . "${HOME}/.bashrc"
  fi
else
  # As a general thing, try not to put anything here and always use
  # BASH to execute your scripts, unless you want them to be -fast-
  # and not load all the .bashrc file
  # This is mainly useful for scripts that are not run from the
  # command line, and therefore don't need to execute .bashrc

  # Instructions required even when not in bash shell
  if [ -d "/usr/local/bin" ]; then
    case ":${PATH}:" in
      *":/usr/local/bin:"*) ;;
      *) export PATH="/usr/local/bin:${PATH}" ;;
    esac
  fi

  # Homebrew: macOS only (POSIX tests, since non-bash shells such as dash run this)
  if [ "$(uname -s)" = Darwin ] && [ -d "${HOME}/homebrew" ]; then
    export PATH="${HOME}/homebrew/bin:${HOME}/homebrew/sbin:${PATH}"
  fi
  
  if [ "$(uname -s)" = Darwin ] && [ -d "/opt/homebrew" ]; then
    export PATH="/opt/homebrew/bin:/opt/homebrew/sbin:${PATH}"
  fi

  if [ -d "${HOME}/bin" ]; then
    export PATH="${PATH}:${HOME}/bin"
  fi

  if [ -d "${HOME}/.local/bin" ]; then
    export PATH="${PATH}:${HOME}/.local/bin"
  fi

  if [ -d "${HOME}/.cargo/bin" ]; then
    export PATH="${PATH}:${HOME}/.cargo/bin"
  fi

  if [ -d "${HOME}/.rvm/bin" ]; then
    export PATH="${PATH}:${HOME}/.rvm/bin" # Add RVM to PATH for scripting
  fi

  # NOTE: I am uncertain if NVM can be run like this in a non-interactive
  # shell session.
  [ -s "${NVM_DIR}/nvm.sh" ] && . "${NVM_DIR}/nvm.sh"
  [ -s "${HOME}/.rvm/scripts/rvm" ] && . "${HOME}/.rvm/scripts/rvm"
  export PATH="${PATH}:${HOME}/.rvm/bin" # Add RVM to PATH for scripting
fi

[ -s "${HOME}/.cargo/env" ] && . "${HOME}/.cargo/env"

# Machine-local overrides (~/.profile.local; POSIX sh; only a commented template
# is committed).
if [ -r "${HOME}/.profile.local" ]; then
  . "${HOME}/.profile.local"
fi

# Finish with a successful command: the prompt's [Exit: ...] shows PIPESTATUS,
# which at the first prompt still holds the last startup test above (1 when
# ~/.cargo/env is absent).
true
