# shellcheck shell=bash
# ==============================================================================
# Async Tilde & User Completion Cache for ble.sh + bash-completion
# ==============================================================================
# Prevents REPL freezes when typing `~` or `~<prefix>` on machines with large
# NSS user databases (e.g. enterprise Linux `/etc/passwd.cache` with ~760k users).
#
# Why stock completion freezes:
#   1. `ble/complete/source:tilde` runs `builtin compgen -P '~' -u` + `sort -u`
#      synchronously (uninterruptible ~5.4s) without calling `test-limit`, then
#      loops over all 760k entries in pure Bash (>12s freeze).
#   2. `bash-completion`'s `_comp_compgen_tilde` (called by `cd`, `emacs`, etc.)
#      runs `compgen -P '~' -u` synchronously, populating 760k items into
#      `COMPREPLY` (>10s freeze).
#   3. `ble/complete/source:user` calls `compgen -A user` synchronously (~2.6s).
#   4. `_carapace_completer` runs `carapace` synchronously without a timeout or
#      keystroke-cancel check during auto-complete, stalling on huge monorepo
#      directories such as `~/monorepo/third_party/`.
#
# Architecture:
#   - Maintains an LC_ALL=C-sorted username cache at
#     `${BLESH_TILDE_CACHE_FILE}` (`~/.cache/blesh/users.cache`), refreshed
#     asynchronously in the background using lockfile + atomic rename.
#   - On hosts with readable `/etc/passwd.cache` (nsscache), builds directly from
#     `/etc/passwd` + `/etc/passwd.cache` (~400ms background, exact parity with
#     `compgen -u`); falls back to `builtin compgen -u` on macOS/other hosts.
#   - Queries prefixes via `LC_ALL=C look` binary search (~3-8ms across 760k
#     users) with strict candidate caps for auto-complete vs explicit [Tab].
#   - On bare `~` with a huge user DB, returns only local/shell tilde targets
#     (`~`, `~+`, `~-`, `~0..N`, `~$USER`, `/etc/passwd`) in <10ms.
#   - On cold cache: auto-complete never blocks (triggers async refresh + serves
#     local users); explicit [Tab] builds synchronously (still interruptible).
#
# Usage Example:
#   # Inside ~/.blerc:
#   if [[ -r "${HOME}/lib/blesh_tilde_cache.sh" ]]; then
#     source "${HOME}/lib/blesh_tilde_cache.sh"
#     blesh_tilde::install_hooks
#   fi
# ==============================================================================

# Configuration constants (overridable via environment for testing/tuning).
: "${BLESH_TILDE_CACHE_DIR:=${XDG_CACHE_HOME:-${HOME}/.cache}/blesh}"
: "${BLESH_TILDE_CACHE_FILE:=${BLESH_TILDE_CACHE_DIR}/users.cache}"
: "${BLESH_TILDE_CACHE_TTL_SEC:=3600}"
: "${BLESH_TILDE_CACHE_LOCK_STALE_SEC:=120}"
: "${BLESH_TILDE_SMALL_CACHE_BYTES:=102400}"
: "${BLESH_TILDE_AUTO_LIMIT:=200}"
: "${BLESH_TILDE_TAB_LIMIT:=2000}"
: "${BLESH_TILDE_PASSWD_FILE:=/etc/passwd}"
: "${BLESH_TILDE_PASSWD_CACHE_FILE:=/etc/passwd.cache}"

# ------------------------------------------------------------------------------
# blesh_tilde::_file_mtime <path>
#   Prints file mtime as Unix epoch seconds (GNU stat first, BSD stat fallback).
#   Returns 1 if stat fails.
#
# Usage Example:
#   mtime="$(blesh_tilde::_file_mtime "${BLESH_TILDE_CACHE_FILE}")"
# ------------------------------------------------------------------------------
blesh_tilde::_file_mtime() {
  local path="$1"
  local mtime=""
  if mtime="$(command stat -c %Y -- "${path}" 2>/dev/null)" &&
      [[ "${mtime}" =~ ^[0-9]+$ ]]; then
    printf '%s\n' "${mtime}"
    return 0
  fi
  if mtime="$(command stat -f %m -- "${path}" 2>/dev/null)" &&
      [[ "${mtime}" =~ ^[0-9]+$ ]]; then
    printf '%s\n' "${mtime}"
    return 0
  fi
  return 1
}

# ------------------------------------------------------------------------------
# blesh_tilde::_file_size <path>
#   Prints file size in bytes (GNU stat first, BSD stat fallback).
#   Returns 1 if stat fails.
#
# Usage Example:
#   size="$(blesh_tilde::_file_size "${BLESH_TILDE_CACHE_FILE}")"
# ------------------------------------------------------------------------------
blesh_tilde::_file_size() {
  local path="$1"
  local size=""
  if size="$(command stat -c %s -- "${path}" 2>/dev/null)" &&
      [[ "${size}" =~ ^[0-9]+$ ]]; then
    printf '%s\n' "${size}"
    return 0
  fi
  if size="$(command stat -f %z -- "${path}" 2>/dev/null)" &&
      [[ "${size}" =~ ^[0-9]+$ ]]; then
    printf '%s\n' "${size}"
    return 0
  fi
  return 1
}

# ------------------------------------------------------------------------------
# blesh_tilde::cache_is_fresh [cache_file]
#   Returns 0 if cache exists, is non-empty, and is newer than passwd sources
#   (or within BLESH_TILDE_CACHE_TTL_SEC when no passwd.cache file exists).
#
# Usage Example:
#   if ! blesh_tilde::cache_is_fresh; then blesh_tilde::refresh_cache_async; fi
# ------------------------------------------------------------------------------
blesh_tilde::cache_is_fresh() {
  local cache_file="${1:-${BLESH_TILDE_CACHE_FILE}}"
  [[ -s "${cache_file}" ]] || return 1

  if [[ -r "${BLESH_TILDE_PASSWD_FILE}" &&
        "${BLESH_TILDE_PASSWD_FILE}" -nt "${cache_file}" ]]; then
    return 1
  fi

  if [[ -r "${BLESH_TILDE_PASSWD_CACHE_FILE}" ]]; then
    [[ "${BLESH_TILDE_PASSWD_CACHE_FILE}" -nt "${cache_file}" ]] && return 1
    return 0
  fi

  local mtime now
  mtime="$(blesh_tilde::_file_mtime "${cache_file}")" || return 1
  now="$(command date +%s 2>/dev/null)" || return 1
  (( now - mtime < BLESH_TILDE_CACHE_TTL_SEC ))
}

# ------------------------------------------------------------------------------
# blesh_tilde::cache_is_small [cache_file]
#   Returns 0 if cache exists and its byte size is <= BLESH_TILDE_SMALL_CACHE_BYTES
#   (e.g. macOS or standalone Linux hosts with a few dozen/hundred local users).
#
# Usage Example:
#   if blesh_tilde::cache_is_small; then cat "${BLESH_TILDE_CACHE_FILE}"; fi
# ------------------------------------------------------------------------------
blesh_tilde::cache_is_small() {
  local cache_file="${1:-${BLESH_TILDE_CACHE_FILE}}"
  [[ -s "${cache_file}" ]] || return 1
  local size
  size="$(blesh_tilde::_file_size "${cache_file}")" || return 1
  (( size <= BLESH_TILDE_SMALL_CACHE_BYTES ))
}

# ------------------------------------------------------------------------------
# blesh_tilde::build_cache_sync [cache_file] [wait_for_lock]
#   Atomically builds an LC_ALL=C-sorted username cache using a mkdir lock.
#   When `wait_for_lock=1` (explicit [Tab] cold-cache path) and another live
#   worker holds the lock, waits briefly until the cache file is populated or
#   the lock is released. Returns 0 on success, non-zero on failure.
#
# Usage Example:
#   blesh_tilde::build_cache_sync "/tmp/users.cache" 1
# ------------------------------------------------------------------------------
blesh_tilde::build_cache_sync() {
  local cache_file="${1:-${BLESH_TILDE_CACHE_FILE}}"
  local wait_for_lock="${2:-0}"
  local cache_dir="${cache_file%/*}"
  local lock_dir="${cache_dir}/.${cache_file##*/}.lock"

  command mkdir -p -- "${cache_dir}" 2>/dev/null || return 1

  if ! command mkdir -- "${lock_dir}" 2>/dev/null; then
    # Recover from a stale lock left behind by a crashed builder.
    local stale=0 lock_pid="" lock_mtime="" now=""
    if [[ -r "${lock_dir}/pid" ]]; then
      IFS= read -r lock_pid < "${lock_dir}/pid" 2>/dev/null || true
      if [[ "${lock_pid}" =~ ^[0-9]+$ ]] && ! kill -0 "${lock_pid}" 2>/dev/null; then
        stale=1
      fi
    fi
    if (( stale == 0 )); then
      lock_mtime="$(blesh_tilde::_file_mtime "${lock_dir}" 2>/dev/null || true)"
      now="$(command date +%s 2>/dev/null || true)"
      if [[ "${lock_mtime}" =~ ^[0-9]+$ && "${now}" =~ ^[0-9]+$ ]] &&
          (( now - lock_mtime >= BLESH_TILDE_CACHE_LOCK_STALE_SEC )); then
        stale=1
      fi
    fi
    if (( stale == 1 )); then
      command rm -rf -- "${lock_dir}" 2>/dev/null || true
      command mkdir -- "${lock_dir}" 2>/dev/null || return 0
    elif (( wait_for_lock == 1 )); then
      # Another live worker is actively refreshing; wait for completion.
      local waited=0
      while [[ -d "${lock_dir}" ]] && (( waited < 200 )); do
        [[ -s "${cache_file}" ]] && return 0
        if declare -F ble/util/msleep >/dev/null 2>&1; then
          ble/util/msleep 25
        else
          command sleep 0.025 2>/dev/null || command sleep 1
        fi
        waited=$(( waited + 1 ))
      done
      [[ -s "${cache_file}" ]] && return 0
      command mkdir -- "${lock_dir}" 2>/dev/null || return 0
    else
      # Another live worker is actively refreshing the cache.
      return 0
    fi
  fi

  local tmp_file="${cache_file}.tmp.${BASHPID:-$$}"
  printf '%s\n' "${BASHPID:-$$}" >| "${lock_dir}/pid" 2>/dev/null || true

  local rc=0
  if [[ -r "${BLESH_TILDE_PASSWD_CACHE_FILE}" ]]; then
    local -a passwd_sources=()
    [[ -r "${BLESH_TILDE_PASSWD_FILE}" ]] && passwd_sources+=("${BLESH_TILDE_PASSWD_FILE}")
    passwd_sources+=("${BLESH_TILDE_PASSWD_CACHE_FILE}")
    {
      [[ -n "${USER:-}" ]] && printf '%s\n' "${USER}"
      LC_ALL=C command cut -d: -f1 -- "${passwd_sources[@]}" 2>/dev/null
    } | LC_ALL=C command awk 'NF' | LC_ALL=C command sort -u >| "${tmp_file}" || rc=$?
  else
    {
      [[ -n "${USER:-}" ]] && printf '%s\n' "${USER}"
      builtin compgen -u 2>/dev/null
    } | LC_ALL=C command awk 'NF' | LC_ALL=C command sort -u >| "${tmp_file}" || rc=$?
  fi

  if (( rc == 0 )) && [[ -s "${tmp_file}" ]]; then
    command mv -f -- "${tmp_file}" "${cache_file}" 2>/dev/null || rc=$?
  else
    command rm -f -- "${tmp_file}" 2>/dev/null || true
    (( rc == 0 )) && rc=1
  fi

  command rm -rf -- "${lock_dir}" 2>/dev/null || true
  return "${rc}"
}

# ------------------------------------------------------------------------------
# blesh_tilde::refresh_cache_async [cache_file]
#   Spawns a detached background subshell to refresh the username cache without
#   blocking the foreground shell or registering a shell job.
#
# Usage Example:
#   blesh_tilde::refresh_cache_async
# ------------------------------------------------------------------------------
blesh_tilde::refresh_cache_async() {
  local cache_file="${1:-${BLESH_TILDE_CACHE_FILE}}"
  ( blesh_tilde::build_cache_sync "${cache_file}" </dev/null >/dev/null 2>&1 & )
}

# ------------------------------------------------------------------------------
# blesh_tilde::_local_users <pattern> <limit> <prefix> [icase]
#   Prints fast local usernames (`$USER` + `/etc/passwd`) matching <pattern>,
#   prefixed with <prefix>, capped at <limit>. Executes in <5ms.
#
# Usage Example:
#   blesh_tilde::_local_users "ro" 50 "~"
# ------------------------------------------------------------------------------
blesh_tilde::_local_users() {
  local pattern="$1"
  local limit="$2"
  local prefix="$3"
  local icase="${4:-0}"

  {
    [[ -n "${USER:-}" ]] && printf '%s\n' "${USER}"
    if [[ -r "${BLESH_TILDE_PASSWD_FILE}" ]]; then
      LC_ALL=C command cut -d: -f1 -- "${BLESH_TILDE_PASSWD_FILE}" 2>/dev/null
    fi
  } | LC_ALL=C command sort -u | LC_ALL=C command awk \
      -v pat="${pattern}" -v lim="${limit}" -v pref="${prefix}" -v ic="${icase}" '
    BEGIN {
      if (ic) pat = tolower(pat);
      plen = length(pat);
      n = 0;
    }
    NF {
      cand = ic ? tolower($0) : $0;
      if (plen == 0 || substr(cand, 1, plen) == pat) {
        print pref $0;
        if (lim > 0 && ++n >= lim) exit;
      }
    }
  '
}

# ------------------------------------------------------------------------------
# blesh_tilde::_query_cache_file <cache_file> <pattern> <limit> <prefix> <match_mode> [icase]
#   Queries a sorted cache file using `LC_ALL=C look` (binary search, ~3-8ms)
#   for prefix matches, or bounded `grep -F` / `awk` for substring or
#   case-insensitive matches.
#
# Arguments:
#   cache_file : Path to LC_ALL=C-sorted username list.
#   pattern    : Username substring/prefix (without leading `~`).
#   limit      : Maximum number of lines to print (>0).
#   prefix     : String prepended to each match (e.g. `~` or ``).
#   match_mode : `prefix` (default) or `substr`.
#   icase      : `1` for case-insensitive matching, `0` otherwise.
#
# Usage Example:
#   blesh_tilde::_query_cache_file "${BLESH_TILDE_CACHE_FILE}" "alice" 200 "~" prefix 0
# ------------------------------------------------------------------------------
blesh_tilde::_query_cache_file() {
  local cache_file="$1"
  local pattern="$2"
  local limit="$3"
  local prefix="$4"
  local match_mode="${5:-prefix}"
  local icase="${6:-0}"

  [[ -s "${cache_file}" ]] || return 1

  if [[ "${match_mode}" == "substr" ]]; then
    local -a grep_opts=(-F -m "${limit}")
    (( icase )) && grep_opts+=(-i)
    { LC_ALL=C command grep "${grep_opts[@]}" -- "${pattern}" "${cache_file}" 2>/dev/null || true; } |
      LC_ALL=C command awk -v pref="${prefix}" -v lim="${limit}" '
        NF { print pref $0; if (lim > 0 && ++n >= lim) exit }
      '
    return 0
  fi

  if (( icase == 0 )) && command -v look >/dev/null 2>&1; then
    # Binary search on LC_ALL=C sorted cache (~3-8ms across 760k lines).
    # Suppress SIGPIPE status when awk exits early at `lim`.
    { LC_ALL=C command look -- "${pattern}" "${cache_file}" 2>/dev/null || true; } |
      LC_ALL=C command awk -v pref="${prefix}" -v lim="${limit}" '
        NF { print pref $0; if (lim > 0 && ++n >= lim) exit }
      '
    return 0
  fi

  # Fallback when `look` is absent or case-insensitive prefix matching is active.
  LC_ALL=C command awk \
      -v pat="${pattern}" -v lim="${limit}" -v pref="${prefix}" -v ic="${icase}" '
    BEGIN {
      if (ic) pat = tolower(pat);
      plen = length(pat);
      n = 0;
    }
    NF {
      cand = ic ? tolower($0) : $0;
      if (plen == 0 || substr(cand, 1, plen) == pat) {
        print pref $0;
        if (lim > 0 && ++n >= lim) exit;
      }
    }
  ' "${cache_file}" 2>/dev/null
}

# ------------------------------------------------------------------------------
# blesh_tilde::lookup_users <pattern> <limit> <mode> [prefix] [match_mode] [icase]
#   High-level cached username lookup for both auto-complete (`auto`) and
#   explicit tab completion (`tab`).
#
#   - Bare empty pattern on large user DBs returns fast local users only (and
#     kicks off async cache refresh if needed), avoiding huge NSS directory spam.
#   - Non-empty pattern with warm cache queries via binary search (~3-8ms) and
#     asynchronously refreshes stale cache (stale-while-revalidate).
#   - Non-empty pattern with cold cache:
#       * `auto` mode: never blocks; spawns async refresh and falls back to
#         fast local users (<5ms).
#       * `tab` mode: builds cache synchronously (interruptible when under
#         ble.sh `conditional-sync`), then queries it.
#
# Usage Example:
#   blesh_tilde::lookup_users "alice" 200 auto "~"
# ------------------------------------------------------------------------------
blesh_tilde::lookup_users() {
  local pattern="$1"
  local limit="${2:-${BLESH_TILDE_AUTO_LIMIT}}"
  local mode="${3:-auto}"
  local prefix="${4:-}"
  local match_mode="${5:-prefix}"
  local icase="${6:-0}"
  local cache_file="${BLESH_TILDE_CACHE_FILE}"

  if [[ -z "${pattern}" ]]; then
    if ! blesh_tilde::cache_is_fresh "${cache_file}"; then
      blesh_tilde::refresh_cache_async "${cache_file}"
    fi
    if blesh_tilde::cache_is_small "${cache_file}"; then
      blesh_tilde::_query_cache_file "${cache_file}" "" "${limit}" "${prefix}" prefix 0
    else
      blesh_tilde::_local_users "" "${limit}" "${prefix}" 0
    fi
    return 0
  fi

  if [[ -s "${cache_file}" ]]; then
    if ! blesh_tilde::cache_is_fresh "${cache_file}"; then
      blesh_tilde::refresh_cache_async "${cache_file}"
    fi
    blesh_tilde::_query_cache_file "${cache_file}" "${pattern}" "${limit}" "${prefix}" "${match_mode}" "${icase}"
    return 0
  fi

  # Cold cache path: never block while typing (`auto`), allow sync build on [Tab].
  if [[ "${mode}" == "auto" ]]; then
    blesh_tilde::refresh_cache_async "${cache_file}"
    blesh_tilde::_local_users "${pattern}" "${limit}" "${prefix}" "${icase}"
    return 0
  fi

  if declare -F ble/util/conditional-sync >/dev/null 2>&1 &&
      declare -F ble/complete/check-cancel >/dev/null 2>&1 &&
      [[ :${comp_type-}: != *:sync:* ]]; then
    # shellcheck disable=SC2016 # Evaluated by ble/util/conditional-sync in scope.
    ble/util/conditional-sync \
      'blesh_tilde::build_cache_sync "${cache_file}" 1' \
      '! ble/complete/check-cancel' 100 progressive-weight:killall
    local sync_rc=$?
    (( sync_rc == 148 )) && return 148
  else
    blesh_tilde::build_cache_sync "${cache_file}" 1
  fi

  if [[ -s "${cache_file}" ]]; then
    blesh_tilde::_query_cache_file "${cache_file}" "${pattern}" "${limit}" "${prefix}" "${match_mode}" "${icase}"
  else
    blesh_tilde::_local_users "${pattern}" "${limit}" "${prefix}" "${icase}"
  fi
}

# ------------------------------------------------------------------------------
# blesh_tilde::_dirstack_tildes
#   Prints shell-builtin tilde targets (`~`, `~+`, `~-`, `~0..N`).
#
# Usage Example:
#   blesh_tilde::_dirstack_tildes
# ------------------------------------------------------------------------------
blesh_tilde::_dirstack_tildes() {
  printf '%s\n' '~' '~+' '~-'
  local dirstack_max=$(( ${#DIRSTACK[@]} - 1 ))
  if (( dirstack_max >= 0 )); then
    local i
    for (( i = 0; i <= dirstack_max; i++ )); do
      printf '~%d\n' "${i}"
    done
  fi
}

# ------------------------------------------------------------------------------
# blesh_tilde::source_tilde
#   Drop-in fast replacement for `ble/complete/source:tilde`.
#   Respects `:auto:` vs `[Tab]`, skips expensive fuzzy/ambiguous full-corpus
#   scans during typing, enforces `ble/complete/source/test-limit`, and uses
#   the async binary-search username cache.
#
# Usage Example:
#   # Installed automatically via blesh_tilde::install_hooks
#   function ble/complete/source:tilde { blesh_tilde::source_tilde "$@"; }
# ------------------------------------------------------------------------------
blesh_tilde::source_tilde() {
  local rex='^~[^/'\''"$`\!:]*$'
  [[ ${COMPS-} =~ ${rex} ]] || return 1

  local pattern="${COMPS#\~}"
  local mode="tab"
  local limit="${BLESH_TILDE_TAB_LIMIT}"
  if [[ :${comp_type-}: == *:auto:* ]]; then
    mode="auto"
    limit="${BLESH_TILDE_AUTO_LIMIT}"
    if [[ -n "${bleopt_complete_limit_auto-}" &&
          "${bleopt_complete_limit_auto}" =~ ^[0-9]+$ ]] &&
        (( bleopt_complete_limit_auto > 0 && bleopt_complete_limit_auto < limit )); then
      limit="${bleopt_complete_limit_auto}"
    fi
  elif [[ -n "${bleopt_complete_limit-}" &&
          "${bleopt_complete_limit}" =~ ^[0-9]+$ ]] &&
      (( bleopt_complete_limit > 0 && bleopt_complete_limit < limit )); then
    limit="${bleopt_complete_limit}"
  fi

  local icase=0
  [[ :${comp_type-}: == *:i:* ]] && icase=1

  local match_mode="prefix"
  if [[ :${comp_type-}: == *:[maA]:* ]]; then
    # Never run full-corpus ambiguous/subsequence scans while typing.
    [[ "${mode}" == "auto" ]] && return 1
    if [[ :${comp_type-}: == *:m:* && -n "${pattern}" ]]; then
      match_mode="substr"
    else
      # For :a:/:A: subsequence passes on [Tab], only scan small/local sets.
      if ! blesh_tilde::cache_is_small "${BLESH_TILDE_CACHE_FILE}"; then
        local compgen=""
        local -a candidates=()
        # shellcheck disable=SC2016 # Evaluated by ble/util/assign in current scope.
        ble/util/assign compgen '{ blesh_tilde::_dirstack_tildes; blesh_tilde::_local_users "" "${limit}" "~" 0; }'
        [[ -n "${compgen}" ]] || return 1
        # shellcheck disable=SC2016 # Evaluated by ble/util/assign-array in current scope.
        ble/util/assign-array candidates 'LC_ALL=C ble/bin/sort -u <<< "${compgen}"'
        # shellcheck disable=SC2034 # Read dynamically by ble/complete/cand/yield.
        local flag_source_filter=1
        if [[ "${COMPS}" == '~'?* ]]; then
          local filter_type="${comp_filter_type}"
          [[ "${filter_type}" == none ]] && filter_type='head'
          # shellcheck disable=SC2034 # Populated dynamically by filter#init.
          local comp_filter_type comp_filter_pattern
          ble/complete/candidates/filter#init "${filter_type}" "${COMPS}"
          ble/array#filter candidates ble/complete/candidates/filter#test
        fi
        (( ${#candidates[@]} )) || return 1
        ble/complete/source/test-limit "${#candidates[@]}" || return 1
        # shellcheck disable=SC2154 # Dynamic ble.sh completion counter.
        local old_cand_count="${cand_count}"
        ble/complete/cand/yield-filenames tilde "${candidates[@]}"
        local ext=$?
        return "$(( ext ? ext : !(cand_count > old_cand_count) ))"
      fi
      pattern=""
    fi
  fi

  local compgen=""
  local lookup_rc=0
  # shellcheck disable=SC2016 # Evaluated by ble/util/assign in current scope.
  ble/util/assign compgen 'blesh_tilde::lookup_users "${pattern}" "${limit}" "${mode}" "~" "${match_mode}" "${icase}"'
  lookup_rc=$?
  (( lookup_rc == 148 )) && return 148

  local builtins_list=""
  ble/util/assign builtins_list 'blesh_tilde::_dirstack_tildes'
  if [[ -n "${compgen}" ]]; then
    compgen="${builtins_list}"$'\n'"${compgen}"
  else
    compgen="${builtins_list}"
  fi
  [[ -n "${compgen}" ]] || return 1

  local -a candidates=()
  # shellcheck disable=SC2016 # Evaluated by ble/util/assign-array in current scope.
  ble/util/assign-array candidates 'LC_ALL=C ble/bin/sort -u <<< "${compgen}"'

  # shellcheck disable=SC2034 # Read dynamically by ble/complete/cand/yield.
  local flag_source_filter=1
  if [[ "${COMPS}" == '~'?* ]]; then
    local filter_type="${comp_filter_type}"
    [[ "${filter_type}" == none ]] && filter_type='head'
    # shellcheck disable=SC2034 # Populated dynamically by filter#init.
    local comp_filter_type comp_filter_pattern
    ble/complete/candidates/filter#init "${filter_type}" "${COMPS}"
    ble/array#filter candidates ble/complete/candidates/filter#test
  fi
  (( ${#candidates[@]} )) || return 1
  ble/complete/source/test-limit "${#candidates[@]}" || return 1

  # shellcheck disable=SC2154 # Dynamic ble.sh completion counter.
  local old_cand_count="${cand_count}"
  ble/complete/cand/yield-filenames tilde "${candidates[@]}"
  local ext=$?
  return "$(( ext ? ext : !(cand_count > old_cand_count) ))"
}

# ------------------------------------------------------------------------------
# blesh_tilde::source_user
#   Drop-in fast replacement for `ble/complete/source:user` (used for username
#   arguments such as `chown`, `su`, `sudo -u`).
#
# Usage Example:
#   # Installed automatically via blesh_tilde::install_hooks
#   function ble/complete/source:user { blesh_tilde::source_user "$@"; }
# ------------------------------------------------------------------------------
blesh_tilde::source_user() {
  [[ ${comps_flags-} == *v* ]] || return 1
  local COMPS="${COMPS-}" COMPV="${COMPV-}"
  local mode="tab" limit="${BLESH_TILDE_TAB_LIMIT}"
  if [[ :${comp_type-}: == *:auto:* ]]; then
    mode="auto"
    limit="${BLESH_TILDE_AUTO_LIMIT}"
    [[ :${comp_type-}: == *:[maA]:* ]] && return 1
  fi
  local icase=0
  [[ :${comp_type-}: == *:i:* ]] && icase=1

  local match_mode="prefix"
  if [[ :${comp_type-}: == *:m:* && -n "${COMPV}" ]]; then
    match_mode="substr"
  elif [[ :${comp_type-}: == *:[aA]:* ]]; then
    return 1
  fi

  local out=""
  local -a arr=()
  # shellcheck disable=SC2016 # Evaluated by ble/util/assign in current scope.
  ble/util/assign out 'blesh_tilde::lookup_users "${COMPV}" "${limit}" "${mode}" "" "${match_mode}" "${icase}"'
  local rc=$?
  (( rc == 148 )) && return 148
  [[ -n "${out}" ]] || return 1
  # shellcheck disable=SC2016 # Evaluated by ble/util/assign-array in current scope.
  ble/util/assign-array arr 'printf "%s\n" "${out}"'
  ble/complete/source/test-limit "${#arr[@]}" || return 1
  [[ ${#arr[@]} -eq 1 && ${arr[0]} == "${COMPV}" ]] && return 0

  # shellcheck disable=SC2154 # Dynamic ble.sh yield/polling variables.
  local cand "${_ble_complete_yield_varnames[@]/%/=}"
  ble/complete/cand/yield.initialize word
  for cand in "${arr[@]}"; do
    # shellcheck disable=SC2154 # Dynamic ble.sh polling cycle option.
    (( cand_iloop++ % bleopt_complete_polling_cycle == 0 )) &&
      ble/complete/check-cancel && return 148
    ble/complete/cand/yield word "${cand}" ""
  done
}

# ------------------------------------------------------------------------------
# blesh_tilde::bash_completion_tilde
#   Drop-in fast replacement for bash-completion's `_comp_compgen_tilde` (and
#   legacy `_tilde`). Keeps `~` first for bare `~` so auto-complete never
#   flashes a random system account, while [Tab] presents a clean menu.
#
# Usage Example:
#   # Installed automatically via blesh_tilde::install_hooks
#   _comp_compgen_tilde() { blesh_tilde::bash_completion_tilde "$@"; }
# ------------------------------------------------------------------------------
blesh_tilde::bash_completion_tilde() {
  local target="${1:-${cur-}}"
  if [[ "${target}" == \~* && "${target}" != */* ]]; then
    local pattern="${target#\~}"
    local mode="tab" limit="${BLESH_TILDE_TAB_LIMIT}"
    if [[ :${comp_type-}: == *:auto:* ]]; then
      mode="auto"
      limit="${BLESH_TILDE_AUTO_LIMIT}"
    fi
    local icase=0
    [[ :${comp_type-}: == *:i:* ]] && icase=1

    local -a replies=()
    local line=""
    if [[ -z "${pattern}" ]]; then
      replies+=('~' '~+' '~-')
    fi
    while IFS= read -r line; do
      [[ -n "${line}" ]] && replies+=("${line}")
    done < <(blesh_tilde::lookup_users "${pattern}" "${limit}" "${mode}" '~' prefix "${icase}")

    if (( ${#replies[@]} > 0 )); then
      COMPREPLY=("${replies[@]}")
      compopt -o filenames 2>/dev/null || true
      return 0
    fi
  fi
  return 1
}

# ------------------------------------------------------------------------------
# blesh_tilde::carapace_advice
#   `ble/function#advice around` handler for `_carapace_completer`.
#   During auto-complete (`:auto:`), executes `xargs carapace ...` via
#   `ble/util/conditional-sync` bounded by `bleopt_complete_timeout_auto`
#   (default 500ms) and immediately cancellable on user input. Leaves explicit
#   `[Tab]` completion uncapped.
#
# Usage Example:
#   ble/function#advice around _carapace_completer blesh_tilde::carapace_advice
# ------------------------------------------------------------------------------
blesh_tilde::carapace_advice() {
  if [[ :${comp_type-}: == *:auto:* ]]; then
    # Skip redundant ambiguous-match retries (:m:/:a:/:A:) in auto-complete
    # mode: carapace ignores ble.sh's ambiguous filter flags and re-runs the
    # exact same slow directory crawl up to 4x in a row.
    if [[ :${comp_type-}: == *:[maA]:* ]]; then
      COMPREPLY=()
      compopt -o ble/no-default 2>/dev/null || true
      return 0
    fi
    if declare -F ble/util/conditional-sync >/dev/null 2>&1 &&
        declare -F ble/function#push >/dev/null 2>&1; then
      local _blesh_carapace_timeout="${bleopt_complete_timeout_auto:-500}"
      if [[ "${_blesh_carapace_timeout}" =~ ^[0-9]+$ ]] && (( _blesh_carapace_timeout > 250 )); then
        # Reserve ~200ms for _carapace_completer setup + conditional-sync
        # kill teardown so wall-clock auto-complete stays <= complete_timeout_auto.
        _blesh_carapace_timeout=$(( _blesh_carapace_timeout - 200 ))
      fi
      local _blesh_t0="${EPOCHREALTIME:-}"
      # shellcheck disable=SC2016 # Pushed wrapper evaluated on xargs invocation.
      ble/function#push xargs '
        if [[ "${1-}" == carapace ]]; then
          local _blesh_xargs_in=""
          IFS= read -r -d "" _blesh_xargs_in || true
          local -a _blesh_xargs_args=("$@")
          local _blesh_sync_opts="progressive-weight:killall"
          if [[ "${_blesh_carapace_timeout}" =~ ^[0-9]+$ ]] && (( _blesh_carapace_timeout > 0 )); then
            _blesh_sync_opts="${_blesh_sync_opts}:timeout=${_blesh_carapace_timeout}"
          fi
          ble/util/conditional-sync \
            "command xargs \"\${_blesh_xargs_args[@]}\" <<< \"\${_blesh_xargs_in}\"" \
            "! ble/complete/check-cancel" 50 "${_blesh_sync_opts}"
        else
          command xargs "$@"
        fi
      '
      ble/function#advice/do
      local _blesh_carapace_rc=$?
      ble/function#pop xargs
      # If carapace timed out with no replies, suppress ble/default fallback
      # and mark limit reached so ble.sh skips redundant :m:/:a:/:A: retries.
      if (( ${#COMPREPLY[@]} == 0 )) && [[ -n "${_blesh_t0}" && -n "${EPOCHREALTIME:-}" ]]; then
        local _blesh_t1="${EPOCHREALTIME}"
        local _blesh_s0="${_blesh_t0%.*}" _blesh_u0="${_blesh_t0#*.}"
        local _blesh_s1="${_blesh_t1%.*}" _blesh_u1="${_blesh_t1#*.}"
        local _blesh_elapsed_ms=$(( (10#${_blesh_s1} - 10#${_blesh_s0}) * 1000 + (10#${_blesh_u1:0:3} - 10#${_blesh_u0:0:3}) ))
        if (( _blesh_elapsed_ms >= _blesh_carapace_timeout )); then
          compopt -o ble/no-default 2>/dev/null || true
          # shellcheck disable=SC2034 # Checked by source:file auto-limit guard.
          cand_limit_reached=1
        fi
      fi
      return "${_blesh_carapace_rc}"
    fi
  fi
  ble/function#advice/do
}

# ------------------------------------------------------------------------------
# blesh_tilde::_ensure_carapace_advice
#   Idempotently attaches `blesh_tilde::carapace_advice` to `_carapace_completer`
#   whenever `_carapace_completer` is defined (including late evaluation in
#   `~/.bashrc` after `~/.blerc`).
#
# Usage Example:
#   blesh_tilde::_ensure_carapace_advice
# ------------------------------------------------------------------------------
blesh_tilde::_ensure_carapace_advice() {
  if declare -F _carapace_completer >/dev/null 2>&1 &&
      declare -F ble/function#advice >/dev/null 2>&1; then
    local fn_def
    fn_def="$(declare -f _carapace_completer 2>/dev/null || true)"
    if [[ "${fn_def}" != *'ble/function#advice/.proc'* ]] ||
        ! declare -F 'ble/function#advice/around:_carapace_completer' >/dev/null 2>&1; then
      ble/function#advice around _carapace_completer blesh_tilde::carapace_advice
    fi
  fi
}

# ------------------------------------------------------------------------------
# blesh_tilde::_install_ble_core_complete_hooks
#   Installs the ble.sh `core-complete` overrides (`source:tilde`, `source:user`,
#   and late `_carapace_completer` auto-timeout advice).
#
# Usage Example:
#   ble-import core-complete -C 'blesh_tilde::_install_ble_core_complete_hooks'
# ------------------------------------------------------------------------------
blesh_tilde::_install_ble_core_complete_hooks() {
  # shellcheck disable=SC2329 # Invoked dynamically by ble.sh completion engine.
  function ble/complete/source:tilde {
    blesh_tilde::source_tilde "$@"
  }
  # shellcheck disable=SC2329 # Invoked dynamically by ble.sh completion engine.
  function ble/complete/source:user {
    blesh_tilde::source_user "$@"
  }
  if declare -F ble/complete/progcomp/adjust-third-party-completions >/dev/null 2>&1 &&
      declare -F ble/function#advice >/dev/null 2>&1; then
    local adj_def
    adj_def="$(declare -f ble/complete/progcomp/adjust-third-party-completions 2>/dev/null || true)"
    if [[ "${adj_def}" != *'ble/function#advice/.proc'* ]] ||
        ! declare -F 'ble/function#advice/after:ble/complete/progcomp/adjust-third-party-completions' >/dev/null 2>&1; then
      ble/function#advice after ble/complete/progcomp/adjust-third-party-completions \
        'blesh_tilde::_ensure_carapace_advice'
    fi
  fi
  if declare -F ble/complete/source:file >/dev/null 2>&1 &&
      declare -F ble/function#advice >/dev/null 2>&1; then
    local sf_def
    sf_def="$(declare -f ble/complete/source:file 2>/dev/null || true)"
    if [[ "${sf_def}" != *'ble/function#advice/.proc'* ]] ||
        ! declare -F 'ble/function#advice/around:ble/complete/source:file' >/dev/null 2>&1; then
      # If pass 1 already hit cand_limit_reached in auto-complete mode, skip
      # :m:/:a:/:A: ambiguous retries (strict supersets that cannot succeed).
      # shellcheck disable=SC2016 # Advice string evaluated dynamically by ble.sh.
      ble/function#advice around ble/complete/source:file \
        '[[ :${comp_type-}: == *:auto:* && :${comp_type-}: == *:[maA]:* && -n ${cand_limit_reached-} ]] && return 1; ble/function#advice/do'
    fi
  fi
  blesh_tilde::_ensure_carapace_advice
}

# ------------------------------------------------------------------------------
# blesh_tilde::install_hooks
#   Entry point called from `~/.blerc`. Overrides bash-completion's tilde
#   completer, registers ble.sh `core-complete` hooks (deferred until load or
#   applied immediately if already loaded), and kicks off an async background
#   refresh of the username cache if missing or stale.
#
# Usage Example:
#   source "${HOME}/lib/blesh_tilde_cache.sh"
#   blesh_tilde::install_hooks
# ------------------------------------------------------------------------------
blesh_tilde::install_hooks() {
  if declare -F _comp_compgen_tilde >/dev/null 2>&1; then
    # shellcheck disable=SC2329 # Invoked dynamically by bash-completion.
    _comp_compgen_tilde() {
      blesh_tilde::bash_completion_tilde "${cur-}"
    }
  fi
  if declare -F _tilde >/dev/null 2>&1; then
    # shellcheck disable=SC2329 # Invoked dynamically by legacy bash-completion.
    _tilde() {
      if blesh_tilde::bash_completion_tilde "${1:-${cur-}}"; then
        return 1
      fi
      return 0
    }
  fi

  if declare -F ble-import >/dev/null 2>&1; then
    ble-import core-complete -C 'blesh_tilde::_install_ble_core_complete_hooks'
  fi
  if declare -F ble/complete/source:tilde >/dev/null 2>&1; then
    blesh_tilde::_install_ble_core_complete_hooks
  fi

  if ! blesh_tilde::cache_is_fresh "${BLESH_TILDE_CACHE_FILE}"; then
    blesh_tilde::refresh_cache_async "${BLESH_TILDE_CACHE_FILE}"
  fi
}
