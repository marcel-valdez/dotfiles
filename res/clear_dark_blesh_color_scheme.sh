# vim: ft=bash
# Clear Dark color scheme for ble.sh
# Derived from ~/.config/kitty/Clear_Dark.conf (iTerm2 Clear Dark palette)
# SPDX-License-Identifier: BSD-3-Clause

ble-import contrib/scheme/default

function ble/contrib/scheme:clear_dark/initialize {
  ble/contrib/scheme:default/initialize

  # Clear Dark palette (matching Kitty Clear_Dark.conf):
  local bg='#212734'             # Background
  local fg='#e6e6e6'             # Foreground
  local surface='#35424c'        # color0  (subtle surface / region bg)
  local highlight='#465c6d'      # color8  (active highlight / status bg)
  local muted='#9d9d9d'          # cursor  (comments / secondary text)
  local ghost='#6b7d8e'          # Midpoint(color8, cursor) for inline ghost text
  local red='#b45648'            # color1
  local green='#6caa71'          # color2
  local yellow='#c4ac62'         # color3
  local blue='#6d96b4'           # color4
  local magenta='#bd7bcd'        # color5
  local cyan='#7ccbcd'           # color6
  local white='#dee5eb'          # color7
  local bright_red='#df6c5a'     # color9
  local bright_green='#79be7e'   # color10
  local bright_yellow='#e5c872'  # color11
  local bright_blue='#67b5ed'    # color12
  local bright_magenta='#d389e5' # color13
  local bright_cyan='#84dde0'    # color14
  local bright_white='#e5eff5'   # color15

  # Base syntax
  ble-face -s syntax_default            "fg=${fg}"
  ble-face -s syntax_comment            "fg=${muted}"
  ble-face -s syntax_command            "fg=${bright_cyan}"
  ble-face -s syntax_function_name      "fg=${bright_green},bold"
  ble-face -s syntax_delimiter          "fg=${yellow}"
  ble-face -s syntax_brace              "fg=${green},bold"
  ble-face -s syntax_escape             "fg=${bright_magenta}"
  ble-face -s syntax_expr               "fg=${magenta}"
  ble-face -s syntax_glob               "fg=${bright_yellow},bold"
  ble-face -s syntax_param_expansion    "fg=${bright_blue}"
  ble-face -s syntax_varname            "fg=${bright_green}"
  ble-face -s syntax_quoted             "fg=${bright_yellow}"
  ble-face -s syntax_quotation          "fg=${yellow},bold"
  ble-face -s syntax_error              "fg=${bright_red},bold"
  ble-face -s syntax_document           "fg=${yellow}"
  ble-face -s syntax_document_begin     "fg=${bright_yellow},bold"
  ble-face -s syntax_history_expansion  "fg=${bright_white},bg=${highlight}"
  ble-face -s syntax_tilde              "fg=${bright_blue},bold"

  # Command types
  ble-face -s command_builtin           "fg=${bright_cyan},bold"
  ble-face -s command_function          "fg=${cyan},underline"
  ble-face -s command_file              "fg=${bright_cyan}"
  ble-face -s command_directory         "fg=${bright_blue},underline"
  ble-face -s command_keyword           "fg=${bright_magenta},bold"
  ble-face -s command_alias             "fg=${cyan}"
  ble-face -s command_suffix            "fg=${white},bg=${surface}"
  ble-face -s command_suffix_new        "fg=${bright_white},bg=${red},bold"
  ble-face -s command_jobs              "fg=${bright_red},bold"

  # Filenames
  ble-face -s filename_directory        "fg=${bright_blue},underline"
  ble-face -s filename_executable       "fg=${bright_green},bold"
  ble-face -s filename_link             "fg=${bright_cyan},underline"
  ble-face -s filename_orphan           "fg=${bright_red},underline"
  ble-face -s filename_warning          "fg=${bright_red},underline"
  ble-face -s filename_directory_sticky "fg=${bright_white},bg=${highlight},underline"
  ble-face -s filename_character        "fg=${bright_cyan},bg=${surface},underline"
  ble-face -s filename_block            "fg=${bright_yellow},bg=${surface},underline"
  ble-face -s filename_pipe             "fg=${bright_green},bg=${surface},underline"
  ble-face -s filename_setgid           "fg=${bg},bg=${bright_yellow},underline"
  ble-face -s filename_setuid           "fg=${bg},bg=${bright_red},underline"
  ble-face -s filename_socket           "fg=${bright_magenta},bg=${surface},underline"
  ble-face -s filename_url              "fg=${bright_cyan},underline"
  ble-face -s filename_ls_colors        none
  ble-face -s filename_other            none

  # Auto-complete and completion menu
  ble-face -s auto_complete             "fg=${ghost}"
  ble-face -s menu_complete_match       "fg=${bright_yellow},bold"
  ble-face -s menu_complete_selected    "fg=${bright_white},bg=${highlight}"
  ble-face -s menu_filter_input         "fg=${bg},bg=${bright_yellow}"

  # Region selection and modes
  ble-face -s region                    "bg=${surface}"
  ble-face -s region_insert             "fg=${bright_white},bg=${surface}"
  ble-face -s region_match              "fg=${bg},bg=${bright_blue}"
  ble-face -s region_target             "fg=${bg},bg=${bright_cyan}"
  ble-face -s overwrite_mode            "fg=${bg},bg=${bright_yellow}"
  ble-face -s prompt_status_line        "fg=${bright_white},bg=${highlight}"

  # Command arguments and flags
  ble-face -s argument_option           "fg=${yellow}"
  ble-face -s argument_error            "fg=${bright_white},bg=${red},bold"

  # Variable states
  ble-face -s varname_export            "fg=${bright_magenta},bold"
  ble-face -s varname_readonly          "fg=${magenta},bold"
  ble-face -s varname_new               "fg=${bright_green}"
  ble-face -s varname_unset             "fg=${muted}"
  ble-face -s varname_empty             "fg=${muted},bold"
  ble-face -s varname_expr              "fg=${bright_blue}"
  ble-face -s varname_hash              "fg=${bright_green},bold"
  ble-face -s varname_number            "fg=${bright_yellow}"
  ble-face -s varname_transform         "fg=${yellow}"
  ble-face -s varname_array             "fg=${bright_yellow},bold"

  # Misc and visual bell
  ble-face -s cmdinfo_cd_cdpath         "fg=${bright_blue},bg=${surface}"
  ble-face -s disabled                  "fg=${ghost}"
  ble-face -s vbell                     "fg=${bright_yellow},bold"
  ble-face -s vbell_erase               "bg=${bg}"
  ble-face -s vbell_flash               "bg=${bright_yellow},fg=${bg},bold"
  return 0
}
