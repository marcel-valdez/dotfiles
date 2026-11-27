#!/usr/bin/env bash

if ! type fzf &>/dev/null; then
  echo "fzf not found, cannot continue." >&2
  echo "To install: sudo apt install fzf" >&2
  exit 1
fi

preview_index_file=$(mktemp)
echo -n '0' > "${preview_index_file}"

# lists sessions and previews the current *pane*
# lists the windows + main pane
# pop-up will be 90%
preview_script=$(cat<<EOF
terminal_height=$(tmux display-message -p "#{client_height}");\
popup_height=\$((terminal_height * 90 / 100));\
preview_height=\$((popup_height-4));\
windows=\$(tmux display-message -t{1} -p '#{W:1}' | wc -m);\
height=\$((preview_height-windows-2));\
window_selection_state=\$(cat "${preview_index_file}");\
if [ "\${window_selection_state:-0}" -eq 0 ]; then \
preview_target={1}; \
else \
window_selection_delta=\$(printf '%+d' "\${window_selection_state}"); \
preview_target={1}:\${window_selection_delta}; \
fi;\
preview_window_index=\$(tmux display-message -t "\${preview_target}" -p "#{window_index}");\
tmux display-message -t{1} -p \
  "#{W:#{window_index}. #{window_name} [#{window_panes} panes] #{?#{==:#{window_index},\${preview_window_index}},<-,} !,#{window_index}. <#{window_name}> [#{window_panes} panes] #{?#{==:#{window_index},\${preview_window_index}},<-,} !}" |\
sed -e 's/[ ]+/ /g' | tr '!' '\n';\
printf '%.s─' \$(seq 1 \${COLUMNS});\
tmux capture-pane -pet {1}:\${preview_window_index} |\
  tail "-\${height}"
EOF
)
# DEBUG: echo "window_selection_delta=\${window_selection_delta},preview_window_index=\${preview_window_index},preview_index_file=${preview_index_file};\$(cat ${preview_index_file})";
# TODO(LOW PRIORITY): Make shift + left/right cycle panes in a window.
shift_up_script=$(cat<<EOF
prev_value=\$(cat "${preview_index_file}");\
echo -n "\$((prev_value-1))" > "${preview_index_file}"
EOF
)
shift_down_script=$(cat<<EOF
prev_value=\$(cat "${preview_index_file}");\
echo -n "\$((prev_value+1))" > "${preview_index_file}"
EOF
)
enter_script=$(cat<<EOF
window_selection_state=\$(cat "${preview_index_file}");\
if [ "\${window_selection_state:-0}" -eq 0 ]; then \
target={1}; \
else \
window_selection_delta=\$(printf '%+d' "\${window_selection_state}"); \
target={1}:\${window_selection_delta}; \
fi;\
tmux switch-client -t "\${target}"
EOF
)
current_session_name="$(tmux display-message -p "#{session_name}")"
current_session_index="$(tmux list-sessions -F '#{session_name}' | grep -vE '^(_jetski_dash$|_jetski_sidebar)' | nl -n'ln' | grep "${current_session_name}" | cut -d' ' -f1)"
header="TMUX Sessions
ID name"
tmux list-sessions -F '#{session_id} #{session_name}' | \
  grep -vE ' (_jetski_dash$|_jetski_sidebar)' | \
  fzf --cycle --reverse --header "${header}" \
  --bind="enter:become<${enter_script}>" \
  --bind="shift-up:execute<${shift_up_script}>+preview<${preview_script}>" \
  --bind="shift-down:execute<${shift_down_script}>+preview<${preview_script}>" \
  --bind="up:execute(echo -n '0' >${preview_index_file})+up" \
  --bind="down:execute(echo -n '0' >${preview_index_file})+down" \
  --bind="load:pos(${current_session_index})" \
  --scroll-off=0 \
  --preview="${preview_script}" \
  --preview-window=80%,follow \
  --preview-label="Session Windows" \
  --preview-label-pos=5
