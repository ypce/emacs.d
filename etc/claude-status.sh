#!/bin/sh
# statusLine command: keep the last status of each session for the
# Emacs sidebar footer (lisp/vp-claude.el). Prints nothing, so Claude Code
# shows no status line. A resumed session restarts its cost at 0, so
# it adds:
#   .prior  the cost of the earlier runs: the session total is cost + prior.
#   .day    {date, base}: the cost of this run when the day began, so
#           today's part is cost - base. A restart drops base by the
#           cost before it.
dir="$HOME/.cache/claude-status"
[ -d "$dir" ] || mkdir -p "$dir"
json=$(cat)
# Shell expansion: one jq run per status update, not two.
id=${json#*\"session_id\"}
id=${id#*\"}
id=${id%%\"*}
[ -n "$id" ] || exit 0
f="$dir/$id.json"
[ -f "$f" ] && old=$f || old=/dev/null
# $$ in the temp name: two updates of one session can overlap.
printf '%s' "$json" | jq -c --slurpfile old "$old" '
  (now | localtime | strftime("%F")) as $day
  | $old[0] as $old
  | ($old.cost.total_cost_usd // 0) as $was
  | (.cost.total_cost_usd // 0) as $now
  | (if $now < $was then $was else 0 end) as $reset
  | .prior = ($old.prior // 0) + $reset
  | .day = if $old.day.date == $day
           then {date: $day, base: ($old.day.base - $reset)}
           else {date: $day, base: ($was - $reset)} end' > "$f.$$" && mv "$f.$$" "$f"
exit 0
