#!/bin/sh
exec jq -r '
  .context_window as $c
  | ($c.used_percentage // 0 | floor) as $p
  | ([$p / 10 | floor, 10] | min) as $n
  | (if $p >= 90 then 31 elif $p >= 70 then 33 else 32 end) as $color
  | "\(.model.display_name)  \u001b[\($color)m\("▓" * $n // "")\("░" * (10 - $n) // "")\u001b[0m \($p)%  \(($c.total_input_tokens // 0) / 1000 | floor)k tokens"
'
