(*---
# Both items must start in the same column. At that column Ready needs several lines
# on the first pass already.
fsharp_experimental_better_patterns = true
fsharp_multiline_bracket_style = stroustrup
indent_size = 2
max_line_length = 31
---*)
match states with
| pair as
    [
    // First ready, then idle.
        Ready(departure, destination); Idle ] -> Some pair
| _ -> None
