(*---
# The opening bracket owns the comment. Measure Ready at the indentation of the
# first item so its arguments wrap on the first pass.
fsharp_experimental_better_patterns = true
fsharp_multiline_bracket_style = stroustrup
max_line_length = 35
---*)
match states with
| Some(pair as
           [
           // First ready, then idle.
               Ready(departure, destination); Idle ]) -> Some pair
| _ -> None
