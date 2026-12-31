(*---
# The bracket starts below `as`. The first item starts one level further in,
# where Ready no longer fits on one line.
fsharp_experimental_better_patterns = true
max_line_length = 38
---*)
match states with
| Some(pair as
           [
           // First ready, then idle.
               Ready(departure, destination); Idle ]) -> Some pair
| _ -> None
