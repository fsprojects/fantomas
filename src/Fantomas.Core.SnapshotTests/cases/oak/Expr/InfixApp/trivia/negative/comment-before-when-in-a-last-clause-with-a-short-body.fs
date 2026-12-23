(*---
# The body is on the line of its arrow, so the operator cannot belong to it and no parentheses are needed.
---*)
let x =
    match a with
    | 1 -> b
    | _
        // why
        when cond -> c
    >>= g
