(*---
# The second list would fit below `as`. Only the third fits beside it.
fsharp_experimental_better_patterns = true
fsharp_multiline_bracket_style = stroustrup
max_line_length = 37
---*)
let route value =
    match value with
    | Some(stops as [ departure; transfer; arrival ]) -> Some stops
    | Some(stops as [ departure; arrival ]) -> Some stops
    | Some(stops as [ lastStop ]) -> Some stops
    | _ -> None
