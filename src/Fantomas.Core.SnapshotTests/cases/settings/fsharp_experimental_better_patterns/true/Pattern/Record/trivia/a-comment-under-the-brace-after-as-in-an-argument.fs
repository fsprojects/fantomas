(*---
# The opening brace owns the comment. Measure the first field from its indented column
# so Ready breaks on the first pass.
fsharp_experimental_better_patterns = true
fsharp_multiline_bracket_style = stroustrup
max_line_length = 43
---*)
match value with
| Some(trip as
           {
           // Departure
               Status = Ready(departure, destination); Platform = platform }) -> Some trip
| _ -> None
