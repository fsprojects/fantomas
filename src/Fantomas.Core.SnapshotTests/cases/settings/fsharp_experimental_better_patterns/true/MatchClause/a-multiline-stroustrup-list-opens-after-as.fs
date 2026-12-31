(*---
# The second list would fit on the next line. Its bracket still stays beside `as`.
fsharp_experimental_better_patterns = true
fsharp_multiline_bracket_style = stroustrup
max_line_length = 31
---*)
match value with
| stops as [ departure; transfer; arrival ] -> Some stops
| stops as [ departure; arrival ] -> Some stops
| _ -> None
