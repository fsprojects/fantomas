(*---
# A guard and a Stroustrup body both keep the legacy clause layout.
# In both cases the pattern still puts each argument on its own line.
fsharp_experimental_better_patterns = true
fsharp_multiline_bracket_style = stroustrup
max_line_length = 30
---*)
match route with
| Direct(departure, destination) when suspended -> fallback
| Via(departure, stop, destination) -> [ departure; stop; destination ]
| _ -> fallback
