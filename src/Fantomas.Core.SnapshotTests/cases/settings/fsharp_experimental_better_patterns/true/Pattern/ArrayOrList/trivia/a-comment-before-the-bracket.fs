(*---
# A comment before the bracket keeps it from opening on the line of the name or the field, so
# the list goes one level in.
fsharp_experimental_better_patterns = true
fsharp_multiline_bracket_style = stroustrup
max_line_length = 60
---*)
match items with
| Some
    // before the list
    [ first; second ] -> body
| Case(
    items =
        // before the list of a field
        [ first; second ]) -> body
| _ -> other
