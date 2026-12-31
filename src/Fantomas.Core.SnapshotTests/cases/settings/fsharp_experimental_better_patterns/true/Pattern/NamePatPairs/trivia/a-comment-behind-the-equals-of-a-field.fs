(*---
# A comment behind the `=` takes the rest of that line, so a Stroustrup bracket opens on the next one.
fsharp_experimental_better_patterns = true
fsharp_multiline_bracket_style = stroustrup
max_line_length = 60
---*)
match e with
| Case(first = // equals
        { // brace
          FieldName = fieldName
          Range = range }; second = // equals
        [ // bracket
          first
          second ]) -> body
| _ -> ()
