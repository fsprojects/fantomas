(*---
# With Stroustrup brackets a record that is the single argument of a name opens on that line, with or
# without parentheses. Its closing brace goes back to where the pattern starts.
fsharp_experimental_better_patterns = true
fsharp_multiline_bracket_style = stroustrup
max_line_length = 60
---*)
match field with
| Some { FieldName = fieldName; Expr = Some fieldExpression; Range = range } -> body
| Some { FieldName = fieldName } -> body
| Some({ FieldName = fieldName; Expr = Some fieldExpression; Range = range }) -> body
| _ -> other
