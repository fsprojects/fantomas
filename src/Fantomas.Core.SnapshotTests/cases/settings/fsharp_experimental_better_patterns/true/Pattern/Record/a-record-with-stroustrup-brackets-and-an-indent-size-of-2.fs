(*---
# At the top of a clause the fields go two levels in from the bar, right of the closing brace.
fsharp_experimental_better_patterns = true
fsharp_multiline_bracket_style = stroustrup
indent_size = 2
max_line_length = 60
---*)
match field with
| Some({ FieldName = fieldName; Expr = Some fieldExpression; Range = range }) -> body
| _ -> other
