(*---
# The body goes one level in from the bar, as any other body does.
fsharp_multiline_bracket_style = stroustrup
indent_size = 2
max_line_length = 60
---*)
match a with
| None -> other
| Some x ->
  // comment
  { FieldName = fieldName; Expr = Some fieldExpression; Range = range }
