(*---
# The brace does not open on the line of the arrow, so the setting applies as it does to any other body.
fsharp_experimental_keep_indent_in_branch = true
fsharp_multiline_bracket_style = stroustrup
max_line_length = 60
---*)
match a with
| None -> other
| Some x ->

{ FieldName = fieldName; Expr = Some fieldExpression; Range = range }
