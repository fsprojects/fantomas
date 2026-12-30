(*---
# Cramped keeps the first field on the line of the opening brace, as it does for a record expression.
fsharp_experimental_better_patterns = true
fsharp_multiline_bracket_style = cramped
max_line_length = 60
---*)
match expr with
| { FieldName = fieldName; Expr = Some fieldExpression; Range = range } -> body
| _ -> other
