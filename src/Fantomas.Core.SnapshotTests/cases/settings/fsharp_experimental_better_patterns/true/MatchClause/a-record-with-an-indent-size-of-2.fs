(*---
# With an indent of 2 the fields go two levels in from the bar, right of the closing brace.
fsharp_experimental_better_patterns = true
indent_size = 2
max_line_length = 60
---*)
match expr with
| { FieldName = fieldName; Expr = Some fieldExpression; Range = range } -> body
| _ -> other
