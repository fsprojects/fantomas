(*---
# Without `fsharp_experimental_better_patterns` the fields of the inner record line up after its brace in
# a pattern, while in an expression they go one level in.
fsharp_multiline_bracket_style = stroustrup
max_line_length = 60
---*)
match expr with
| Some { Inner = { FieldName = fieldName; Expr = Some fieldExpression; Range = range }; Other = other } -> body
| _ -> Some { Inner = { FieldName = fieldName; Expr = Some fieldExpression; Range = range }; Other = other }
