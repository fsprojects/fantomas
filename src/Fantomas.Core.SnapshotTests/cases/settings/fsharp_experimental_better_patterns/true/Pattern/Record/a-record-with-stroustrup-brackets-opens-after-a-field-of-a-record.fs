(*---
# With Stroustrup brackets the fields of a record inside another record go one level in from the field
# that holds it, as they do in an expression. Its closing brace goes back to where that field starts.
fsharp_experimental_better_patterns = true
fsharp_multiline_bracket_style = stroustrup
max_line_length = 60
---*)
match expr with
| Some { Inner = { FieldName = fieldName; Expr = Some fieldExpression; Range = range }; Other = other } -> body
| Some { Inner = { FieldName = fieldName }; Other = otherFieldValue; Range = range } -> body
| _ -> other

let { Inner = { FieldName = fieldName; Expr = Some fieldExpression; Range = range }; Other = other } = value
