(*---
# With Stroustrup brackets a record that is the value of a named field opens on the line of the field,
# as `copyInfo = {` does in an expression. Its closing brace goes back to where the field starts.
fsharp_experimental_better_patterns = true
fsharp_multiline_bracket_style = stroustrup
max_line_length = 60
---*)
match expr with
| SynExpr.Record(copyInfo = { FieldName = fieldName; Expr = Some fieldExpression; Range = range }) -> body
| SynExpr.Record(copyInfo = { FieldName = fieldName }; baseInfo = baseInformation) -> body
| _ -> other
