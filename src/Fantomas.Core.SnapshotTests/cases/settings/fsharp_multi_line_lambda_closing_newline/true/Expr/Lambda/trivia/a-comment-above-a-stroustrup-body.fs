(*---
# The comment keeps the brace from opening on the line of `fun a ->`, so the `)` goes on a line of its
# own, as after any other body.
fsharp_multi_line_lambda_closing_newline = true
fsharp_multiline_bracket_style = stroustrup
max_line_length = 60
---*)
items
|> List.map (fun a ->
    // comment
    { FieldName = fieldName; Expr = Some fieldExpression; Range = range })
|> List.map (fun a -> { FieldName = fieldName; Expr = Some fieldExpression; Range = range })
