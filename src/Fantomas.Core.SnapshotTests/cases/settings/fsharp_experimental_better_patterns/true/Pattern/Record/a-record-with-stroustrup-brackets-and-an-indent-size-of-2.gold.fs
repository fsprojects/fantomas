match field with
| Some({
    FieldName = fieldName
    Expr = Some fieldExpression
    Range = range
  }) ->
  body
| _ -> other
