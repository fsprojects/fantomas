match expr with
| {
    FieldName = fieldName
    Expr = Some fieldExpression
    Range = range
  } ->
  body
| _ -> other
