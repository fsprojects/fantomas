match expr with
| SynExpr.Record(
    copyInfo = {
        FieldName = fieldName
        Expr = Some fieldExpression
        Range = range
    }
  ) ->
    body
| SynExpr.Record(
    copyInfo = { FieldName = fieldName }
    baseInfo = baseInformation
  ) ->
    body
| _ -> other
