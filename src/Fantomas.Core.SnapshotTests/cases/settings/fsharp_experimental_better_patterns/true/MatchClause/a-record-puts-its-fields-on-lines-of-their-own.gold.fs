match expr with
| {
    FieldName = fieldName
    Expr = Some fieldExpression
    Range = range
  } ->
    body
| {
    FieldName = SynLongIdent(
        id = [ fieldIdentifier ]
        dotRanges = []
        trivia = trivia
    )
    Range = range
  } ->
    body
| {
    FieldName = fieldName
    Expr = Some fieldExpression
    Range = range
  },
  last ->
    body
| { FieldName = fieldName } -> body
| _ -> other
