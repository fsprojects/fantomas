match e with
| (
    SynExpr.App(
        isInfix = true
        funcExpr = funcExpr
        argExpr = argExpr
    )
  // parentheses
  ) ->
    body
| {
    FieldName = fieldName
    Expr = Some fieldExpression

  } ->
    body
| Case(
    first = firstLongIdentifier
    second = secondLongIdentifier
    #if DEBUG
    third = thirdLongIdentifier
  #endif
  ) ->
    body
| [
    firstLongIdentifier
    // the last item
  // list
  ] ->
    body
| [
    firstLongIdentifier
    secondLongIdentifier
  ]
  // behind a list
  as list ->
    body
| [
  // an empty list
  ] -> body
| _ -> ()
