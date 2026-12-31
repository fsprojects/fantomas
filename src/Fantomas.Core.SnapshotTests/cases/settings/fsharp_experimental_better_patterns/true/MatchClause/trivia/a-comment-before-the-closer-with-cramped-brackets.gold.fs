match e with
| { FieldName = fieldName
    Expr = Some fieldExpression
  // record
  } ->
    body
| [ firstLongIdentifier
    secondLongIdentifier
    thirdLongIdentifier
  // list
  ] ->
    body
| _ -> ()
