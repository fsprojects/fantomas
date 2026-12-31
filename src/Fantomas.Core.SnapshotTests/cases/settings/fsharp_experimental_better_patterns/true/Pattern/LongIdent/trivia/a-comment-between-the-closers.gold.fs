match e with
| Some(
    [
        firstLongIdentifier
        secondLongIdentifier
        thirdLongIdentifier
    ]
    (* list *)
  ) ->
    body
| Some(
    {
        FieldName = fieldName
        Expr = Some fieldExpression
        Range = range
    } // record
  ) ->
    body
| _ -> ()

let f
    (Some(
        [
            firstLongIdentifier
            secondLongIdentifier
            thirdLongIdentifier
        ]
    // closing parenthesis
    ))
    =
    body
