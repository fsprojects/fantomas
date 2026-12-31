match field with
| Some
    // before the record
    { FieldName = fieldName; Range = range } ->
    body
| Case(
    field =
        // before the record of a field
        { FieldName = fieldName; Range = range }
  ) ->
    body
| field as
    // before the record
    {
        FieldName = fieldName
        Expr = Some fieldExpression
        Range = range
    } ->
    body
| Some(
    field as
        // before the record
        { FieldName = fieldName; Range = range }
  ) ->
    body
| _ -> other
