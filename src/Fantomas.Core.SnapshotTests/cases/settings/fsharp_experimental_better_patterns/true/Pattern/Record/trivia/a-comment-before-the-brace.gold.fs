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
| _ -> other
