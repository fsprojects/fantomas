match field with
| Some
    // before the record
    { FieldName = fieldName; Range = range } ->
    body
| _ -> other
