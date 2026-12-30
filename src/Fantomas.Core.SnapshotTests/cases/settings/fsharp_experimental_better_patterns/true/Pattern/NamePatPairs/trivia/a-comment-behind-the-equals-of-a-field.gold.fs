match e with
| Case(
    first = // equals
        { // brace
            FieldName = fieldName
            Range = range
        }
    second = // equals
        [ // bracket
            first
            second
        ]
  ) ->
    body
| _ -> ()
