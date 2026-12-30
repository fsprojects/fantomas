match e with
| Some {
    FieldName = fieldName
    // record
  } ->
    body
| Case(
    first = first
    second = second
    // named fields
  ) ->
    body
| Case(
    first,
    [
        second
        // list in a tuple
    ]
    // tuple
  ) ->
    body
| [
    first
    // list
  ] ->
    body
| (
    firstLongIdentifier,
    secondLongIdentifier,
    thirdLongIdentifierXYZ
    // tuple in parentheses
  ) ->
    body
| _ -> ()
