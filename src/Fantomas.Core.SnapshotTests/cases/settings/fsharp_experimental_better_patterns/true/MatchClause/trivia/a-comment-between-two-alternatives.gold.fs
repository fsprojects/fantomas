match e with
| [
    firstLongIdentifier
    secondLongIdentifier
    thirdLongIdentifier
  ]
  // behind a list
| Some x
// behind a short pattern
| { FieldName = fieldName }
// behind a short record, which stays on one line
| Other ->
    body
| _ -> ()
