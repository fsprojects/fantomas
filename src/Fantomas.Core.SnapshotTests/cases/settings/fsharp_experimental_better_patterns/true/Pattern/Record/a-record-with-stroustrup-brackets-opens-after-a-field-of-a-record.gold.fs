match expr with
| Some {
    Inner = {
        FieldName = fieldName
        Expr = Some fieldExpression
        Range = range
    }
    Other = other
  } ->
    body
| Some {
    Inner = { FieldName = fieldName }
    Other = otherFieldValue
    Range = range
  } ->
    body
| _ -> other

let {
        Inner = {
            FieldName = fieldName
            Expr = Some fieldExpression
            Range = range
        }
        Other = other
    } =
    value
