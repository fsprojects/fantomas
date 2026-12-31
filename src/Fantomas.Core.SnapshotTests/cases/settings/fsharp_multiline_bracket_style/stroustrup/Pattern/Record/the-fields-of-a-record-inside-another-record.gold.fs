match expr with
| Some {
           Inner = {
                       FieldName = fieldName
                       Expr = Some fieldExpression
                       Range = range
                   }
           Other = other
       } -> body
| _ ->
    Some {
        Inner = {
            FieldName = fieldName
            Expr = Some fieldExpression
            Range = range
        }
        Other = other
    }
