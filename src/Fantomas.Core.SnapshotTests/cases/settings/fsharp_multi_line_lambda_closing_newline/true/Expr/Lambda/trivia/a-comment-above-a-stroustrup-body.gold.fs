items
|> List.map (fun a ->
    // comment
    {
        FieldName = fieldName
        Expr = Some fieldExpression
        Range = range
    }
)
|> List.map (fun a -> {
    FieldName = fieldName
    Expr = Some fieldExpression
    Range = range
})
