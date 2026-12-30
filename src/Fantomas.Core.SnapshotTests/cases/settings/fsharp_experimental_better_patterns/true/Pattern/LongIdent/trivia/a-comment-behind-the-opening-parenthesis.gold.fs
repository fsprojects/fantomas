match e with
| Some( // parenthesis
    [ // bracket
        first
        second
    ]
  ) ->
    body
| Some( // parenthesis
    { // brace
        FieldName = fieldName
        Range = range
    }
  ) ->
    body
| Some // name
    { // brace
        FieldName = fieldName
        Range = range
    } ->
    body
| _ -> ()
