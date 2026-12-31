(*---
# With Stroustrup brackets `])` and `})` close together, unless a comment sits between the two. The list
# or record then goes on a line of its own inside the parentheses.
fsharp_experimental_better_patterns = true
fsharp_multiline_bracket_style = stroustrup
max_line_length = 60
---*)
match e with
| Some([
    firstLongIdentifier
    secondLongIdentifier
    thirdLongIdentifier
  ]
  (* list *)
  ) -> body
| Some({
    FieldName = fieldName
    Expr = Some fieldExpression
    Range = range
  } // record
  ) -> body
| _ -> ()

let f (Some(
        [ firstLongIdentifier; secondLongIdentifier; thirdLongIdentifier ]
    // closing parenthesis
    )) = body
