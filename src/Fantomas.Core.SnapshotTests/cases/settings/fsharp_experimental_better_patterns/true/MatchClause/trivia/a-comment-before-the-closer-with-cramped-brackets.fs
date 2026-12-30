(*---
# With cramped brackets the closer goes on a line of its own only because of the comment. It then goes where the
# pattern starts, not on the column of the bar, which would end the clause.
fsharp_experimental_better_patterns = true
fsharp_multiline_bracket_style = cramped
max_line_length = 60
---*)
match e with
| { FieldName = fieldName
    Expr = Some fieldExpression
  // record
  } -> body
| [ firstLongIdentifier
    secondLongIdentifier
    thirdLongIdentifier
  // list
  ] -> body
| _ -> ()
