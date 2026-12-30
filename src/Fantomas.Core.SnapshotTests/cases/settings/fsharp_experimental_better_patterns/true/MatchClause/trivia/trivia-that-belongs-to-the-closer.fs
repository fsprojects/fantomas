(*---
# A comment left of the items, a blank line and a directive belong to the closer. It still goes where the
# pattern starts, not on the column of the bar, which would end the clause. The same goes for an `as`
# behind a comment that belongs to the closer.
fsharp_experimental_better_patterns = true
fsharp_multiline_bracket_style = stroustrup
max_line_length = 60
---*)
match e with
| (SynExpr.App(isInfix = true; funcExpr = funcExpr; argExpr = argExpr)
  // parentheses
  ) -> body
| {
    FieldName = fieldName
    Expr = Some fieldExpression

  } -> body
| Case(
    first = firstLongIdentifier
    second = secondLongIdentifier
#if DEBUG
    third = thirdLongIdentifier
#endif
  ) -> body
| [
    firstLongIdentifier
    // the last item
  // list
  ] -> body
| [
    firstLongIdentifier
    secondLongIdentifier
  ]
  // behind a list
  as list -> body
| [
  // an empty list
  ] -> body
| _ -> ()
