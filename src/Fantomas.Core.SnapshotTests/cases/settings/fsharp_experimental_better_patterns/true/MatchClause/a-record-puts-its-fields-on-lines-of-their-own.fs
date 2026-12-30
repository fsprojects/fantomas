(*---
# A record at the top of a clause goes on lines of its own like a list there: the fields one level in from the
# bar, the closing brace where the record starts. A field over several lines steps in from its own start.
fsharp_experimental_better_patterns = true
max_line_length = 60
---*)
match expr with
| { FieldName = fieldName; Expr = Some fieldExpression; Range = range } -> body
| { FieldName = SynLongIdent(id = [ fieldIdentifier ]; dotRanges = []; trivia = trivia); Range = range } -> body
| { FieldName = fieldName; Expr = Some fieldExpression; Range = range }, last -> body
| { FieldName = fieldName } -> body
| _ -> other
