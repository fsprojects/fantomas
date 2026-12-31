(*---
# The comment ends its own line, so the bar of the next alternative needs no other newline: no blank line, on this
# pass or the next. The alternatives are on several lines, so the body goes on a line of its own.
fsharp_experimental_better_patterns = true
max_line_length = 60
---*)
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
| Other -> body
| _ -> ()
