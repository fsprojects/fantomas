(*---
# A comment after the last item stays directly above the closer, without blank lines between them.
fsharp_experimental_better_patterns = true
fsharp_multiline_bracket_style = stroustrup
max_line_length = 60
---*)
match e with
| Some {
        FieldName = fieldName
        // record
    } -> body
| Case(
    first = first
    second = second
    // named fields
    ) -> body
| Case(
    first,
    [
        second
        // list in a tuple
    ]
    // tuple
    ) -> body
| [
    first
    // list
  ] -> body
| (firstLongIdentifier,
   secondLongIdentifier,
   thirdLongIdentifierXYZ
   // tuple in parentheses
  ) -> body
| _ -> ()
