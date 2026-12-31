(*---
# A comment before the brace keeps it from opening on the line of the name, the field or `as`.
# The record goes one level in.
fsharp_experimental_better_patterns = true
fsharp_multiline_bracket_style = stroustrup
max_line_length = 60
---*)
match field with
| Some
    // before the record
    { FieldName = fieldName; Range = range } -> body
| Case(
    field =
        // before the record of a field
        { FieldName = fieldName; Range = range }) -> body
| field as
    // before the record
    { FieldName = fieldName; Expr = Some fieldExpression; Range = range } -> body
| Some(field as
           // before the record
           { FieldName = fieldName; Range = range }) -> body
| _ -> other
