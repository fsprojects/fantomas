(*---
# A comment behind the parenthesis or the name takes the rest of that line, so a Stroustrup bracket does not
# open there. Both comments stay, also when the bracket has one of its own.
fsharp_experimental_better_patterns = true
fsharp_multiline_bracket_style = stroustrup
max_line_length = 60
---*)
match e with
| Some( // parenthesis
    [ // bracket
      first
      second ]) -> body
| Some( // parenthesis
    { // brace
      FieldName = fieldName
      Range = range }) -> body
| Some // name
    { // brace
      FieldName = fieldName
      Range = range } -> body
| _ -> ()
