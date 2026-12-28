(*---
# The fields go in extra levels to get past the copy expression, the closing brace stays under the opening one.
fsharp_multiline_bracket_style = cramped
---*)
let v =
    struct {|
        yyyyyyyyyyyy with
            XXXX = 1
            YYYY = 2
            WWWW = 444444444
            // comment before brace
    |}
