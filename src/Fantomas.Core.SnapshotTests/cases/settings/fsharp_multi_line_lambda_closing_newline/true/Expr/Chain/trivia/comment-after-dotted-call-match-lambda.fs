(*---
fsharp_multi_line_lambda_closing_newline = true
---*)
foo
    .Bar(function
        | _ -> a ()
        // c
    )
    .Baz()
