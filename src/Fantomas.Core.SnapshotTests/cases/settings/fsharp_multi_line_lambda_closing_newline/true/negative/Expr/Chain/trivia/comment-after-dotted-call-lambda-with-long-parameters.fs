(*---
# The width is set so that `(fun` and its parameters do not fit behind `.Bar`.
fsharp_multi_line_lambda_closing_newline = true
max_line_length = 50
---*)
foo
    .Bar(
        fun
            (aaaaaaaaaaaaaaaaaaaaaaaa,
             bbbbbbbbbbbbbbbbbbb) ->
            b ()
            a ()
            // c
    )
    .Baz()
