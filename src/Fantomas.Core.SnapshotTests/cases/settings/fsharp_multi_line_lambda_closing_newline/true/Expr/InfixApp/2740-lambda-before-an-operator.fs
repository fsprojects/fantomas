(*---
# The parentheses formatting adds around the lambda close like those of the input would.
fsharp_multi_line_lambda_closing_newline = true
---*)
let run =
    fun state ->
            let next = state + 1
            next, state
    >>= bind
