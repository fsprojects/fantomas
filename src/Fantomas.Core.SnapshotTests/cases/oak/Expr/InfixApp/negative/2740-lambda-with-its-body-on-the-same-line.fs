(*---
# The operator cannot belong to the body of the lambda, so no parentheses are needed.
---*)
let run =
    fun state -> state, state
    >>= bind
