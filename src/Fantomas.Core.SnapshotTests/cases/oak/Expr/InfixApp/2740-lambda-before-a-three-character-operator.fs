(*---
# Without the parentheses the operator would belong to the body of the lambda, also at an indent of 4.
---*)
let run =
    fun state ->
            let next = state + 1
            next, state
    >>= bind
