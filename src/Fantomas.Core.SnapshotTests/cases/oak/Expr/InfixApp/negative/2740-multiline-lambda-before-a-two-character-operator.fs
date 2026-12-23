(*---
# At an indent of 4 the pipe is too short to belong to the body of the lambda, so no parentheses are needed.
---*)
let run =
    fun state ->
        let next = state + 1
        next, state
    |> bind
