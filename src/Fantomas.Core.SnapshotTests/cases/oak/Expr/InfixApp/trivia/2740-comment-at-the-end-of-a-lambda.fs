let run =
    fun state ->
            let next = state + 1
            next, state
            // and on to the next step
    >>= bind
