(*---
# Without the parentheses the pipe would belong to the body of the loop.
indent_size = 2
---*)
let f xs =
    for x in xs do
        printfn "%i" x
        log x
    |> ignore
