(*---
# The last branch is on the column of the operator, so without the parentheses even a short operator would belong to it.
fsharp_experimental_keep_indent_in_branch = true
---*)
let x =
    match a with
        | 1 -> b
        | _ ->

        let c = 1
        c
    |> g
