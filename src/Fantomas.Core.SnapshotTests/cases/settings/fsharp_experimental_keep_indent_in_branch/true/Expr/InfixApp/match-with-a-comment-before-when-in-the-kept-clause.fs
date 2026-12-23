(*---
# The level `when` is on does not hide that the pipe would belong to the last clause without the parentheses.
fsharp_experimental_keep_indent_in_branch = true
---*)
let x =
    match a with
        | 1 -> b
        | _
            // why
            when cond ->

        let c = 1
        c
    |> g
