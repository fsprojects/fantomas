(*---
# The comment does not hide that the pipe would belong to the last clause without the parentheses.
indent_size = 2
---*)
let f x =
    try
        parse x
    with e ->
        log e
        None (* nothing to parse *)
    |> Option.defaultValue 0
