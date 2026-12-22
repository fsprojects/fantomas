(*---
# Without the parentheses the pipe would belong to the last clause.
indent_size = 2
---*)
let f x =
    try
        parse x
    with
    | :? FormatException -> None
    | e ->
        log e
        None
    |> Option.defaultValue 0
