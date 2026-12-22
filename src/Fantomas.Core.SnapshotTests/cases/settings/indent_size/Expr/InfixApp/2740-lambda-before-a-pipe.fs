(*---
# Without the parentheses the pipe would belong to the body of the lambda.
indent_size = 2
---*)
open System.IO

let f (x: StreamReader) =
    fun () ->
        match x.ReadLine() with
        | null -> None
        | ln -> Some(ln, ())
    |> Seq.unfold
    <| ()
