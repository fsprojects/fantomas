open System.IO

let f (x: StreamReader) =
  (fun () ->
    match x.ReadLine() with
    | null -> None
    | ln -> Some(ln, ()))
  |> Seq.unfold
  <| ()
