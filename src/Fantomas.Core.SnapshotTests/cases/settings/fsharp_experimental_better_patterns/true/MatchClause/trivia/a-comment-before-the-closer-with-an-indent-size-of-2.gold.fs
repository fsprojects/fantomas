match e with
| [|
    first
    second
    // array
  |] ->
  body
| Case(
    first = first
    second = second
    // named fields
  ) ->
  body
| _ -> ()
