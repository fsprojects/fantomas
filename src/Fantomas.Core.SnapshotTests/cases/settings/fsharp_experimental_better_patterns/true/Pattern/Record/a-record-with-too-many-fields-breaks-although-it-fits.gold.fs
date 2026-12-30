match e with
| Some { A = a } -> body
| Some {
    A = a
    B = b
  } ->
    body
| Case(info = { A = a }) -> body
| Case(
    info = {
        A = a
        B = b
    }
  ) ->
    body
| _ -> ()
