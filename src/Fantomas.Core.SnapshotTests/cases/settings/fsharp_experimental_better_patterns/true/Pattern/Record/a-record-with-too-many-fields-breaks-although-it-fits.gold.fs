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
| pair as { A = a } -> body
| pair as {
    A = a
    B = b
  } ->
    body
| Some(pair as { A = a }) -> body
| Some(
    pair as {
        A = a
        B = b
    }
  ) ->
    body
| _ -> ()
