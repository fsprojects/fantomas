match items with
| Some
    // before the list
    [ first; second ] ->
    body
| Case(
    items =
        // before the list of a field
        [ first; second ]
  ) ->
    body
| items as
    // before the list
    [ first; second ] ->
    body
| _ -> other
