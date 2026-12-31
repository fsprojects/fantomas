let route value =
    match value with
    | Some(
        trip as {
            Origin = "York"
            Destination = "London"
        }
      ) ->
        Some trip
    | _ -> None
