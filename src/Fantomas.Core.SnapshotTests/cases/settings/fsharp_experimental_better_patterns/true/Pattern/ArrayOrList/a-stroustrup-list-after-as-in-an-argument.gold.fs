let route value =
    match value with
    | Some(
        stops as [
            departure
            transfer
            arrival
        ]
      ) ->
        Some stops
    | Some(
        stops as [
            departure
            arrival
        ]
      ) ->
        Some stops
    | Some(stops as [ lastStop ]) ->
        Some stops
    | _ -> None
