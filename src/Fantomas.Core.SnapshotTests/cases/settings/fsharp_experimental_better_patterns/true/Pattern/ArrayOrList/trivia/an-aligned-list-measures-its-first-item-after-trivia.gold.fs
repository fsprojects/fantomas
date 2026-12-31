match states with
| Some(
    pair as
        [
            // First ready, then idle.
            Ready(
                departure,
                destination
            )
            Idle
        ]
  ) ->
    Some pair
| _ -> None
