match value with
| Some(
    trip as {
        // Departure
        Status = Ready(
            departure,
            destination
        )
        Platform = platform
    }
  ) ->
    Some trip
| _ -> None
