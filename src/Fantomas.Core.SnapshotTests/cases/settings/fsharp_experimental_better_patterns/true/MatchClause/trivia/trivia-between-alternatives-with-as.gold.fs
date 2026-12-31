match value with
| trip as {
    Destination = "London"
  }
// or from York
| (trip as { Origin = "York" }) ->
    trip.Origin
| _ -> ""
