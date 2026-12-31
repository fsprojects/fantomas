match value with
| trip as {
    Origin = "York"
    Destination = "London"
  } ->
    trip.Destination
| trip as {
    Destination = "London"
  } ->
    trip.Origin
| { Destination = arrival } as {
    Origin = "York"
    Destination = "Leeds"
  } ->
    arrival
| _ -> ""
