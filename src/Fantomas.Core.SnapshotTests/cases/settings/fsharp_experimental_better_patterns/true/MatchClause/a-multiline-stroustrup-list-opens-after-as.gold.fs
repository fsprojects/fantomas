match value with
| stops as [
    departure
    transfer
    arrival
  ] ->
    Some stops
| stops as [
    departure
    arrival
  ] ->
    Some stops
| _ -> None
