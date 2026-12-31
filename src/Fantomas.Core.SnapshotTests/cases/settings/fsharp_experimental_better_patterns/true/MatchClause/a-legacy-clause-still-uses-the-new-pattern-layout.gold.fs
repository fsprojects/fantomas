match route with
| Direct(
    departure,
    destination
  ) when suspended -> fallback
| Via(
    departure,
    stop,
    destination
  ) -> [
    departure
    stop
    destination
  ]
| _ -> fallback
