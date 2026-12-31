(*---
# The brace stays beside `as` even when the record would fit on the next line (second clause)
# or the brace itself goes one column past the limit (third clause).
fsharp_experimental_better_patterns = true
fsharp_multiline_bracket_style = stroustrup
max_line_length = 31
---*)
match value with
| trip as { Origin = "York"; Destination = "London" } -> trip.Destination
| trip as { Destination = "London" } -> trip.Origin
| { Destination = arrival } as { Origin = "York"; Destination = "Leeds" } -> arrival
| _ -> ""
