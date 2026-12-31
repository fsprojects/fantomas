(*---
# The trivia after the record must survive the move of the opening brace onto the line of `as`.
fsharp_experimental_better_patterns = true
fsharp_multiline_bracket_style = stroustrup
max_line_length = 35
---*)
match value with
| trip as
    { Destination = "London" }
    // or from York
| (trip as { Origin = "York" }) -> trip.Origin
| _ -> ""
