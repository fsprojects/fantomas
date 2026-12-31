(*---
# The closing brace goes back to trip. The closing parenthesis goes back to Some.
fsharp_experimental_better_patterns = true
fsharp_multiline_bracket_style = stroustrup
max_line_length = 60
fsharp_max_record_width = 40
---*)
let route value =
    match value with
    | Some(trip as { Origin = "York"; Destination = "London" }) -> Some trip
    | _ -> None
