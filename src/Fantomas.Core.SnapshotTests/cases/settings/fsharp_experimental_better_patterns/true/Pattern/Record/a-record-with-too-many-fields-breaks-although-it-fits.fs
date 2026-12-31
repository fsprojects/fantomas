(*---
# A record with more fields than `fsharp_max_record_number_of_items` goes over several lines, also when
# it fits on the line, and still opens on the line of its name, field or `as`.
fsharp_experimental_better_patterns = true
fsharp_multiline_bracket_style = stroustrup
fsharp_record_multiline_formatter = number_of_items
---*)
match e with
| Some { A = a } -> body
| Some { A = a; B = b } -> body
| Case(info = { A = a }) -> body
| Case(info = { A = a; B = b }) -> body
| pair as { A = a } -> body
| pair as { A = a; B = b } -> body
| Some(pair as { A = a }) -> body
| Some(pair as { A = a; B = b }) -> body
| _ -> ()
