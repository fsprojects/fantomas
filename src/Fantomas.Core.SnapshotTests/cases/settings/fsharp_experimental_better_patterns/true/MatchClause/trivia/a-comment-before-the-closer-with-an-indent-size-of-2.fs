(*---
# With an indent of 2 the items go a level further than the closer. The comment stays with the items, and
# the closer goes back both levels.
fsharp_experimental_better_patterns = true
indent_size = 2
max_line_length = 60
---*)
match e with
| [|
      first
      second
      // array
  |] -> body
| Case(
    first = first
    second = second
    // named fields
    ) -> body
| _ -> ()
