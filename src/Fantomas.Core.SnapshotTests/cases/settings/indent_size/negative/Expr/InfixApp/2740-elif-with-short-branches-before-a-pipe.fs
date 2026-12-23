(*---
# `3` is five columns in and the pipe reaches only three, so no parentheses are needed.
# At the top level nothing is indented, so every `indent_size` leaves it alone.
indent_size = 2
---*)
if a then 1
elif b then 2
else 3
|> string
