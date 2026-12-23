(*---
# `3` is five columns in, which is as far as the operator reaches. Without the parentheses it would belong to that branch.
---*)
let f x y =
    if x then 1 elif y then 2 else 3
    >>>> 10
