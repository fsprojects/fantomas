let x =
    (match a with
     | 1 -> b
     | _
         // why
         when cond ->

     let c = 1
     c)
    |> g
