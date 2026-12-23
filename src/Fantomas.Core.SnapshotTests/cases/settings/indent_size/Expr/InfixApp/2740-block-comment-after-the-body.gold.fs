let f x =
  (try
    parse x
   with e ->
     log e
     None (* nothing to parse *) )
  |> Option.defaultValue 0
