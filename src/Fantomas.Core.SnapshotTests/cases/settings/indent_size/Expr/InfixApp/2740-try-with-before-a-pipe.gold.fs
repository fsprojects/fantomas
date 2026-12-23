let f x =
  (try
    parse x
   with
   | :? FormatException -> None
   | e ->
     log e
     None)
  |> Option.defaultValue 0
