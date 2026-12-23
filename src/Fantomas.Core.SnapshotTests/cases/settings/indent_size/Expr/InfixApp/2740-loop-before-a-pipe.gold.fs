let f xs =
  (for x in xs do
    printfn "%i" x
    log x)
  |> ignore
