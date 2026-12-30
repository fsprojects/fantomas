let firstOf items =
    match items with
    | [ Some _ as only
        // the rest was filtered out
        ] -> only
    | _ -> None
