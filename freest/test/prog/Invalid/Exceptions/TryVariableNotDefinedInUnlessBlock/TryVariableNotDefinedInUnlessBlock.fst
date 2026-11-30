_ =
  try
    let x = 1 in x; raise #Exception
  as res in
    res
  unless
    _ -> x