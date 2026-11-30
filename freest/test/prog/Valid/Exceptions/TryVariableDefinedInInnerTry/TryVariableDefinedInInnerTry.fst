_ = print $
  try
    let x = 1 in x;
    try
      x + 1
    as res in
      x + res
    unless
      _ -> x
  as res in res
  unless
    _ -> 0