_ =
  try
    try
      raise #Exception
    as _ in
      ()
    unless
      _ -> print "Inside"; raise #Exception
  as _ in
    ()
  unless
    _ -> print "Outside"