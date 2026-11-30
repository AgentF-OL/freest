_ =
  try
    try
      try
        raise #Exception
      as _ in
        ()
      unless
        _ -> print "Ground"; raise #Exception
    as _ in
      ()
    unless
      _ -> print "1st Floor"; raise #Exception
  as _ in
    ()
  unless
    _ -> print "2nd Floor"