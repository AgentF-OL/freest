_ =
  try
    try
      try
        "Ground"
      as floor in
        print floor; (raise #Exception : String)
      unless
        _ -> "Underground"
    as floor in
      floor
    unless
      _ -> "1st Floor"
  as floor in
    print floor
  unless
    _ -> print "Underground"