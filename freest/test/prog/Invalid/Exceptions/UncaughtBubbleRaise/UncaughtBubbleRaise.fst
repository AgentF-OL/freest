_ =
  try
    try
      try
        try
          try raise #Exception
          as _ in ()
          unless _ -> raise #Exception
        as _ in ()
        unless _ -> raise #Exception
      as _ in ()
      unless _ -> raise #Exception
    as _ in ()
    unless _ -> raise #Exception
  as _ in ()
  unless _ -> raise #Exception