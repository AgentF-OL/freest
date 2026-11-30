_ =
  try
    raise #WhoAmIException
  as _ in ()
  unless _ -> ()