child : !Int ; Close -> ()
child c =
  try ()
  as _ in (raise #Exception); sendAndClose 24 c -- zap c
  unless _ -> sendAndClose 42 c

parent : ?Int ; Wait -> ()
parent c = try receiveAndWait c as res in print res unless _ -> print "Child successfully raised"

_ = forkWith child |> parent