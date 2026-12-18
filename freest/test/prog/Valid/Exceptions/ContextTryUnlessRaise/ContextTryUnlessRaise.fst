child : !Int ; Close -> ()
child c =
  try raise #Exception
  as _ in sendAndClose 24 c
  unless _ -> (raise #Exception); sendAndClose 42 c -- zap c

parent : ?Int ; Wait -> ()
parent c = try receiveAndWait c as res in print res unless _ -> print "Child successfully raised"

_ = forkWith child |> parent