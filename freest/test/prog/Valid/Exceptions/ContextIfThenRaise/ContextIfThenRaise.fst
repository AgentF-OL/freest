child : !Int ; Close -> ()
child c =
  if 1 == 1
  then (raise #Exception); sendAndClose 24 c
  else sendAndClose 42 c

parent : ?Int ; Wait -> ()
parent c = try receiveAndWait c as res in print res unless _ -> print "Child successfully raised"

_ = forkWith child |> parent