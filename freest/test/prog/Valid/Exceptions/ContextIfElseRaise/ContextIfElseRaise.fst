child : !Int ; Close -> ()
child c =
  if 1 == 2
  then sendAndClose 24 c
  else (raise #Exception); sendAndClose 42 c

parent : ?Int ; Wait -> ()
parent c = try receiveAndWait c as res in print res unless _ -> print "Child successfully raised"

_ = forkWith child |> parent