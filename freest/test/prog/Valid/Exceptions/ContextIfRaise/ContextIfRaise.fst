child : !Int ; Close -> ()
child c =
  if (raise #Exception); sendAndClose 42 c; 1 == 2
  then ()
  else ()

parent : ?Int ; Wait -> ()
parent c = try receiveAndWait c as res in print res unless _ -> print "Child successfully raised"

_ = forkWith child |> parent