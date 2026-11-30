child : !Int ; Close -> ()
child c = cancel c; raise #Exception

parent : ?Int ; Wait -> ()
parent c = try receiveAndWait c as res in print res unless _ -> print "Child successfully raised"

_ = forkWith child |> parent