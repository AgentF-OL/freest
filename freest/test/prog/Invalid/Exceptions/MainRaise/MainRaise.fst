parent : !Int ; Close -> ()
parent c = cancel c; raise #Exception

child : ?Int ; Wait -> ()
child c = try receiveAndWait c as res in print res unless _ -> ()

_ = forkWith child |> parent