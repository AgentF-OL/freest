-- Exceptions are currently always unrestricted so linear types in the payload are not allowed
exception #MyCustomException (!Int ; Close)

child : !Int ; Close -> ()
child c = raise #MyCustomException c -- zap c

parent : ?Int ; Wait -> ()
parent c = try receiveAndWait c as res in print res unless _ -> print "Child successfully raised"

_ = forkWith child |> parent