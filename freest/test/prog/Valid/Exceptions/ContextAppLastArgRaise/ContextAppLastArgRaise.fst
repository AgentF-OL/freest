child : !Int ; Close -> ()
child c = flip #1 #* #1 sendAndClose c (raise #Exception : Int) -- zap c

parent : ?Int ; Wait -> ()
parent c = try receiveAndWait c as res in print res unless #SessionCancelledException -> print "Child successfully raised"

_ = forkWith child |> parent