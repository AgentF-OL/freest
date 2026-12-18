child : !Int ; Close -> ()
child c = sendAndClose (raise #Exception : Int) c

parent : ?Int ; Wait -> ()
parent c = try receiveAndWait c as res in print res unless #SessionCancelledException -> print "Child successfully raised"

_ = forkWith child |> parent