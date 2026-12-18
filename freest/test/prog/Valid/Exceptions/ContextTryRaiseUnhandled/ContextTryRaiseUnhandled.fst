child : !Int ; Close -> ()
child c =
  try raise #Exception
  as _ in sendAndClose 24 c -- zap c
  unless #ArithmeticException -> sendAndClose 42 c -- zap c (already zapped)

parent : ?Int ; Wait -> ()
parent c = try receiveAndWait c as res in print res unless _ -> print "Child successfully raised"

_ = forkWith child |> parent