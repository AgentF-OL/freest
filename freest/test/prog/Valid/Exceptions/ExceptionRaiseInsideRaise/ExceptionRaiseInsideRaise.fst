exception #Exception1 Int
exception #Exception2 <- #Exception1 Int

_ =
  try raise (raise (raise (raise #Exception2 42 500 : #Exception1) : #Exception1) : #Exception1)
  as _ in ()
  unless #Exception1 n -> print n