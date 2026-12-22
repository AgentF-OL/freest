-- Exceptions are currently always unrestricted so linear types in the payload are not allowed
exception #MyCustomException String (Int -1-> Bool)

_ =
  try
    raise #MyCustomException "I am a GZ server!" f
  as _ in print False
  unless #MyCustomException str func -> () -- linear variable func not consumed
  where
    f : Int -1-> Bool
    f = \n -1-> (n > 0)