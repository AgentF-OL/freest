exception #MyCustomException Int
exception #NoCreativityException

_ =
  try
    raise #MyCustomException 42
  as _ in f 0
  unless
    #MyCustomException n -> f n
    #NoCreativityException -> True -- linear variable f not consumed
    _ -> f (-1)
  where
    f : Int -1-> Bool
    f = \n -1-> (n > 0)