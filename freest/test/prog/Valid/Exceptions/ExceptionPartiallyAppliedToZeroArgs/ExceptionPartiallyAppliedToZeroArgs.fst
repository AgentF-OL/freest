exception #GiantException Int Int Int Int Int Int Int String

startException : Int -> Int -> Int -> Int -> Int -> Int -> Int -> String -> #GiantException
startException = #GiantException

_ =
  try raise startException 1 2 3 4 5 6 7 "Lucky"
  as _ in ()
  unless x@(#GiantException _ _ _ _ _ _ _ _) -> print x