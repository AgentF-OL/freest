exception #GiantException Int Int Int Int Int Int Int String

halfException : Int -> Int -> Int -> String -> #GiantException
halfException = #GiantException 1 2 3 4

_ =
  try raise halfException 5 6 7 "Lucky"
  as _ in ()
  unless x@(#GiantException _ _ _ _ _ _ _ _) -> print x