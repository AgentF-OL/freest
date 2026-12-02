exception #SuperException String Int
exception #SubException <- #SuperException String

mySuperException : String -> Int -> #SuperException
mySuperException str n = #SubException str n "Don't mind me"

_ =
  try
    try raise mySuperException "String" 42
    as _ in ()
    unless
      x@(#SuperException _ _) -> raise x -- #SubException "String" 42 "Don't mind me"
  as _ in ()
  unless
    x@(#SubException _ _ _) -> print x