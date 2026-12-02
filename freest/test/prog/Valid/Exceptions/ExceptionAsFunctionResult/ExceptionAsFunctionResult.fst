exception #SuperException String Int
exception #SubException <- #SuperException String

mySuperException : String -> Int -> #SuperException
mySuperException str n = #SubException str n "Don't mind me"

_ =
  try raise mySuperException "String" 42
  as _ in ()
  unless
    x@(#SuperException _ _) -> print x