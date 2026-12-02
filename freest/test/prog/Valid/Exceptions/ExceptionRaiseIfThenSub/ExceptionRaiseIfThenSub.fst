exception #SuperException
exception #SubException <- #SuperException

_ =
  try raise if 1 == 1 then (#SubException : #Exception) else #SuperException
  as _ in ()
  unless
    x@#SubException -> print x
    x@#SuperException -> print x