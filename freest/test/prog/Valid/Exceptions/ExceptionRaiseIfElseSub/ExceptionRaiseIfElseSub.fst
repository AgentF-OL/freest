exception #SuperException
exception #SubException <- #SuperException

_ =
  try raise if 1 == 2 then #SuperException else #SubException
  as _ in ()
  unless
    x@#SubException -> print x
    x@#SuperException -> print x