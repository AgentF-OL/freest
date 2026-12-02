exception #SuperException Int
exception #SubException <- #SuperException

showMe : forall (a : *T) -> a -> String
showMe @t e = show @t e

_ = print $ showMe @#SubException $ #SuperException 42 -- #SuperException is not a #SubException