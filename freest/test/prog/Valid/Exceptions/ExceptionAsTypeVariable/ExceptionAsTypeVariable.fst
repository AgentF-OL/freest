exception #SuperException Int
exception #SubException <- #SuperException

showMe : forall (a : *T) -> a -> String
showMe @t e = show @t e

_ = print $ showMe @#SuperException $ #SubException 42