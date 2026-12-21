type BoolChoice : *C
type BoolChoice = *+{True, False}

exception #ChannelException (Dual BoolChoice)
exception #RelatedChannelException <- #ChannelException (Dual BoolChoice)

natToBool : Int -> BoolChoice -> ()
natToBool n c
  | n <= 0 = select_ False c; ()
  | otherwise = select_ True c; natToBool (n - 1) c

boolToNat : #ChannelException -> Int
boolToNat cx =
  try raise cx
  as res in res
  unless
    -- common payloads have session pats in all exceptions, the rest cannot have session pats (c, in this case)
    #RelatedChannelException (*&False) c -> 0
    #RelatedChannelException (*&True c1) c2 -> 1 + boolToNat (#RelatedChannelException c1 c2)
    #ChannelException (*&False) -> 0
    #ChannelException (*&True c) -> 1 + boolToNat (#ChannelException c)

_ = forkWith (natToBool 5) |> (\(c : Dual BoolChoice) -1-> boolToNat $ #ChannelException c) |> print
