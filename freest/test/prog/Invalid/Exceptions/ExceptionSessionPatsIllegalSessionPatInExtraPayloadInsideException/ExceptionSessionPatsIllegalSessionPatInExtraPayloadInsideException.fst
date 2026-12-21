type Three : *C
type Three = *!Int

exception #ChannelException (Dual Three)
exception #RelatedChannelException <- #ChannelException #ChannelException

sendInts : (Int, Int, Int) -> Three -> ()
sendInts (x, y, z) c = c |> send_ x |> send_ y |> send_ z; ()

sumInts : #ChannelException -> Maybe Int
sumInts cx =
  try raise cx
  as res in res
  unless
    -- these 2 exceptions are from the same hierarchy, so the part of the payload
    -- that they do not have in common cannot have session pats: (*?x2 ; *?y2 ; *?z2)
    -- is illegal here
    #RelatedChannelException (*?x ; *?y ; *?z) (#ChannelException (*?x2 ; *?y2 ; *?z2)) -> Just $ x + y + z + x2 + y2 + z2
    #ChannelException (*?x ; *?y ; *?z) -> Just $ x + y + z

_ = forkWith (sendInts (1, 2, 4)) |> (\(c : Dual Three) -1-> sumInts $ #ChannelException c) |> print
