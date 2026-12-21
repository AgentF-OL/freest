type Three : *C
type Three = *!Int

exception #ChannelException (Dual Three)
exception #RelatedChannelException <- #ChannelException (Dual Three)
exception #AnotherRelatedException <- #ChannelException

sendInts : (Int, Int, Int) -> Three -> ()
sendInts (x, y, z) c = c |> send_ x |> send_ y |> send_ z; ()

sumInts : #ChannelException -> Maybe Int
sumInts cx =
  try raise cx
  as res in res
  unless
    -- common payloads have session pats in all exceptions, the rest cannot have session pats (c, in this case)
    #RelatedChannelException (*?x ; *?y ; *?z) c ->
      try
        let x2 = receive_ c in
        let y2 = receive_ c in
        let z2 = receive_ c in
        x + y + z + x2 + y2 + z2
      as res in Just res
      unless _ -> Nothing
    #AnotherRelatedException (*?x ; *?y ; *?z) -> Just $ 2 * (x + y + z)
    #ChannelException (*?x ; *?y ; *?z) -> Just $ x + y + z

_ = forkWith (sendInts (1, 2, 4)) |> (\(c : Dual Three) -1-> sumInts $ #ChannelException c) |> print
