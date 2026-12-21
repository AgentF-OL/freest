type Three : *C
type Three = *!Int

exception #ChannelException (Dual Three)
exception #UnrelatedChannelException (Dual Three)

sendInts : (Int, Int, Int) -> Three -> ()
sendInts (x, y, z) c = c |> send_ x |> send_ y |> send_ z; ()

sumInts : #ChannelException -> Maybe Int
sumInts cx =
  try raise cx
  as res in res
  unless
    -- var pat
    #UnrelatedChannelException c ->
      try
        let x = receive_ c in
        let y = receive_ c in
        let z = receive_ c in
        x + y + z
      as res in Just res
      unless _ -> Nothing
    -- session pat but in exception from different hierarchy as the other
    #ChannelException (*?x ; *?y ; *?z) -> Just $ x + y + z

_ = forkWith (sendInts (1, 2, 4)) |> (\(c : Dual Three) -1-> sumInts $ #ChannelException c) |> print
