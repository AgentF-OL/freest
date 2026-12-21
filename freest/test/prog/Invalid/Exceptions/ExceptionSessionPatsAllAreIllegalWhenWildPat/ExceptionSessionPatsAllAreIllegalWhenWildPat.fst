type Three : *C
type Three = *!Int

exception #ChannelException (Dual Three)

sendInts : (Int, Int, Int) -> Three -> ()
sendInts (x, y, z) c = c |> send_ x |> send_ y |> send_ z; ()

sumInts : #ChannelException -> Maybe Int
sumInts cx =
  try raise cx
  as res in res
  unless
    -- these 2 exceptions are from the same hierarchy (_ is #Exception),
    -- and #Exception has no payload so all session patterns are illegal
    #ChannelException (*?x ; *?y ; *?z) -> Just $ x + y + z
    _ -> Nothing

_ = forkWith (sendInts (1, 2, 4)) |> (\(c : Dual Three) -1-> sumInts $ #ChannelException c) |> print
