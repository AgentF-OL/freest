type Three : *C
type Three = *!Int

exception #ChannelException (Dual Three)

sendInts : (Int, Int, Int) -> Three -> ()
sendInts (x, y, z) c = c |> send_ x |> send_ y |> send_ z; ()

sumInts : #ChannelException -> Int
sumInts cx = case cx of #ChannelException (*?x ; *?y ; *?z) -> x + y + z

_ = forkWith (sendInts (1, 2, 4)) |> (\(c : Dual Three) -1-> sumInts $ #ChannelException c) |> print
