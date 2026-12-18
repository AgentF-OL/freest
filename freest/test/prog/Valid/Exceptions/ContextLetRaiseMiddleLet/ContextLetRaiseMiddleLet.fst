type One, Two, Three : 1C
type One = !Int ; Close
type Two = !Int ; !(Dual One) ; Close
type Three = !Int ; !(Dual Two) ; Close

sendInts : (Int, Int, Int) -> Three -> ()
sendInts (x, y, z) c1 =
  let (c2, r2) = channel @Two
      (c3, r3) = channel @One
      _ = c1 |> send x |> send r2 |> close
      death = raise #Exception
      c2 = c2 |> send y |> send r3 -- zap c2 (RHS), y, r3
      c3 = c3 |> send z -- zap c3 (RHS), z
  in close c3; close c2

sumInts : Dual Three -> ()
sumInts c1 =
  try receive c1 as (x, c1) in
    try let (c2, c1) = receive c1 in (c1, receive c2) as (c1, (y, c2)) in
      try let (c3, c2) = receive c2 in (c1, c2, receive c3) as (c1, c2, (z, c3)) in
        try wait c3; wait c2; wait c1 as _ in
          print $ x + y + z
        unless _ -> print $ "Channels not closed on the other side but I still got all ints: " ++ show (x + y + z)
      unless _ -> print $ "Only got 2 ints: " ++ show (x + y)
    unless _ -> print $ "Only got 1 int: " ++ show x
  unless _ -> print "Got 0 ints"

_ = forkWith (sendInts (1, 2, 4)) |> sumInts
