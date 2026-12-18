type One, Two, Three : 1C
type One = !Int ; Close
type Two = !Int ; !(Dual One) ; Close
type Three = !Int ; !(Dual Two) ; Close

sendInts : (Int, Int, Int) -> One -> Three -1-> ()
sendInts (x, y, z) one c1 =
  (try
    let (c2, r2) = channel @Two
        (c3, r3) = channel @One
        c1 = c1 |> send x |> send r2
        c2 = c2 |> send y |> send r3
        c3 = c3 |> send z
        death = raise #Exception
    in close c3; close c2; close c1
  as _ in ()
  unless _ -> ()); sendAndClose 42 one -- one not zapped

sumInts : Dual One -> Dual Three -1-> ()
sumInts one c1 =
  receiveAndWait one; -- one not zapped, no exception raised here
  try receive c1 as (x, c1) in
    try let (c2, c1) = receive c1 in (c1, receive c2) as (c1, (y, c2)) in
      try let (c3, c2) = receive c2 in (c1, c2, receive c3) as (c1, c2, (z, c3)) in
        try wait c3; wait c2; wait c1 as _ in
          print $ x + y + z
        unless _ -> print $ "Channels not closed on the other side but I still got all ints: " ++ show (x + y + z)
      unless _ -> print $ "Only got 2 ints: " ++ show (x + y)
    unless _ -> print $ "Only got 1 int: " ++ show x
  unless _ -> print "Got 0 ints"

_ =
  let (cOne, sOne) = channel @One in
  forkWith (sendInts (1, 2, 4) cOne) |> (sumInts sOne)
