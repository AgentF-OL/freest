type Sum = ?[Int] ; !Int ; Wait

sendInts : [Int] -> Dual Sum -> Maybe Int
sendInts xs c =
  let c = send xs c in
  try receiveAndClose c as res in Just res unless _ -> Nothing

sumInts' : [Int] -> Int
sumInts' [] = raise #Exception
sumInts' (x::xs) = x + sumInts' xs

sumInts : Sum -> () -- buffer of c should be cleared after sumInts' raises an exception, which will warn sendInts
sumInts c = let (xs, c) = receive c in sendAndWait (sumInts' xs) c

_ = forkWith sumInts |> sendInts [1,2,4] |> print