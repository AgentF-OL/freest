sumInts' : [Int] -> Int
sumInts' [] = raise #Exception
sumInts' (x::xs) = x + sumInts' xs

sumInts : [Int] -> Int
sumInts xs = try sumInts' xs as res in res unless _ -> raise #Exception

_ = print $ sumInts [1,2,4]