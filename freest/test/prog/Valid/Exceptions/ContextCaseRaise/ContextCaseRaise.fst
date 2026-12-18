type Qty, Price : *T
type Qty = Int
type Price = Float

type OrderService : *C
type OrderService = *!(Dual Order)

type Order : 1C
type Order = +{Cake: !Qty ; ?Price, Pizza: !Qty ; ?Price} ; Close

orderCake : Qty -> OrderService -> ()
orderCake qty s =
  let c = s |> request |> select Cake |> send qty in
  try receiveAndClose c as price in print ("Price: " ++ show price)
  unless _ -> print "Order failed"

receiveOrder : Dual OrderService -> ()
receiveOrder s =
  let c1 = accept s in
  let c2 = accept s in
  try
    case (raise #Exception); c1 of -- zap c1
      &Cake c1 -> case c2 of -- zap c2
        &Cake c2 ->
          try
            let (qty, c1) = receive c1 in sendAndWait (5.00 *. fromInteger qty) c1;
            let (qty, c2) = receive c2 in sendAndWait (10.00 *. fromInteger qty) c2
          as _ in ()
          unless _ -> print "Order cancelled: Cake"
      &Pizza c1 -> case c2 of -- zap c2 (already zapped)
        &Pizza c2 ->
          try
            let (qty, c1) = receive c1 in sendAndWait (7.00 *. fromInteger qty) c1;
            let (qty, c2) = receive c2 in sendAndWait (14.00 *. fromInteger qty) c2
          as _ in ()
          unless _ -> print "Order cancelled: Pizza"
  as _ in ()
  unless _ -> ()

_ =
  let (joinEnd, awaitEnd) = channel @ForkJoin in
  let (c, s) = channel @OrderService in
  fork (\_ -> receiveOrder s; join joinEnd);
  fork (\_ -> orderCake 3 c; join joinEnd);
  orderCake 3 c;
  await 2 awaitEnd