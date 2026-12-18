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
  let c = accept s in
  try case c of
    &Cake c ->
      (raise #Exception); -- zap c (in receive)
      try let (qty, c) = receive c in sendAndWait (5.00 *. fromInteger qty) c
      as _ in ()
      unless _ -> print "Order cancelled: Cake"
    &Pizza c ->
      try let (qty, c) = receive c in sendAndWait (7.00 *. fromInteger qty) c
      as _ in ()
      unless _ -> print "Order cancelled: Pizza"
  as _ in ()
  unless _ -> ()

_ =
  let (joinEnd, awaitEnd) = channel @ForkJoin in
  forkWith (\c -> orderCake 3 c; join joinEnd) |> receiveOrder;
  await 1 awaitEnd