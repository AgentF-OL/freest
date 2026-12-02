exception #SuperException String Int
exception #SubException <- #SuperException String
exception #SubSubException <- #SubException Int

type ExceptionChannel = !#SuperException ; ?#SubException ; Close

exceptionalClient : ExceptionChannel -> ()
exceptionalClient c =
  let c = send (#SubException "String" 42 "Don't mind me" : #SuperException) c in
  try receiveAndClose c as rx in
    try raise rx
    as _ in ()
    unless
      x@(#SubException _ _ _) -> print x -- x == #SubSubException "String" 42 "String" 42
      x@(#SuperException _ _) -> print x
  unless _ -> print "[Client] Receive failed"

exceptionalServer : Dual ExceptionChannel -> ()
exceptionalServer c =
  try receive c as (rx, c) in
    case rx of
      #SuperException str n ->
        try sendAndWait (#SubSubException str n str n : #SubException) c
        as _ in ()
        unless _ -> print "[Server] Wait failed"
  unless _ -> print "[Server] Receive failed"

_ =
  let (joinEnd, awaitEnd) = channel @ForkJoin in
  let (c, s) = channel @ExceptionChannel in
  fork (\_ -1-> exceptionalClient c; join joinEnd);
  exceptionalServer s;
  await 1 awaitEnd