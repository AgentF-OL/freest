type Answer : *C
type Answer = *!String

child : Answer -> !Int ; Close -> ()
child answer c =
  try (raise #Exception); sendAndClose 42 c -- zap c
  as _ in ()
  unless _ -> send_ "[Child] I survived" answer; ()

parent : Answer -> ?Int ; Wait -> ()
parent answer c =
  try receiveAndWait c
  as res in send_ (show res) answer; ()
  unless _ -> send_ "[Parent] Child successfully raised" answer; ()

test : Dual Answer -> ()
test c =
  if check (receive_ c) (receive_ c)
  then putStrLn "nondeterministic test passed"
  else putStrLn "nondeterministic test failed"
  where
    -- | String equality (in the Prelude, (==) is on Int only)
    eq : String -> String -> Bool
    eq [] [] = True
    eq [] _ = False
    eq _ [] = False
    eq (x::xs) (y::ys) = ord x == ord y && eq xs ys

    valid : String -> Bool
    valid xs = eq xs "[Child] I survived" || eq xs "[Parent] Child successfully raised"
    
    check : String -> String -> Bool
    check xs ys = valid xs && valid ys && not (eq xs ys)

_ =
  let (answer, checker) = channel @Answer in
  forkWith (child answer) |> (parent answer);
  test checker