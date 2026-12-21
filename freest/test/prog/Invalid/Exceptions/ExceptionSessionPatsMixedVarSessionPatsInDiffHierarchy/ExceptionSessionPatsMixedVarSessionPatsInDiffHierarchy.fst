type Three : *C
type Three = *!Int

exception #ChannelException (Dual Three)
exception #RelatedChannelException <- #ChannelException (Dual Three)
exception #AnotherRelatedException <- #ChannelException

sendInts : (Int, Int, Int) -> Three -> ()
sendInts (x, y, z) c = c |> send_ x |> send_ y |> send_ z; ()

sumIntsFromChannel : Dual Three -> Maybe Int
sumIntsFromChannel c =
  try
    let x = receive_ c in
    let y = receive_ c in
    let z = receive_ c in
    x + y + z
  as res in Just res
  unless _ -> Nothing

sumInts : #ChannelException -> Maybe Int
sumInts cx =
  try raise cx
  as res in res
  unless
    -- common payloads have session pats in all exceptions of the same hierarchy
    #RelatedChannelException (*?x ; *?y ; *?z) c -> case sumIntsFromChannel c of
      Just res -> Just $ x + y + z + res
      Nothing -> Nothing
    -- c here should be a session pat since its supertype #ChannelException uses a session pat
    #AnotherRelatedException c -> case sumIntsFromChannel c of
      Just res -> Just $ 3 * res
      Nothing -> Nothing
    #ChannelException (*?x ; *?y ; *?z) -> Just $ x + y + z

_ = forkWith (sendInts (1, 2, 4)) |> (\(c : Dual Three) -1-> sumInts $ #ChannelException c) |> print
