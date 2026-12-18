type Gift : 1C
type Gift = !Int ; Close

exception #MyCustomException

greeks : Gift -> ()
greeks g = sendAndClose (raise #MyCustomException : Int) g -- zap g

trojans : Dual Gift -> () -- fails with #SessionCancelledException (not handled)
trojans g = try receiveAndWait g as res in print res unless #MyCustomException -> ()

_ = forkWith greeks |> trojans