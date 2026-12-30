module Zero where

-- One state update per event, using wrapping machine integers.
step :: Int -> Int -> Int
step state event = state * 33 + event

foreign export ccall "qa_step" step :: Int -> Int -> Int

main :: Effect [] ()
main = return ()

-- Saturating event counter. Callers supply a value in [0,1000000], one
-- of the four operations and a non-negative 16-bit amount.
update :: Int -> Int -> Int -> Int
update state op amount =
  if op == 0 then min 1000000 (state + amount)
  else if op == 1 then max 0 (state - amount)
  else if op == 2 then amount
  else 0

foreign export ccall "qa_update" update :: Int -> Int -> Int -> Int
