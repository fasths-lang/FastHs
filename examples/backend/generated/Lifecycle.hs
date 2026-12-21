-- Specification SHA-256 8885d331f247d1d4175235a4048d8c84e2b40b278761ab9f36021308901f8d78
module Lifecycle (State, Event(..), initial, step, values) where
data State = S Int Int Int Int Int deriving (Eq)
data Event = E_FillA | E_FillB | E_Cancel deriving (Eq)
initial :: State
initial = S (0) (2) (0) (0) (0)
values :: State -> [Int]
values (S v_done v_remaining v_cancelled v_seenA v_seenB) = [v_done, v_remaining, v_cancelled, v_seenA, v_seenB]
step :: State -> Event -> Maybe State
step s@(S v_done v_remaining v_cancelled v_seenA v_seenB) E_FillA =
  if True then Just (if (v_seenA == 0) then S (v_done + 1) (v_remaining - 1) v_cancelled 1 v_seenB else s) else Nothing
step s@(S v_done v_remaining v_cancelled v_seenA v_seenB) E_FillB =
  if True then Just (if (v_seenB == 0) then S (v_done + 1) (v_remaining - 1) v_cancelled v_seenA 1 else s) else Nothing
step s@(S v_done v_remaining v_cancelled v_seenA v_seenB) E_Cancel =
  if True then Just (if True then S v_done v_remaining 1 v_seenA v_seenB else s) else Nothing
