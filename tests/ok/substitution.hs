module Substitution where

-- Uses the same local identity at different ground types and under a
-- type constructor. Its unconstrained binding has no wanted predicates.
keep :: a -> a
keep v =
  let identity x = x
      nested x = Just (identity (identity x))
  in case nested v of
       Just x -> identity x
       Nothing -> v

-- The constrained case must still improve and discharge both predicates.
pair :: (Eq a, Eq b) => a -> b -> Bool
pair a b =
  let equal x y = keep x == keep y
  in equal a a && equal b b

-- Reuse a recursive local binding with a captured outer variable at
-- two different argument types. The first result stays tied to the caller.
capture :: a -> (a, Bool)
capture outer =
  let loop n x = if n == 0 then (outer, x) else loop (n-1) x
      (a, _) = loop 2 (0 :: Int)
      (_, b) = loop 1 True
  in (a, b)

main :: IO ()
main = withRegion 4096 $ do
  let identity x = x
      answer = identity (keep (42 :: Int))
      flag = identity (keep True)
  printInt (if pair (Just answer) flag then answer else 0)
  printInt (if keep False then 0 else 1)
  let (v, ok) = capture (Just answer)
  printInt (if ok && v == Just 42 then 7 else 0)
