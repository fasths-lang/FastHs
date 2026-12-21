module Main where
import Numeric.Reverse
import Data.Maybe (isNothing)

check :: Bool -> IO ()
check b = if b then printInt 1 else panic "reverse AD check"

tape :: Int -> [Node] -> Tape
tape n ps = case compile n ps of
              Nothing -> panic "compile failed"
              Just t -> t

main :: IO ()
main = withRegion 16777216 $ do
  let t = tape 2 [Input 0,Input 1,Mul 0 0,Mul 2 1,Input 0,Add 4 3]
  check (valueGradient t [2,3] == Just (14,[13,4]) &&
         hessianVector t [2,3] [3,4] == Just (14,[13,4],[34,12]) &&
         hessian t [2,3] == Just [[6,4],[4,0]])
  check (isNothing (compile 1 [Input 1]) && isNothing (compile 1 [Input 0,Add 1 0]) &&
         isNothing (compile 0 []) && isNothing (compile 0 [Literal (0/0)]) &&
         isNothing (hessianVector t [1,2] [0]) && isNothing (valueGradient t [1,1/0]) &&
         hessian (tape 0 [Literal 2]) [] == Just [])
  let g = tape 1 [Input 0,Sin 0,Cos 0,Mul 1 1,Mul 2 2,Add 3 4,Exp 0,Log 6,Sub 7 0,Add 5 8]
  check (case hessianVector g [0.4] [1] of
           Just (a,[b],[c]) -> abs (a-1)+abs b+abs c < 1.0e-13
           _ -> False)
  let s = tape 1 [Input 0,Sqrt 0,Neg 1,Div 2 1,Tanh 3]
  check (isNothing (valueGradient s [-1]) &&
         case hessianVector s [4] [1] of
           Just (a,[b],[c]) -> abs (a+tanh 1)+abs b+abs c < 1.0e-13
           _ -> False)
  -- Adding a quotient by one forces the general local-derivative path.
  let nodes = [Input 0,Input 1,Mul 0 0,Sub 2 1,Neg 3,Mul 3 4,Add 5 0]
      fast = tape 2 nodes
      full = tape 2 (nodes ++ [Literal 1,Div 6 7])
      agree i =
        let x = [fromIntegral i/16,fromIntegral (rem i 7)/8]
            d = [0.5,-3]
        in valueGradient fast x == valueGradient full x &&
           hessianVector fast x d == hessianVector full x d
  check (all agree [-64..64] && isNothing (valueGradient fast [1.0e300,0]))
  let chain = tape 1 (Input 0:map Neg [0..4095])
  check (valueGradient chain [7] == Just (7,[1]) &&
         hessianVector chain [4] [3] == Just (4,[1],[0]))
  let k = tape 1 [Input 0,Literal 2,Literal 3,Mul 0 1,Sub 3 2,Neg 4]
  check (valueGradient k [5] == Just (-7,[-2]) &&
         isNothing (valueGradient (tape 536870912 [Input 536870911]) []))
