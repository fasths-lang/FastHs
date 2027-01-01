-- Scalar-output reverse AD over a reusable, topologically ordered graph.
-- Each node may refer to earlier nodes by zero-based index. The final
-- node is the result. Forward-over-reverse computes H*v in one traversal
-- each way, without materializing the Hessian or expanding shared nodes.
module Numeric.Reverse
  ( Node(..), Tape, Expr, literal, compileFunction, compile, tapeSize
  , tapeInputs, tapeNodes, traceFunctions
  , valueGradient, hessianVector, hessian ) where

import FastPrelude
import qualified Data.Vector as V
import Numeric.AutoDiff (Dual(..),constant)
import Numeric.Stable (finite)

data Node = Input Int | Literal Double | Add Int Int | Sub Int Int
          | Mul Int Int | Div Int Int | Exp Int | Log Int | Sin Int
          | Cos Int | Sqrt Int | Tanh Int | Neg Int
          | Abs Int | Sign Int | Tan Int | Asin Int | Acos Int | Atan Int
          | Sinh Int | Cosh Int | Asinh Int | Acosh Int | Atanh Int deriving (Eq)
data Tape = Tape Int (V.Vector Node) | Basic Int (V.Vector Int) (V.Vector Double)

tapeSize :: Tape -> Int
tapeSize (Tape _ ops) = V.length ops
tapeSize (Basic _ ops _) = V.length ops

tapeInputs :: Tape -> Int
tapeInputs (Tape n _) = n
tapeInputs (Basic n _ _) = n

tapeNodes :: Tape -> [Node]
tapeNodes (Tape _ ops) = V.toList ops
tapeNodes (Basic _ ops cs) =
  let m = V.length ops
      decode word =
        let tag = andI word 7
            lhs = andI 536870911 (shrI word 3)
            rhs = shrI word 32
        in if tag == 0 then Input lhs
           else if tag == 1 then Literal (cs V.! lhs)
           else if tag == 2 || tag == 6 || tag == 7 then Mul lhs rhs
           else if tag == 3 then Add lhs rhs
           else if tag == 4 then Sub lhs rhs
           else if tag == 5 then Neg lhs
           else panic "invalid arithmetic tape"
      go i buf = if i == m then buf else go (i+1) (primListPoke buf i (decode (ops V.! i)))
  in if m == 0 then [] else go 0 (primListAlloc m)

-- Three tag bits and two operands per word. Validate all node references
-- first. Oversized graphs and other operators keep the general form.
pack :: Int -> [Node] -> Tape
pack n ps =
  let m = length ps
      count [] r = r
      count (p:rest) r =
        case p of
          Input _ -> count rest r
          Literal _ -> count rest (r+1)
          Mul _ _ -> count rest r
          Add _ _ -> count rest r
          Sub _ _ -> count rest r
          Neg _ -> count rest r
          _ -> -1
      emit code j k = code+8*j+shlI k 32
      loop [] _ _ ops cs = Basic n (V.fromList ops) (V.fromList cs)
      loop (p:rest) i r ops cs =
        let word = case p of
              Input j -> emit 0 j 0
              Literal _ -> emit 1 r 0
              -- Validated operands are already packed. Separate a repeated
              -- operand and a constant coefficient without reordering the inputs.
              Mul j k -> if j == k then emit 7 j k
                         else if andI (primPackedAt ops j) 7 == 1 then emit 6 j k
                         else emit 2 j k
              Add j k -> emit 3 j k
              Sub j k -> emit 4 j k
              Neg j -> emit 5 j 0
              _ -> panic "invalid arithmetic tape"
            next = primListPoke ops i word
        in case p of
          Literal x -> loop rest (i+1) (r+1) next (primListPoke cs r x)
          _ -> loop rest (i+1) r next cs
      literals = count ps 0
  in if n < 536870912 && m < 536870912 && literals >= 0
     then loop ps 0 0 (primListAlloc m) (primListAlloc literals)
     else Tape n (V.fromList ps)

data Local = Local Dual Int Dual Int Dual

compile :: Int -> [Node] -> Maybe Tape
compile n nodes =
  let valid i p =
        let prev j = j >= 0 && j < i
        in case p of
          Input x -> x >= 0 && x < n
          Literal x -> finite x
          Add x y -> prev x && prev y
          Sub x y -> prev x && prev y
          Mul x y -> prev x && prev y
          Div x y -> prev x && prev y
          Exp x -> prev x
          Log x -> prev x
          Sin x -> prev x
          Cos x -> prev x
          Sqrt x -> prev x
          Tanh x -> prev x
          Neg x -> prev x
          Abs x -> prev x
          Sign x -> prev x
          Tan x -> prev x
          Asin x -> prev x
          Acos x -> prev x
          Atan x -> prev x
          Sinh x -> prev x
          Cosh x -> prev x
          Asinh x -> prev x
          Acosh x -> prev x
          Atanh x -> prev x
      go _ [] = True
      go i (p:ps) = valid i p && go (i+1) ps
  in if n < 0 || null nodes || not (go 0 nodes) then Nothing
     else Just (pack n nodes)

local :: Node -> V.Vector Dual -> [Local] -> Local
local p xs buf =
  let val i = case primPackedAt buf i of
        Local v _ _ _ _ -> v
      zero = constant 0
      one = constant 1
      leaf v = Local v (-1) zero (-1) zero
      unary z i d = Local z i d (-1) zero
  in case p of
    Input i -> leaf (xs V.! i)
    Literal x -> leaf (constant x)
    Add i j -> Local (val i+val j) i one j one
    Sub i j -> Local (val i-val j) i one j (negate one)
    Mul i j -> Local (val i*val j) i (val j) j (val i)
    Div i j -> let q = val i/val j in Local q i (one/val j) j (negate q/val j)
    Exp i -> let z = exp (val i) in unary z i z
    Log i -> unary (log (val i)) i (one/val i)
    Sin i -> unary (sin (val i)) i (cos (val i))
    Cos i -> unary (cos (val i)) i (negate (sin (val i)))
    Sqrt i -> let z = sqrt (val i) in unary z i (constant 0.5/z)
    Tanh i -> let x@(Dual r _) = val i
                  z = tanh x
                  Dual _ g = tanh (Dual r 1)
                  Dual _ d = z
              in unary z i (Dual g ((-2)*tanh r*d))
    Neg i -> unary (negate (val i)) i (negate one)
    Abs i -> unary (abs (val i)) i (signum (val i))
    Sign i -> unary (signum (val i)) i zero
    Tan i -> let y = tan (val i) in unary y i (one+y*y)
    Asin i -> let x = val i in unary (asin x) i (one/sqrt ((one-x)*(one+x)))
    Acos i -> let x = val i in unary (acos x) i (negate one/sqrt ((one-x)*(one+x)))
    Atan i -> let x = val i
                  Dual y _ = x
                  r = one/x
                  d = if abs y <= 1 then one/(one+x*x) else r*r/(one+r*r)
              in unary (atan x) i d
    Sinh i -> unary (sinh (val i)) i (cosh (val i))
    Cosh i -> unary (cosh (val i)) i (sinh (val i))
    Asinh i -> let x = val i
                   Dual y _ = x
                   r = one/abs x
                   d = if abs y <= 1 then one/sqrt (one+x*x) else r/sqrt (one+r*r)
               in unary (asinh x) i d
    Acosh i -> let x = val i in unary (acosh x) i ((one/sqrt (x-one))/sqrt (one+x))
    Atanh i -> let x = val i in unary (atanh x) i (one/((one-x)*(one+x)))

hessianVector :: Tape -> [Double] -> [Double] -> Maybe (Double,[Double],[Double])
hessianVector (Basic n ops cs) xs direction = tangent ops cs n xs direction
hessianVector (Tape n ops) xs direction =
  let m = V.length ops
      inputs = V.fromList (zipWith Dual xs direction)
      good (Dual x d) = finite x && finite d
      fill i buf =
        if i == m then Just buf
        else let p@(Local v _ a _ b) = local (ops V.! i) inputs buf
             in if good v && good a && good b then fill (i+1) (primListPoke buf i p) else Nothing
      zero count =
        let go i b = if i == count then b else go (i+1) (primListPoke b i (constant 0))
        in go 0 (primListAlloc count)
      add b i x = if i < 0 then b else primListPoke b i (primPackedAt b i+x)
      back buf i adj grad =
        if i < 0 then grad
        else let Local _ j a k b = primPackedAt buf i
                 s = primPackedAt adj i
                 g = case ops V.! i of
                       Input q -> add grad q s
                       _ -> grad
                 -- Both edges can name the same operand.
                 u = add adj j (s*a)
             in back buf (i-1) (add u k (s*b)) g
  in if length xs /= n || length direction /= n || not (all finite xs && all finite direction)
     then Nothing
     else case fill 0 (primListAlloc m) of
       Nothing -> Nothing
       Just buf ->
         let Local (Dual y _) _ _ _ _ = primPackedAt buf (m-1)
             grad = back buf (m-1) (primListPoke (zero m) (m-1) (constant 1)) (zero n)
         in if all good grad
            then Just (y,map (\(Dual v _) -> v) grad,map (\(Dual _ d) -> d) grad)
            else Nothing

valueGradient :: Tape -> [Double] -> Maybe (Double,[Double])
valueGradient (Basic n ops cs) xs = primal ops cs n xs
valueGradient t xs = fmap (\(y,g,_) -> (y,g)) (hessianVector t xs (replicate (length xs) 0))

hessian :: Tape -> [Double] -> Maybe [[Double]]
hessian t xs =
  let n = length xs
      axis i j = if i == j then 1 else 0
      go i rows = if i == n then Just (reverse rows)
                  else case hessianVector t xs (map (axis i) [0..n-1]) of
                    Nothing -> Nothing
                    Just (_,_,v) -> go (i+1) (v:rows)
  in if n == 0 then fmap (\_ -> []) (valueGradient t []) else go 0 []

-- Arithmetic-only graphs can use each node's primal as the local
-- derivative of multiplication. Keep the graph immutable across sweeps.
sweep :: Num a => (Double -> a) -> (a -> Bool) -> V.Vector Int -> V.Vector Double -> Int -> [a] -> Maybe (a,[a])
sweep lit good ops cs n xs =
  let m = V.length ops
      values = V.fromList xs
      fill i buf adj =
        if i == m then
          let g = back buf (m-1) (primListPoke adj (m-1) (lit 1)) (zero 0 (primListAlloc n))
          in if all good g then Just (primPackedAt buf (m-1),g) else Nothing
        else let at = primPackedAt buf
                 op = ops V.! i
                 j = andI 536870911 (shrI op 3)
                 k = shrI op 32
                 v = case andI op 7 of
                   0 -> values V.! j
                   1 -> lit (cs V.! j)
                   2 -> at j*at k
                   6 -> at j*at k
                   7 -> let x = at j in x*x
                   3 -> at j+at k
                   4 -> at j-at k
                   5 -> negate (at j)
                   _ -> panic "invalid arithmetic tape"
             in if good v then fill (i+1) (primListPoke buf i v) (primListPoke adj i (lit 0))
                else Nothing
      zero i g = if i == n then g else zero (i+1) (primListPoke g i (lit 0))
      add b i v = primListPoke b i (primPackedAt b i+v)
      back buf i adj g =
        if i < 0 then g
        else let s = primPackedAt adj i
                 prev = i-1
                 op = ops V.! i
                 j = andI 536870911 (shrI op 3)
                 k = shrI op 32
             in case andI op 7 of
                  0 -> back buf prev adj (add g j s)
                  1 -> back buf prev adj g
                  2 -> back buf prev (add (add adj j (s*primPackedAt buf k)) k (s*primPackedAt buf j)) g
                  6 -> back buf prev (add adj k (s*primPackedAt buf j)) g
                  7 ->
                    let v = s*primPackedAt buf j
                    in back buf prev (primListPoke adj j ((primPackedAt adj j+v)+v)) g
                  3 -> back buf prev (add (add adj j s) k s) g
                  4 -> back buf prev (add (add adj j s) k (negate s)) g
                  5 -> back buf prev (add adj j (negate s)) g
                  _ -> panic "invalid arithmetic tape"
  in fill 0 (primListAlloc m) (primListAlloc m)

primal :: V.Vector Int -> V.Vector Double -> Int -> [Double] -> Maybe (Double,[Double])
primal ops cs n xs =
  if length xs /= n || not (all finite xs) then Nothing
  else sweep id finite ops cs n xs

tangent :: V.Vector Int -> V.Vector Double -> Int -> [Double] -> [Double] -> Maybe (Double,[Double],[Double])
tangent ops cs n xs ds =
  if length xs /= n || length ds /= n || not (all finite xs && all finite ds) then Nothing
  else let good (Dual x d) = finite x && finite d
       in case sweep constant good ops cs n (zipWith Dual xs ds) of
         Nothing -> Nothing
         Just (Dual y _,g) -> Just (y,map (\(Dual x _) -> x) g,map (\(Dual _ d) -> d) g)

-- A user function can be instantiated at Expr and traced once, before
-- any input values are known. No closures or function values in the tape.
data Expr = Leaf Node | Unary UnaryOp Expr | Binary BinaryOp Expr Expr
data BinaryOp = Plus | Minus | Times | Divide
data UnaryOp = ENeg | EAbs | ESign | EExp | ELog | ESin | ECos | ESqrt | ETanh
             | ETan | EAsin | EAcos | EAtan | ESinh | ECosh | EAsinh | EAcosh | EAtanh

literal :: Double -> Expr
literal x = Leaf (Literal x)

instance Num Expr where
  a + b = Binary Plus a b
  a - b = Binary Minus a b
  a * b = Binary Times a b
  negate = Unary ENeg
  abs = Unary EAbs
  signum = Unary ESign
  fromInteger n = literal (fromInteger n)

instance Fractional Expr where
  a / b = Binary Divide a b
  fromRational r = literal (fromRational r)
  fromDecimal s = literal (fromDecimal s)

instance Floating Expr where
  pi = literal pi
  exp = Unary EExp
  log = Unary ELog
  sin = Unary ESin
  cos = Unary ECos
  sqrt = Unary ESqrt
  tanh = Unary ETanh
  tan = Unary ETan
  asin = Unary EAsin
  acos = Unary EAcos
  atan = Unary EAtan
  sinh = Unary ESinh
  cosh = Unary ECosh
  asinh = Unary EAsinh
  acosh = Unary EAcosh
  atanh = Unary EAtanh

data Work = Visit Expr | Finish UnaryOp | Combine BinaryOp | Emit Int Node

emitUnary :: UnaryOp -> Int -> Node
emitUnary op i = case op of
  ENeg -> Neg i
  EAbs -> Abs i
  ESign -> Sign i
  EExp -> Exp i
  ELog -> Log i
  ESin -> Sin i
  ECos -> Cos i
  ESqrt -> Sqrt i
  ETanh -> Tanh i
  ETan -> Tan i
  EAsin -> Asin i
  EAcos -> Acos i
  EAtan -> Atan i
  ESinh -> Sinh i
  ECosh -> Cosh i
  EAsinh -> Asinh i
  EAcosh -> Acosh i
  EAtanh -> Atanh i

emitBinary :: BinaryOp -> Int -> Int -> Node
emitBinary op i j = case op of
  Plus -> Add i j
  Minus -> Sub i j
  Times -> Mul i j
  Divide -> Div i j

-- Direct-mapped cache for nearby equal subtrees. A collision can only
-- cause recomputation. Never merge positive and negative zero.
sameNode :: Node -> Node -> Bool
sameNode (Literal a) (Literal b) = f64ToBits a == f64ToBits b
sameNode a b = a == b

leafKey :: Node -> Int
leafKey (Input i) = 4*i
leafKey (Literal x) =
  let w = f64ToBits x in 4*xorI w (shrI w 48)+1
leafKey _ = 0

-- Limit both arity and expanded expression size. Charge visits on
-- descent, even if a later cache lookup can reuse an existing result.
compileFunction :: Int -> Int -> ([Expr] -> Expr) -> Maybe Tape
compileFunction n budget f =
  let size m = if m >= budget || m == 4096 then m else size (2*m)
      m = size 8
      initTable i buf =
        if i == m then buf else initTable (i+1) (primListPoke buf i Nothing)
      go [] _ nodes _ _ _ = compile n (reverse nodes)
      go (w:rest) stack nodes i left table =
        case w of
          Visit e ->
            if left <= 0 then Nothing
            else case e of
              Leaf p -> go (Emit (leafKey p) p:rest) stack nodes i (left-1) table
              Unary op a -> go (Visit a:Finish op:rest) stack nodes i (left-1) table
              Binary op a b -> go (Visit a:Visit b:Combine op:rest) stack nodes i (left-1) table
          Finish op -> case stack of
            [] -> Nothing
            j:js -> go (Emit (4*j+2) (emitUnary op j):rest) js nodes i left table
          Combine op -> case stack of
            [] -> Nothing
            k:ks -> case ks of
              [] -> Nothing
              j:js -> go (Emit (4*(j+31*k)+3) (emitBinary op j k):rest) js nodes i left table
          Emit key p ->
            let slot = andI (m-1) key
                hit = case primPackedAt table slot of
                        Just (j,q) -> if sameNode p q then j else -1
                        Nothing -> -1
            in if hit >= 0 then go rest (hit:stack) nodes i left table
               else go rest (i:stack) (p:nodes) (i+1) left (primListPoke table slot (Just (i,p)))
  in if n < 0 || budget < 1 || n > budget then Nothing
     else go [Visit (f (map (\i -> Leaf (Input i)) [0..n-1]))] [] [] 0 budget (initTable 0 (primListAlloc m))

-- Trace a multi-output scalar function into a shared topological node list
-- and ordered output node references, charging visits against budget.
traceFunctions :: Int -> Int -> ([Expr] -> [Expr]) -> Maybe ([Node],[Int])
traceFunctions n budget f =
  let size m = if m >= budget || m == 4096 then m else size (2*m)
      m = size 8
      initTable i buf =
        if i == m then buf else initTable (i+1) (primListPoke buf i Nothing)
      validLit (Literal x) = finite x
      validLit _ = True
      go [] stack nodes _ _ _ =
        let ns = reverse nodes
        in if all validLit ns then Just (ns,reverse stack) else Nothing
      go (w:rest) stack nodes i left table =
        case w of
          Visit e ->
            if left <= 0 then Nothing
            else case e of
              Leaf p -> go (Emit (leafKey p) p:rest) stack nodes i (left-1) table
              Unary op a -> go (Visit a:Finish op:rest) stack nodes i (left-1) table
              Binary op a b -> go (Visit a:Visit b:Combine op:rest) stack nodes i (left-1) table
          Finish op -> case stack of
            [] -> Nothing
            j:js -> go (Emit (4*j+2) (emitUnary op j):rest) js nodes i left table
          Combine op -> case stack of
            [] -> Nothing
            k:ks -> case ks of
              [] -> Nothing
              j:js -> go (Emit (4*(j+31*k)+3) (emitBinary op j k):rest) js nodes i left table
          Emit key p ->
            let slot = andI (m-1) key
                hit = case primPackedAt table slot of
                        Just (j,q) -> if sameNode p q then j else -1
                        Nothing -> -1
            in if hit >= 0 then go rest (hit:stack) nodes i left table
               else go rest (i:stack) (p:nodes) (i+1) left (primListPoke table slot (Just (i,p)))
  in if n < 0 || budget < 1 || n > budget then Nothing
     else let outs = f (map (\i -> Leaf (Input i)) [0..n-1])
          in if null outs then Just ([],[])
             else go (map Visit outs) [] [] 0 budget (initTable 0 (primListAlloc m))
